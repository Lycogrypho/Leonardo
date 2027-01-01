package it.grypho.scala.leonardo
package parser

import scala.util.parsing.combinator.JavaTokenParsers
import core.*
import scalar.*
import matrix.*
import equation.*
import transform.*
import ode.*
import probability.*
import statistics.*
import logic.*
import domain.*
import vector.*
import control.*
import numbertheory.{NumberFunction, _NumberTheory}
import optimize.{_Stationary, _Convex, _Lagrange, _KKT, _Minimize, _QP, MinimizeMethod, _LsqFit, _CurveFit, _Nlp, NlpMethod, _LP, _NSolve}


/** Recursive-descent parser for Leonardo mathematical expressions.
 *
 *  All grammar productions are `lazy val` so the combinator graph and compiled
 *  regexes are built once on first access and reused for every subsequent
 *  `parse` call.  Only `guardedExpr` and `guardedSignedPower` remain `def`
 *  because they capture per-call depth state via a `ThreadLocal` counter.
 *
 *  Grammar summary:
 *  {{{
 *  topLevel     ::= logicExpr
 *  logicExpr    ::= implExpr ["iff" implExpr]    -- boolean connectives bind loosest; iff does not chain (F_0322)
 *  implExpr     ::= orExpr ["implies" implExpr] -- right-associative, loosest connective
 *  orExpr       ::= xorExpr ("or" xorExpr)*
 *  xorExpr      ::= andExpr ("xor" andExpr)*
 *  andExpr      ::= notExpr ("and" notExpr)*
 *  notExpr      ::= "not" notExpr | equationExpr | "(" logicExpr ")"
 *  equationExpr ::= expr [("==" | "=") expr]   -- "==" -> _EqualityCheck; "=" -> _Equation
 *  expr         ::= ["+" | "-"] simpleExpr
 *  simpleExpr   ::= term (("+" | "-") term)*
 *  term         ::= signedPower (("*" | "/") signedPower | "" power)*
 *  signedPower  ::= ["+" | "-"] power
 *  power        ::= factor ["^" signedPower]    -- right-associative
 *  factor       ::= function | functional | matrix | value | "(" equationExpr ")"
 *  matrix       ::= "[" matrixRow ("," matrixRow)* "]"
 *  matrixRow    ::= "[" equationExpr ("," equationExpr)* "]"
 *  }}}
 *
 *  Sign handling: the number token is unsigned so that implicit multiplication
 *  does not swallow `3-2` as `3 * (-2)`.  A sign is allowed where an explicit
 *  operator precedes (start of expression, after `+`, `-`, `*`, `/`, `^`, and
 *  in `integral` limits) but deliberately not in the operand of implicit `*`.
 *
 *  Matrix dispatch: when a syntactically visible matrix operand appears, `+`/`-`/`*`
 *  build `MatSum`/`MatProduct`/`MatScale` rather than `Sum`/`Product`.  `M * y`
 *  with a non-literal `y` builds `MatProduct(M, y)` (not `MatScale(y, M)`) because
 *  `y` may be a variable bound to a matrix at eval time, and swapping would silently
 *  commute the product.  Only a literal `_Number` right operand is known to commute.
 *
 *  Nesting guard: a `ThreadLocal` depth counter is incremented at every parenthesised
 *  sub-expression and at every `^` exponent; the parser returns a failure rather than
 *  blowing the JVM stack when the depth reaches `MaxDepth`.
 */
object Parser extends JavaTokenParsers:

  /** Words that can never be used as a variable name.
   *
   *  Includes every function and functional keyword of the grammar, the built-in
   *  constants (`pi`, `e`, `i`, `inf`), and the REPL command words, so a session
   *  binding can never shadow or be shadowed by a command.  Bare `sin` or `simplify`
   *  is a parse error, not a variable; names merely starting with a reserved word
   *  (`sina`, `evalx`) stay legal.
   */
  val ReservedWords: Set[String] = Set(
    "exp", "log", "ln", "sin", "cos", "tan", "tg", "asin", "acos", "atan",
    "sinh", "cosh", "tanh", "asinh", "acosh", "atanh",   // hyperbolic
    "sec", "csc", "cot", "sech", "csch", "coth",          // reciprocal trig / hyperbolic
    "rationalize",                                       // F_0170, a decimal made exact on request
    "dyadic",                                            // F_0481, a Double's exact binary value
    "decimal", "digits",                                 // F_0473: a value to n decimals, an exact value's size
    "floor", "ceil", "round", "mod",                      // F_0324 integer parts; `mod` is a
                                                         // plausible variable name, reserved only
                                                         // because a production needs it (2.13) and
                                                         // free to release until 3.9.0 ships.
                                                         // `round` goes half away from zero
    "abs",                                               // absolute value / complex modulus
                                                         // (F_0036); reserved because the
                                                         // production needs it -- before it,
                                                         // abs(x) was a silent product with
                                                         // a free variable named abs
    "re", "im", "arg", "conj",                           // F_0501 the parts of a complex number;
                                                         // `re`/`im` were free names until 3.9.2,
                                                         // the owner's decision (textbook names)
    "pow", "transpose", "at", "det", "inv", "eye", "zeros", "lu", "qr", "eigen", "eig", "jordan", "step",  // functions
    "expm",                                                                                 // matrix exponential
    "chol",                                                                                 // F_0054 Cholesky factor
    "svd", "pinv", "rank", "cond",                                                          // F_0061 singular values
    "nullspace", "orth",                                                                    // F_0087 subspace bases
    "dot", "cross", "trace", "norm", "size",                                               // F_0160-F_0162, F_0039, F_0173 (LA)
                                                         // (Decision C); `full` is a slot word
    "maximum", "minimum", "max", "min", "clamp", "softplus",                                // F_0056 order functions;
                                                         // the join and the reduction under two
                                                         // names each (Decision A, numpy style)
    "hcat", "vcat", "blkdiag", "ones", "repmat", "kron", "submatrix",                       // F_0055 block matrices;
                                                         // NOT "sub" (Decision B): too plausible a
                                                         // variable name to tax
    "mpcMatrices",                                                                          // F_0055 MPC prediction
    "linearize",                                                                            // F_0059; `affine` is a slot word
    "arx", "arxRegressors", "arx2tf", "arx2ss",                                           // F_0060 ARX identification
    "tfpoles", "tfzeros", "isStable", "isStableDiscrete", "stateSpace", "c2d",           // F_0092 control analysis;
    "damp",                                                                                 // F_0501 damping ratio, ωn
    "margin",                                                                               // F_0491 gain/phase margins
    "ss2tf", "tf2ss",                                                                       // F_0492 model <-> transfer function
    "dcgain", "d2c", "bode", "nyquist",                                                     // F_0094; the browser's
                                                         // `bode G s lo hi` drawing has no bracket
    "controllable", "observable", "ctrb", "obsv",                                           // F_0134 structural tests
    "acker",                                                                                // F_0138; NOT "place"
                                                         // `zoh`/`tustin` are slot words, NOT reserved
    "dlsim",                                                                                // F_0064; `states` is a slot word
    "dare", "dlqr", "dlyap", "kalmanGain", "kalmanStep",                                    // F_0065 Riccati / LQR / Kalman
    "rls",                                                                                  // F_0057 recursive least squares
    "series", "parallel", "feedback", "impulse",                                            // control theory
    "routhTable",                                        // F_0139: the prompt form keeps the
                                                         // Scala name (F_0092 Decision B).
                                                         // NOT "routh": it shipped free in 3.8
                                                         // (2.13), and reclaiming a released
                                                         // word breaks saved scripts that use
                                                         // it as a variable -- reserve a word
                                                         // when a production needs it, and
                                                         // never one already given away
    "derive", "integral", "solve", "solveSystem", "limit", "laplace", "fourier", "invlaplace", "ode", // functionals
    "fourierCausal",                                                                        // F_0141 one-sided Fourier
    "ztrans", "invztrans",                                                                  // z-transform
    "dft", "idft", "conv",                                                                  // F_0137 discrete Fourier, convolution
    "domain", "differentiable", "singularities",         // domain analysis
    "taylor", "maclaurin", "fourierSeries", "pade", "laurent",
    "tobase", "balanced",                                // base conversion            // series expansions
    "and", "or", "not", "implies", "xor",                // logic connectives
    "iff", "equivalent",                                 // F_0322: the biconditional and the
                                                         // equivalence test; plausible names,
                                                         // reserved because productions need them
                                                         // (2.13), free to release until 3.9.0
    "cnf", "dnf",                                        // F_0133 normal forms at the prompt
    "mindnf", "mincnf",                                  // F_0325 step 2 minimal forms; neither is a
                                                         // plausible variable name
    "truth", "very", "somewhat", "trimf", "trapmf", "gaussmf", "sigmf", "defuzz", // fuzzy tier
    "fis", "evalfis",                                    // F_0417 a fuzzy inference system; the
                                                         // rule words (if, then, is) are read only
                                                         // inside its quoted rules, never reserved
    "fact", "dfact", "mfact", "lgamma", "Gamma", "Beta",  // special functions;
    "normal", "uniform", "exponential", "binomial", "poisson",  // distributions
    "geometric", "hypergeometric",                             // F_0132 discrete families
    "pdf", "cdf", "prob", "quantile", "expect", "variance",     // queries + moments
    "studentt", "chisq",                                       // t / chi-squared distributions
    "draw", "prbs",                                            // F_0067 seeded sampling and PRBS
    "betadist", "gammadist", "bayes", "posterior",             // F_0050: the conjugate families
                                                         // (betadist/gammadist, because beta
                                                         // and gamma stay free as variables)
                                                         // and Bayesian updating
    "mean", "pvariance", "stddev", "pstddev", "covariance", "correlation",  // descriptive statistics
    "median", "sort",                                          // F_0129 order statistics
    "bincounts",                                               // F_0135; `hist` is browser-only, NOT reserved
    "regress", "ttest", "confint", "chisqtest",                // regression + inference
    "proptest",                                                // F_0130; less/greater/pooled are slot words
    "fdist", "vartest", "anova",                               // F_0131 F distribution and its tests
    "wregress",                                                // F_0062 weighted least squares
    "erf", "erfc", "digamma", "gammaP", "gammaQ", "betaI",  // analytic tier; lowercase-safe --
                                                         // none is a plausible variable
                                                         // name, unlike gamma/beta
                                                         // Gamma/Beta are capitalised so the
                                                         // lowercase names stay free as variables
    "Si", "Ci", "Ei", "li", "fresnelS", "fresnelC",      // special integral functions;
                                                         // Si/Ci/Ei capitalised and reserved
                                                         // (plausible variable names, the
                                                         // Gamma/Beta reasoning); li keeps the
                                                         // C spelling; Fresnel spelled out --
                                                         // bare S/C would be homoglyph traps
    "grad", "div", "curl", "laplacian", "jacobian", "hessian",  // vector calculus
    "odeStep", "odeSolve",                               // F_0051 public ODE step / trajectory;
                                                         // euler/rk4/rk45 are slot-matched only
    "qp",                                                 // F_0053 quadratic programming
    "lp",                                                 // F_0011 exact linear programming
    "nlp",                                                // F_0066 nonlinear programming; the
                                                         // methods sqp/auglag are slot words
    "lsqfit",                                             // F_0063 nonlinear least squares;
                                                         // `cov` is a slot word, NOT reserved
    "nsolve",                                             // F_0319 nonlinear system solver
    "stationary", "convex", "lagrange", "kkt", "minimize",  // F_0010 optimization; the
                                                         // method words (gd, newton, bfgs,
                                                         // pbfgs) are NOT reserved: they are
                                                         // matched only in minimize's last
                                                         // slot, the real/complex precedent
    "fib", "lucas", "pell", "jacobsthal",                // numeric sequences
    "binom", "catalan", "harmonic", "tabulate",          // combinatorial + the tabulator
    "gcd", "lcm", "modinv", "crt", "isprime", "factorint", "totient", "primepi",  // F_0005 number theory;
    "cfrac", "farey", "bernoulli", "stirling1", "stirling2", "bell", "partitions", // `factor` stays free
                                                         // for polynomials
    "sum", "product",                                    // F_0037 finite reductions. Both are
                                                         // plausible variable names, so they
                                                         // are reserved only because a
                                                         // production needs them (the 2.13
                                                         // rule) -- and the reservation is
                                                         // free to release until it ships,
                                                         // never after
    "cartesian", "cylindrical", "spherical", "sphericalmaths",  // coordinate systems. Each
                                                         // needs its own entry:
                                                         // the reserved check is exact, so
                                                         // "sphericalmaths" would otherwise
                                                         // still be a legal variable name.
                                                         // Reserved, unlike domain's
                                                         // "real"/"complex", because those
                                                         // sit in a slot after ONE variable
                                                         // while these follow a greedy
                                                         // rep1sep coordinate list that
                                                         // would otherwise swallow them as
                                                         // a further coordinate
    "pi", "e", "i", "inf", "true", "false", "unknown",   // constants (inf = +inf; true/false/unknown = truth values)
    "eulergamma", "goldenratio",                          // F_0289: spelled out, since gamma and phi
                                                         // are free variable names (phi the
                                                         // spherical coordinate); the glyphs γ, φ
                                                         // need no entry, the variable regex being ASCII
    "simplify", "expand", "eval", "env", "vars", "precision",
    "unset", "samples", "colors", "pretty", "latex", "names", "exact", "truth3", "logic", "help", "quit", "exit", // REPL commands
    "time",                                              // F_0482, reserved with its command: `time x`
                                                         // would otherwise read as timing `x`
    // `consolidate` is a REPL word like the rest of this line -- recognised by Session's
    // `consolidation` regex on an assignment's right-hand side rather than by a grammar
    // production, which is why it was missed here until F_0030's call-syntax check reported
    // `consolidate(...)` as an unknown function. It belongs for the reason `latex` does: a
    // binding would otherwise own a name the command language already uses.
    "consolidate"
  )

  // 200, not 500, and the limit is deliberately UNIFORM across platforms (issue F_0003).
  //
  // The guard exists so that pathological input yields a parse error instead of a crash, and
  // 500 only achieved that on the JVM: under Node the same 600-paren input raised
  // `RangeError: Maximum call stack size exceeded` from inside the combinators *before* the
  // counter reached 500, because a JavaScript engine's stack is far shallower and each parse
  // level costs several frames.  A guard that the stack outruns is not a guard.
  //
  // Making it platform-specific was rejected: two limits mean an expression that parses on
  // the JVM fails in the browser, which is a worse outcome than one lower bound -- the library
  // would answer differently depending on where it runs, and that is the one thing a shared
  // language must not do.  Nothing real approaches 200 levels of nesting; the guard is there
  // for hostile input, not expressive input.
  private val MaxDepth = 200
  private val depth = new ThreadLocal[Int]:
    override def initialValue(): Int = 0

  /** Working precision in force for the current parse, or `None` for the `Double` path.
   *
   *  A `ThreadLocal` for the same reason `depth` above is one: the grammar is a tree of
   *  `lazy val` productions on a singleton, so per-parse state cannot be a constructor
   *  parameter without rebuilding the whole grammar per call, and it must not be a plain
   *  `var` on a shared object.  Set and cleared by [[parse]].
   *
   *  `Option[Int]` rather than a boolean beside an `Int`: the mode and the precision are
   *  one fact, and "exact off but precision 30" should not be representable.
   */
  private val exactPrecision = new ThreadLocal[Option[Int]]:
    override def initialValue(): Option[Int] = None

  /** Whether a name may carry primes, `y'` and `y''` (F_0494): set only while the model of
   *  `laplace(model, y, t, s[, initial])` is read, so `'` stays a parse error everywhere else and
   *  is not claimed for good (a transpose could still take it).  A `ThreadLocal` as `depth` is. */
  private val primesAllowed = new ThreadLocal[Boolean]:
    override def initialValue(): Boolean = false

  /** `p` read with [[primesAllowed]] set. */
  private def withPrimes[T](p: => Parser[T]): Parser[T] = Parser { in =>
    val previous = primesAllowed.get()
    primesAllowed.set(true)
    try p(in)
    finally primesAllowed.set(previous)
  }

  /** The primes right after a name, with no space between, when [[primesAllowed]]; otherwise none.
   *  It always succeeds, so a name without primes leaves no failure to compete with the real
   *  parse error's message. */
  private val primes: Parser[String] = Parser { in =>
    val source = in.source
    var end    = in.offset
    while primesAllowed.get() && end < source.length && source.charAt(end) == '\'' do end += 1
    val n = end - in.offset
    // not `"'" * n`: inside the grammar a string literal lifts to a parser, whose `*` is repetition
    Success(List.fill(n)('\'').mkString, in.drop(n))
  }

  /** Renders an irrational constant for the mode in force.
   *
   *  In exact mode `pi` and `e` need no symbolic-atom redesign: they become *requests for
   *  a rational approximation at the working precision*, which is all the exact tier ever
   *  promises about an irrational.  Outside exact mode they stay the `Double` they were.
   *
   *  @param d the constant's `Double` value
   *  @return a `_Rational` approximation in exact mode, the `_Number` otherwise
   */
  private def irrational(d: Double, exactly: Int => Option[_Rational]): _Value =
    exactPrecision.get() match
      case Some(digits) => exactly(digits).getOrElse(_Number(d))
      case None         => _Number(d)

  /** Wraps a production with the shared `ThreadLocal` depth guard so recursive
   *  positions fail cleanly instead of blowing the JVM stack.
   *  @param p the production to guard (by-name: productions are `lazy val`s)
   */
  private def depthGuarded(p: => Parser[_Expression]): Parser[_Expression] = Parser { in =>
    val d = depth.get()
    if d >= MaxDepth then Failure(s"expression exceeds maximum nesting depth of $MaxDepth", in)
    else
      depth.set(d + 1)
      try p(in)
      finally depth.set(d)
  }

  /** Guards `equationExpr` against unbounded parenthesis nesting. */
  private def guardedExpr: Parser[_Expression] = depthGuarded(equationExpr)

  /** Guards `signedPower` against unbounded `^` chaining.
   *
   *  The `power -> signedPower -> power` right-recursion bypasses `guardedExpr`
   *  (which is only entered via explicit parentheses and function argument lists),
   *  so `2^-2^-2^-...` would blow the JVM stack without this wrapper.
   */
  private def guardedSignedPower: Parser[_Expression] = depthGuarded(signedPower)

  /** Guards the parenthesised-logic branch of `notExpr` against unbounded nesting. */
  private def guardedLogicExpr: Parser[_Expression] = depthGuarded(logicExpr)

  /** A membership-expression argument: a full logic expression, not just arithmetic.
   *
   *  Membership degrees are truth values, so aggregating curves with the connectives
   *  (`defuzz(cold or warm, t, 0, 40)` -- the usual fuzzy-inference step) has to parse.
   *  Only the positions that genuinely take a membership expression use this; ordinary
   *  function arguments stay on `guardedExpr`, which keeps equations top-level only.
   */
  private def guardedMembership: Parser[_Expression] = guardedLogicExpr

  /** Guards the `not` right-recursion (`not not not ...`) against unbounded chaining. */
  private def guardedNotExpr: Parser[_Expression] = depthGuarded(notExpr)

  /** Guards the `implies` right-recursion against unbounded chaining. */
  private def guardedImplExpr: Parser[_Expression] = depthGuarded(implExpr)

  /** Returns `true` when `e` is syntactically a matrix (literal or matrix operation). */
  private def isMatrixShaped(e: _Expression): Boolean =
    e.isInstanceOf[_Matrix] || e.isInstanceOf[_MatrixOperation]

  /** Builds a sum node, choosing `MatSum` when either operand is matrix-shaped. */
  private def mkSum(x: _Expression, y: _Expression): _Expression =
    if isMatrixShaped(x) || isMatrixShaped(y) then MatSum(x, y) else Sum(x, y)

  /** Builds a product node, dispatching to `MatProduct` / `MatScale` / `Product`.
   *
   *  `M * y` with a non-literal `y` builds `MatProduct(M, y)` rather than
   *  `MatScale(y, M)`: `y` may be a variable bound to a matrix at eval time,
   *  and swapping the operands would silently commute the product.
   */
  private def mkMul(x: _Expression, y: _Expression): _Expression =
    (isMatrixShaped(x), isMatrixShaped(y)) match
      case (true, true)   => MatProduct(x, y)
      case (false, true)  => MatScale(x, y)
      case (true, false)  => y match
        case _Number(_) => MatScale(y, x)
        case _          => MatProduct(x, y)
      case (false, false) => Product(x, y)

  /** Re-applies the parser's operator dispatch to a tree whose leaves have changed (F_0089).
   *
   *  The parser picks `MatSum`/`MatProduct`/`MatScale` over `Sum`/`Product` from the operands'
   *  **shape**, which it can see only for literals. A definition substituted for a name after
   *  parsing leaves the scalar node a name was given: an exact matrix is a `_Matrix` definition,
   *  so `A * B` became `Product(_Matrix, _Matrix)`, which `scalar` cannot multiply — and once
   *  inside a `MatScale` it was read as a scale factor, a wrong answer. This rebuilds every `+`
   *  and `*` (negation is a `*`) through [[mkSum]] and [[mkMul]], bottom-up, so the result is the
   *  tree the substituted text would have parsed to. It **evaluates nothing**: a name bound to a
   *  dense matrix is still a name, so every answer that never involved a substituted matrix
   *  literal is unchanged. `/` and `^` always build `Ratio`/`Power`, as they do when parsed.
   *
   *  @param e the expression after substitution
   *  @return the same expression with matrix-shaped operands dispatched as the parser would
   */
  private[leonardo] def redispatch(e: _Expression): _Expression =
    e.rebuild(e.children.map(redispatch)) match
      case Sum(a, b) if isMatrixShaped(a) || isMatrixShaped(b)     => mkSum(a, b)
      case Product(a, b) if isMatrixShaped(a) || isMatrixShaped(b) => mkMul(a, b)
      case other                                                   => other

  /** The literal `-1` in whichever arithmetic tier is in force.
   *
   *  Subtraction is built as `a + (-1)·b`, so getting this wrong would quietly route
   *  *every* subtraction and negation through the promotion lattice's float contagion:
   *  `3 - 5` would leave the exact tier before it ever entered it.  The matrix form below
   *  stays a `_Number` deliberately — the dense matrix kernels compute in `Double`,
   *  so an exact `-1` would be demoted on contact anyway.
   */
  private def negOne: _Value = literalInt(-1)

  /** An integer literal synthesised by the grammar, in whichever tier is in force.
   *
   *  Any constant the *parser* invents — the `-1` of a negation, the `2` of `dfact`, the
   *  `10` of bare `log` — has to be built through here.  A hard-coded `_Number` would mix
   *  tiers and quietly pull the surrounding expression out of the exact one.
   *
   *  @param n the integer value
   *  @return a `_Rational` in exact mode, a `_Number` otherwise
   */
  /** A rounding mode (F_0448): a slot word, matched only in `round`'s last slot and not reserved (the
   *  `svd(A, full)` precedent), and only when the call closes after it, so `round(x, upper)` reads a
   *  variable `upper` as the number of decimals. */
  private def roundMode: Parser[RoundMode] =
    RoundMode.values.toList.map(m => literal(m.word) ^^^ m).reduce(_ | _) <~ guard(")")

  /** What follows `round(x, `: a mode, or a number of decimals with an optional mode. */
  private def roundTail: Parser[(Option[_Expression], RoundMode)] =
    roundMode ^^ (m => (Option.empty[_Expression], m)) |
    guardedExpr ~ opt("," ~> roundMode) ^^ { case n ~ m => (Some(n), m.getOrElse(RoundMode.Away)) }

  private def literalInt(n: Int): _Value =
    exactPrecision.get() match
      case Some(_) => _Rational(n)
      case None    => _Number(n)

  /** Negates `e`, choosing `MatScale(-1, e)` when `e` is matrix-shaped.
   *
   *  The `-1` is [[negOne]] in both arms: a bare `_Number(-1)` in the matrix arm demoted every
   *  exact matrix difference typed as literals (`[[1/2]] - [[1/3]]` came back `Double`), the
   *  numeric tier rule's commonest bug, found by F_0089's named-versus-literal comparison.
   */
  private def mkNeg(e: _Expression): _Expression =
    if isMatrixShaped(e) then MatScale(negOne, e) else Product(negOne, e)

  /** Applies `sign` to `e`, folding negation into leading numeric coefficients.
   *
   *  A negated literal folds to a negative `_Number` (`"-2"` -> `_Number(-2.0)`),
   *  and the sign folds into an existing leading coefficient (`"-3k"` -> `(-3.0 * k)`),
   *  keeping negated products round-trip stable.
   */
  private def applySign(sign: Option[String], e: _Expression): _Expression = (sign, e) match
    // Exact literals first: `_Number` is a widening extractor, so without these two a
    // negated exact literal would fold into an inexact one at parse time.
    case (Some("-"), r: _Rational)                => r.negate
    case (Some("-"), Product(r: _Rational, rest)) => Product(r.negate, rest)
    // An exact based literal negates to its exact integer (F_0336): through the widening `_Number` arm
    // below, `-0b101` under `exact on` was `-5.0`.  The base is not kept, as for a negated inexact one.
    case (Some("-"), b: _Based) if b.isExact                => b.rational.fold(mkNeg(e))(_.negate)
    case (Some("-"), Product(b: _Based, rest)) if b.isExact => b.rational.fold(mkNeg(e))(r => Product(r.negate, rest))
    case (Some("-"), _Number(n))                => _Number(-n)
    case (Some("-"), Product(_Number(k), rest)) => Product(_Number(-k), rest)
    case (Some("-"), MatScale(r: _Rational, m)) => MatScale(r.negate, m)
    case (Some("-"), MatScale(_Number(k), m))   => MatScale(_Number(-k), m)
    case (Some("-"), _)                         => mkNeg(e)
    case _                                      => e

  /** A word-boundary-guarded keyword: matches `word` only when not followed by an
   *  identifier character, so `and` never captures the prefix of a variable `andrew`.
   *  @param word the keyword text
   */
  private def kw(word: String): Parser[String] = (word + """(?![a-zA-Z0-9_])""").r

  /** A full logic expression -- the boolean connectives bind loosest, below `=`/`==`.
   *
   *  Precedence (tightest to loosest): `not` > `and` > `xor` > `or` > `implies`;
   *  `implies` is right-associative, the others left-fold.  So
   *  `a or b and c` is `a or (b and c)` and `x = 1 and y = 2` is `(x = 1) and (y = 2)`.
   */
  lazy val logicExpr: Parser[_Expression] = iffExpr

  /** Biconditional level (F_0322): the loosest connective, `a implies b iff c` being
   *  `(a implies b) iff c`, and **non-associative** -- `a iff b iff c` is a parse error, the way
   *  `a = b = c` is.  Chained, `iff` is associative classically but not in a many-valued logic, and
   *  a reading guessed for the reader would be right for half of them (the 6.26 lesson). */
  lazy val iffExpr: Parser[_Expression] = implExpr ~ opt(kw("iff") ~> implExpr) ^^
    {
      case l ~ Some(r) => Iff(l, r)
      case l ~ None    => l
    }

  /** Implication level: right-associative and the loosest connective. */
  lazy val implExpr: Parser[_Expression] = orExpr ~ opt(kw("implies") ~> guardedImplExpr) ^^
    {
      case l ~ Some(r) => Implies(l, r)
      case l ~ None    => l
    }

  /** Disjunction level: left-folding `or`. */
  lazy val orExpr: Parser[_Expression] = xorExpr ~ rep(kw("or") ~> xorExpr) ^^
    {
      case l ~ rs => rs.foldLeft(l)(Or.apply)
    }

  /** Exclusive-disjunction level: left-folding `xor`. */
  lazy val xorExpr: Parser[_Expression] = andExpr ~ rep(kw("xor") ~> andExpr) ^^
    {
      case l ~ rs => rs.foldLeft(l)(Xor.apply)
    }

  /** Conjunction level: left-folding `and`. */
  lazy val andExpr: Parser[_Expression] = notExpr ~ rep(kw("and") ~> notExpr) ^^
    {
      case l ~ rs => rs.foldLeft(l)(And.apply)
    }

  /** Negation level and the descent into the arithmetic grammar.
   *
   *  `equationExpr` is tried before the parenthesised-logic branch so ordinary
   *  arithmetic parentheses (`(x + 1) * 2`) keep parsing through `factor`; only when
   *  the arithmetic parse fails (`(a and b)`) is the group re-read as logic.
   *  `guardedExpr` stays bound to `equationExpr`, so `2 * (x = 1)` remains a parse
   *  error and equations stay top-level only.
   */
  lazy val notExpr: Parser[_Expression] =
    kw("not") ~> guardedNotExpr ^^ Not.apply |
    equationExpr                             |
    "(" ~> guardedLogicExpr <~ ")"

  /** Top-level grammar: an optional equation or equality relation.
   *
   *  Operators are tried longest-first (`>=` before `>`, `==` before `=`) so a
   *  two-character operator is never shadowed by its prefix.
   *  Non-associative: only one optional relation per expression, so `a = b = c` and
   *  `0 < x < 1` are both parse errors.  Chained comparisons are a separate feature.  `(a = b)` is valid as a sub-expression so a named
   *  equation can be bound: `h := x = 5`, then `solve(h, x)`.
   */
  lazy val equationExpr: Parser[_Expression] =
    // ORDER IS LOAD-BEARING: longest operator first, or `a >= b` would match `>` and then
    // fail on the stray `=`.  Same rule that already put `==` ahead of `=`.
    expr ~ opt((">=" | "<=" | "!=" | "==" | ">" | "<" | "=") ~ expr) ^^
    {
      case l ~ Some("==" ~ r) => _EqualityCheck(l, r)
      case l ~ Some(">=" ~ r) => _Comparison(l, CompareOp.Ge, r)
      case l ~ Some("<=" ~ r) => _Comparison(l, CompareOp.Le, r)
      case l ~ Some("!=" ~ r) => _Comparison(l, CompareOp.Ne, r)
      case l ~ Some(">"  ~ r) => _Comparison(l, CompareOp.Gt, r)
      case l ~ Some("<"  ~ r) => _Comparison(l, CompareOp.Lt, r)
      case l ~ Some(_ ~ r)    => _Equation(l, r)
      case l ~ None           => l
    }

  /** An expression with an optional leading sign, which belongs to the FIRST TERM (F_0070).
   *
   *  Until 3.8.2 this read `opt(sign) ~ simpleExpr` and applied the sign to the folded sum, so
   *  `-1 - 1` was `-(1 - 1) = 0` and `-x + y` was `-(x + y)` — since the grammar's first
   *  release.  It even broke the round trip: a sum the library printed as `(-3.0 + x)` read
   *  back as `-(3 + x)`, so a session Leonardo had saved itself could reload differently.  The
   *  sign is still read HERE rather than left to `signedPower`, so every single-term form
   *  (`-3k`, `-x*y`, `-(a + b)`, `-[[1, 2]]`) keeps exactly the tree it had: only the sums
   *  that were wrong change.
   */
  lazy val expr: Parser[_Expression] = opt("+" | "-") ~ term ~ rep(("+" | "-") ~ term) ^^
    {
      case sign ~ first ~ rights => additive(applySign(sign, first), rights)
    }

  /** A sequence of additive terms. */
  lazy val simpleExpr: Parser[_Expression] = term ~ rep(("+" | "-") ~ term) ^^
    {
      case left ~ rights => additive(left, rights)
    }

  /** Folds `+ t` / `- t` onto `left`, the one definition `expr` and `simpleExpr` share. */
  private def additive(left: _Expression, rights: List[String ~ _Expression]): _Expression =
    rights.foldLeft(left)
      {
        case (x, "+" ~ y) => mkSum(x, y)
        case (x, _ ~ y)   => mkSum(x, mkNeg(y))
      }

  /** Explicit `*` and `/` take a signed right operand; implicit multiplication takes an unsigned one.
   *
   *  This keeps `3-2` binding as subtraction rather than `3 * (-2)`.
   */
  lazy val term: Parser[_Expression] = signedPower ~ rep(("*" | "/") ~ signedPower | "" ~ power) ^^
    {
      case left ~ rights => rights.foldLeft(left)
        {
          case (x, "*" ~ y) => mkMul(x, y)
          case (x, "/" ~ y) => Ratio(x, y)
          case (x, ""  ~ y) => mkMul(x, y)
        }
    }

  /** A signed operand for positions after an explicit operator (`3 * -x`, `2^-x`). */
  lazy val signedPower: Parser[_Expression] = opt("+" | "-") ~ power ^^
    {
      case sign ~ e => applySign(sign, e)
    }

  /** Right-associative exponentiation: `2 ^ 3 ^ 2` parses as `2 ^ (3 ^ 2)`. */
  lazy val power: Parser[_Expression] = factor ~ opt("^" ~> guardedSignedPower) ^^
    {
      case b ~ Some(e) => Power(b, e)
      case b ~ None    => b
    }

  /** A grammar factor: function, functional, matrix literal, interval literal, value, or
   *  parenthesised expression.  The interval `[lo, hi]` (F_0008) comes after the matrix, whose
   *  rows are bracketed again, so `[[1, 2]]` is still a matrix. */
  lazy val factor: Parser[_Expression] =
    guard(letterAhead) ~> (function | functional) | matrixLiteral | intervalLiteral | value |
    "(" ~> guardedExpr <~ ")" | rootFactor

  /** The square-root prefix: `√13`, `2√13`, `√(x + 1)` (F_0231 Decision A).
   *
   *  It exists so that an exact surd **displays as `√13` and that display re-parses** -- a printed
   *  answer must read back as its own value (F_0241).  It applies to the factor that follows, so
   *  `√13^2` is `(√13)^2` and `2√13` is `2·√13` by implicit multiplication; it builds
   *  `Power(f, 1/2)` with the half from [[literalInt]], so in exact mode `√13` *is* the surd and
   *  outside it the `Double` root, exactly as `13^0.5` would be.  A symbol, so no word is reserved
   *  (2.13); the AsciiMath reader still turns `sqrt` into `(x)^(1/2)`.
   */
  lazy val rootFactor: Parser[_Expression] =
    "√" ~> factor ^^ (f => Power(f, Ratio(literalInt(1), literalInt(2))))

  /** Succeeds, consuming nothing, when the next non-blank character is a letter (F_0235).
   *
   *  Every keyword of [[function]] and [[functional]] starts with a letter (the Greek aliases `Γ`
   *  and `β` included), so anything else fails all ~330 of them at this offset — and did, one by
   *  one: a number in a matrix literal paid for them once as itself and again where `term`'s
   *  implicit multiplication tried another factor at the following `,`.  A 120×60 literal took
   *  3.75 s to parse on Node.  Failing every alternative at the same offset is what the guard
   *  saves, so the furthest-failure error a caller sees is the one it always was.
   */
  private val letterAhead: Parser[Unit] = Parser { in =>
    val at = handleWhiteSpace(in.source, in.offset)
    if at < in.source.length && Character.isLetter(in.source.charAt(at)) then Success((), in)
    else Failure("a function name", in)
  }

  /** An interval literal: `[lo, hi]` (F_0008).  An end typed as a decimal literal is read outward (F_0475). */
  lazy val intervalLiteral: Parser[_Expression] =
    "[" ~> (typedEnd(down = true) | guardedExpr) ~ ("," ~> (typedEnd(down = false) | guardedExpr)) <~ "]" ^^ {
      case lo ~ hi => _IntervalOf(lo, hi)
    }

  /** An interval end that is a decimal literal alone, signed or bracketed (`2.95`, `-0.1`, `(-0.1)`), followed by
   *  the `,` or `]` that closes it.  No lookbehind (`claude/crossbuild-and-web.md`). */
  private val TypedEnd = """\(?\s*[+-]?(\d+(\.\d*)?|\d*\.\d+)([eE][+-]?\d+)?\s*\)?(?=\s*[,\]])""".r

  /** An interval literal's end read from its text, outward (F_0475, Leonardo_Training/L_0129): the decimal
   *  written is exact, so where its nearest `Double` lies on the wrong side of it the end steps one ulp
   *  outward (the lower down, the upper up), and the interval contains the value typed, as the interval
   *  arithmetic's own results do.  An end that is exactly a `Double` (`1`, `0.5`) is unchanged.  Not in exact
   *  mode, whose literal is the exact decimal already; a computed end is left to the interval arithmetic.
   *
   *  @param down whether this is the lower end
   *  @return the end as a `_Number`, or a failure that lets [[guardedExpr]] read it */
  private def typedEnd(down: Boolean): Parser[_Expression] =
    TypedEnd ^? ({ case s if exactPrecision.get().isEmpty && outwardEnd(s, down).isDefined => outwardEnd(s, down).get },
                 _ => "not a decimal interval end")

  /** The `Double` at or outside the decimal `text` on `down`'s side, or `None` when `text` is not one finite
   *  decimal (an unbalanced bracket, an overflow). */
  private def outwardEnd(text: String, down: Boolean): Option[_Number] =
    val digits = text.filterNot(c => c == '(' || c == ')' || c.isWhitespace)
    Option.when(text.startsWith("(") == text.endsWith(")"))(digits).flatMap { t =>
      val d = t.toDouble
      for
        typed  <- _Rational.fromDecimalString(t)
        stored <- _Rational.fromDouble(d)
      yield
        val side = stored.compare(typed)
        _Number(if side == 0 then d else if down then (if side < 0 then d else Math.nextDown(d))
                else if side > 0 then d else Math.nextUp(d))
    }

  /** A matrix literal: `[[a, b], [c, d]]`.  All rows must have the same length. */
  lazy val matrixLiteral: Parser[_Expression] =
    "[" ~> rep1sep(matrixRow, ",") <~ "]" ^? (
      { case rows if rows.forall(_.size == rows.head.size) =>
          _Matrix(rows.size, rows.head.size, rows.flatten.toVector) },
      _ => "matrix rows must all have the same length"
    )

  /** A single row of a matrix literal. */
  lazy val matrixRow: Parser[List[_Expression]] = "[" ~> rep1sep(guardedExpr, ",") <~ "]"

  /** All mathematical function keywords and their AST mappings. */
  lazy val function: Parser[_Expression] =
    "exp(" ~> guardedExpr <~ ")"                                              ^^ Exp.apply      |
    "ln("  ~> guardedExpr <~ ")"                                              ^^ Ln.apply       |
    "log(" ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case e ~ None    => LogBase(e, literalInt(10))
      case e ~ Some(b) => LogBase(e, b)
    }                                                                                           |
    "sin(" ~> guardedExpr <~ ")"                                              ^^ Sin.apply      |
    "cos(" ~> guardedExpr <~ ")"                          ^^ Cos.apply                         |
    "tan(" ~> guardedExpr <~ ")"                          ^^ Tg.apply                         |
    "tg("  ~> guardedExpr <~ ")"                          ^^ Tg.apply                          |
    "asin(" ~> guardedExpr <~ ")"                         ^^ Asin.apply                        |
    "acos(" ~> guardedExpr <~ ")"                         ^^ Acos.apply                        |
    "atan(" ~> guardedExpr <~ ")"                         ^^ Atan.apply                        |
    "sinh("  ~> guardedExpr <~ ")"                        ^^ Sinh.apply                        |
    "cosh("  ~> guardedExpr <~ ")"                        ^^ Cosh.apply                        |
    "tanh("  ~> guardedExpr <~ ")"                        ^^ Tanh.apply                        |
    "asinh(" ~> guardedExpr <~ ")"                        ^^ Asinh.apply                       |
    "acosh(" ~> guardedExpr <~ ")"                        ^^ Acosh.apply                       |
    "atanh(" ~> guardedExpr <~ ")"                        ^^ Atanh.apply                       |
    "sech("  ~> guardedExpr <~ ")"                        ^^ Sech.apply                        |
    "csch("  ~> guardedExpr <~ ")"                        ^^ Csch.apply                        |
    "coth("  ~> guardedExpr <~ ")"                        ^^ Coth.apply                        |
    "sec("   ~> guardedExpr <~ ")"                        ^^ Sec.apply                         |
    "csc("   ~> guardedExpr <~ ")"                        ^^ Csc.apply                         |
    "cot("   ~> guardedExpr <~ ")"                        ^^ Cot.apply                         |
    "transpose(" ~> guardedExpr <~ ")"                    ^^ Transpose.apply                   |
    "det(" ~> guardedExpr <~ ")"                          ^^ Determinant.apply                  |
    // F_0160-F_0162: the linear-algebra prerequisites. `dot` and `trace` are scalars, `cross`
    // a vector in its first argument's shape.
    "trace(" ~> guardedExpr <~ ")"                        ^^ _Trace.apply                       |
    "dot("   ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")"  ^^ { case a ~ b => _Dot(a, b) }       |
    "cross(" ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")"  ^^ { case a ~ b => _Cross(a, b) }     |
    // F_0173: the row [[rows, cols]], or one dimension (1 or 2), a scalar.
    "size("  ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case a ~ None    => _Size(a)
      case a ~ Some(k) => _SizeAlong(a, k)
    }                                                                                                       |
    // F_0039: `fro` is a slot word, matched only here and not reserved (the svd `full`
    // precedent); the Frobenius form is tried first or `fro` would parse as a variable order.
    "norm(" ~> guardedExpr <~ ("," ~ "fro" ~ ")")          ^^ (a => _Norm(a, NormOrder.Frobenius)) |
    "norm(" ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case a ~ None    => _Norm(a)
      case a ~ Some(p) => _Norm(a, NormOrder.Of(p))
    }                                                                                                       |
    "inv(" ~> guardedExpr <~ ")"                          ^^ Inverse.apply                      |
    "pow(" ~> guardedExpr ~ "," ~ guardedExpr <~ ")"      ^^ { case b ~ _ ~ e => Power(b, e) }            |
    "at("  ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case m ~ _ ~ r ~ _ ~ c => _MatrixIndex(m, r, c) } |
    "eye("   ~> guardedExpr <~ ")"                                        ^^ IdentityMatrix.apply          |
    "zeros(" ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case n ~ None    => ZeroMatrix(n, n)
      case r ~ Some(c) => ZeroMatrix(r, c)
    }                                                                                                       |
    // expm(...) before eigen/eig: no prefix relation between them, but it keeps the matrix
    // functions that return a single matrix together, above those returning a row of them.
    "expm("   ~> guardedExpr <~ ")"                                       ^^ transform._Expm.apply         |   // F_0492: the closed form of A*t
    "chol("   ~> guardedExpr <~ ")"                                       ^^ _Cholesky.apply               |
    // F_0061 singular values.  `full` is a slot word, matched only here and not reserved
    // (Decision A); the two-argument form is tried first or `svd(A` would match and choke on
    // the comma.  `rank`'s tolerance is optional, relative to the largest singular value.
    "svd("    ~> guardedExpr <~ ("," ~ "full" ~ ")")                     ^^ (a => _Svd(a, full = true))   |
    "svd("    ~> guardedExpr <~ ")"                                       ^^ (a => _Svd(a))                |
    "pinv("   ~> guardedExpr <~ ")"                                       ^^ _PInv.apply                   |
    "rank("   ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")"             ^^ { case a ~ t => _Rank(a, t) } |
    "cond("   ~> guardedExpr <~ ")"                                       ^^ _Cond.apply                   |
    // F_0087: orthonormal bases read off the SVD at rank's tolerance (optional, relative).
    "nullspace(" ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ { case a ~ t => _NullSpace(Subspace.Null, a, t) }  |
    "orth("      ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ { case a ~ t => _NullSpace(Subspace.Range, a, t) } |
    // F_0055 block matrices.  The n-ary three take any number of blocks; `ones` follows the
    // `zeros` shape, its one-argument form the square matrix.
    "hcat("    ~> rep1sep(guardedExpr, ",") <~ ")"                        ^^ (bs => _HCat(bs))             |
    "vcat("    ~> rep1sep(guardedExpr, ",") <~ ")"                        ^^ (bs => _VCat(bs))             |
    "blkdiag(" ~> rep1sep(guardedExpr, ",") <~ ")"                        ^^ (bs => _BlkDiag(bs))          |
    "ones("    ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case n ~ None    => _Ones(n, n)
      case r ~ Some(c) => _Ones(r, c)
    }                                                                                                       |
    "repmat("  ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case m ~ r ~ c => _RepMat(m, r, c)
    }                                                                                                       |
    "kron("    ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")"                ^^ { case a ~ b => _Kron(a, b) }  |
    // 1-based and inclusive (Decision A), the at(A, i, j) convention.
    "submatrix(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) <~ ")" ^^ { case m ~ r0 ~ r1 ~ c0 ~ c1 => _SubMatrix(m, r0, r1, c0, c1) }        |
    "lu("     ~> guardedExpr <~ ")"                                       ^^ _LUDecomposition.apply        |
    "qr("     ~> guardedExpr <~ ")"                                       ^^ _QRDecomposition.apply        |
    "eigen("  ~> guardedExpr <~ ")"                                       ^^ _EigenDecomposition.apply     |
    "eig("    ~> guardedExpr <~ ")"                                       ^^ _EigDecomposition.apply       |
    "jordan(" ~> guardedExpr <~ ")"                                       ^^ _JordanDecomposition.apply    |
    // step(G, s, t) is the control-domain step RESPONSE; step(e) is the Heaviside unit step. The
    // 3-argument form is listed FIRST, or the 1-arg alternative matches and then chokes on
    // the comma -- the arity-overloading precedent of log(x) / log(x, b) and expect(...).
    "step("   ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case g ~ _ ~ sv ~ _ ~ tv           => _StepResponse(g, sv, tv)
    }                                                                                             |
    "step("   ~> guardedExpr <~ ")"                                       ^^ _Heaviside.apply           |
    "impulse(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case g ~ _ ~ sv ~ _ ~ tv           => _ImpulseResponse(g, sv, tv)
    }                                                                                             |
    "series("   ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ variable <~ ")" ^^ {
      case g ~ _ ~ h ~ _ ~ vv            => _Series(g, h, vv)
    }                                                                                             |
    "parallel(" ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ variable <~ ")" ^^ {
      case g ~ _ ~ h ~ _ ~ vv            => _Parallel(g, h, vv)
    }                                                                                             |
    "feedback(" ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ variable <~ ")" ^^ {
      case g ~ _ ~ h ~ _ ~ vv            => _Feedback(g, h, vv)
    }                                                                                             |
    // F_0055: the MPC prediction matrices, as the row [[Phi, Gamma]] (Decision D).
    "mpcMatrices(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) <~ ")" ^^ { case a ~ b ~ c ~ np ~ nc => _MpcMatrices(a, b, c, np, nc) }          |
    // F_0059: linearize(F, G, x, u, x0, u0[, affine]) -> [[A, B, C, D]] (or with F0, G0). The
    // state and input tuples are columns of names, minimize's form, or one bare name; `affine`
    // is a slot word, not reserved (the `svd(A, full)` precedent).
    "linearize(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> nameTuple) ~ ("," ~> nameTuple) ~
      ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ opt("," ~> "affine") <~ ")" ^^ {
      case f ~ g ~ x ~ u ~ x0 ~ u0 ~ aff => _Linearize(f, g, x, u, x0, u0, aff.isDefined) }                |
    // F_0060: ARX identification, predictor sign, several inputs and one output; the delay nk is
    // an explicit argument of the converters (Decision B). "arx(" cannot match "arxRegressors("
    // or "arx2tf(": the literal needs the parenthesis right after the name.
    "arxRegressors(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) <~ ")" ^^ { case u ~ y ~ na ~ nb ~ nk => _ArxRegressors(u, y, na, nb, nk) }        |
    "arx(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) <~ ")" ^^ { case u ~ y ~ na ~ nb ~ nk => _Arx(u, y, na, nb, nk) }                  |
    "arx2tf(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> variable) <~ ")" ^^ {
      case a ~ b ~ nk ~ z => _Arx2Tf(a, b, nk, z) }                                                       |
    "arx2ss(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case a ~ b ~ nk => _Arx2Ss(a, b, nk) }                                                              |
    // F_0092: the analysis functions at the prompt. tfpoles/tfzeros because zeros(r, c) is the
    // zero-matrix constructor (Decision A); the predicates keep their Scala names (Decision B).
    // "isStable(" cannot match "isStableDiscrete(": the literal needs the parenthesis next.
    "tfpoles(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _TfPoles(g, v) }               |
    "tfzeros(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _TfZeros(g, v) }               |
    "damp(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _Damp(g, v) }                     |   // F_0501
    // F_0094: the rest of the analysis at the prompt.
    "dcgain(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _DcGain(g, v) }                 |
    "margin(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _Margin(g, v) }                 |   // F_0491
    "ss2tf(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case m ~ v => _Ss2tf(m, v) }                   |   // F_0492
    "tf2ss(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _Tf2ss(g, v) }                   |   // F_0492
    "bode(" ~> guardedExpr ~ ("," ~> variable) ~ ("," ~> guardedExpr) <~ ")" ^^ { case g ~ v ~ w => _Bode(g, v, w) } |
    "nyquist(" ~> guardedExpr ~ ("," ~> variable) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case g ~ v ~ w => _Nyquist(g, v, w) }                                                               |
    "d2c(" ~> guardedExpr ~ ("," ~> variable) ~ ("," ~> variable) ~ ("," ~> guardedExpr) ~ ("," ~> c2dMethod) <~ ")" ^^ {
      case g ~ zv ~ sv ~ ts ~ m => _D2c(g, zv, sv, ts, m) }                                               |
    "routhTable(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _Routh(g, v) }              |
    "isStable(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ { case g ~ v => _IsStable(g, v) }             |
    "isStableDiscrete(" ~> guardedExpr ~ ("," ~> variable) <~ ")" ^^ {
      case g ~ v => _IsStable(g, v, discrete = true) }                                                    |
    // F_0134: the structural tests and their matrices, from (A, B) / (A, C) or a model row.
    // "obsv(" before "observable(" is not needed: the literals differ at the third letter.
    StructureKind.values.toList.map { k =>
      (k.word + "(") ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ { case a ~ x => _Structure(k, a, x) }
    }.reduceLeft(_ | _)                                                                                   |
    "acker(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ { case a ~ b ~ p => _Acker(a, b, p) } |
    // The model IS the 1x4 row, so stateSpace needs no node: the dfact -> mfact sugar precedent.
    "stateSpace(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case a ~ b ~ c ~ d => stateSpace(a, b, c, d) }                                                       |
    // The method is a slot word, always written, never reserved (the rk45 / pbfgs precedent).
    "c2d(" ~> guardedExpr ~ ("," ~> variable) ~ ("," ~> variable) ~ ("," ~> guardedExpr) ~
      ("," ~> c2dMethod) ~ opt("," ~> guardedExpr) <~ ")" ^? {
      // F_0009: a prewarp frequency follows tustin only.
      case g ~ sv ~ zv ~ ts ~ m ~ w if w.isEmpty || m == Tustin => _C2d(g, sv, zv, ts, m, w) }                                               |
    // F_0094: c2d of a model row, told from the transfer-function form by its three arguments and
    // tried after it, so `c2d(sys, T, zoh)` falls through once the five-argument form fails.
    "c2d(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> c2dMethod) <~ ")" ^^ {
      case sy ~ ts ~ m => _C2dModel(sy, ts, m) }                                                          |
    // F_0064: dlsim(sys, u, x0[, states]); `states` is a slot word (the svd(A, full) precedent).
    "dlsim(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ opt("," ~> "states") <~ ")" ^^ {
      case sy ~ u ~ x0 ~ st => _Dlsim(sy, u, x0, st.isDefined) }                                          |
    // F_0065: the Riccati family, one node over a RiccatiKind (the _DistributionQuery pattern).
    // "dlqr(" / "dlyap(" share no prefix with "dlsim(", and "kalmanGain(" none with "kalmanStep(".
    "dare("       ~> repsep(guardedExpr, ",") <~ ")" ^? riccati(RiccatiKind.Dare, 4)       |
    "dlqr("       ~> repsep(guardedExpr, ",") <~ ")" ^? riccati(RiccatiKind.Dlqr, 4)       |
    "dlyap("      ~> repsep(guardedExpr, ",") <~ ")" ^? riccati(RiccatiKind.Dlyap, 2)      |
    "kalmanGain(" ~> repsep(guardedExpr, ",") <~ ")" ^? riccati(RiccatiKind.KalmanGain, 4) |
    "kalmanStep(" ~> repsep(guardedExpr, ",") <~ ")" ^? riccati(RiccatiKind.KalmanStep, 7) |
    // Special functions. dfact(n) is sugar for mfact(n, 2), the same relationship
    // log(x) has with LogBase(x, 10).
    "fact("   ~> guardedExpr <~ ")"                                       ^^ Factorial.apply               |
    // The step is built in the tier currently in force: an inexact 2 here would make
    // dfact(n) mix tiers and fall out of the exact path that mfact(n, 2) takes.
    "dfact("  ~> guardedExpr <~ ")"       ^^ { n => MultiFactorial(n, literalInt(2)) }                     |
    "mfact("  ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case n ~ _ ~ k => MultiFactorial(n, k) }      |
    "lgamma(" ~> guardedExpr <~ ")"                                       ^^ LogGamma.apply                |
    // Special functions, analytic tier.
    // Probability.  `expect`/`variance` take a one- OR two-argument form, the same
    // shape `log(x)` / `log(x, b)` already established; the two-argument form names the
    // random variable, which is a BINDER and so must be parsed as a variable, not an expr.
    "normal("      ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _DistributionOf(DistKind.Normal, List(a, b)) }   |
    "uniform("     ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _DistributionOf(DistKind.Uniform, List(a, b)) }  |
    "binomial("    ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _DistributionOf(DistKind.Binomial, List(a, b)) } |
    "exponential(" ~> guardedExpr <~ ")"       ^^ { a => _DistributionOf(DistKind.Exponential, List(a)) }                            |
    "poisson("     ~> guardedExpr <~ ")"       ^^ { a => _DistributionOf(DistKind.Poisson, List(a)) }                                |
    // F_0132.  "hypergeometric(" cannot be shadowed by "geometric(": the literal is matched from
    // the start of the token, so the two never compete.
    "geometric("   ~> guardedExpr <~ ")"       ^^ { a => _DistributionOf(DistKind.Geometric, List(a)) }                              |
    "hypergeometric(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case n ~ k ~ d => _DistributionOf(DistKind.Hypergeometric, List(n, k, d)) }                                                     |
    // Statistics.  `mean` and `variance` accept a sample OR a distribution.
    "mean("        ~> guardedExpr <~ ")" ^^ { e => _Statistic(StatKind.Mean, e) }          |
    "pvariance("   ~> guardedExpr <~ ")" ^^ { e => _Statistic(StatKind.PVariance, e) }     |
    "stddev("      ~> guardedExpr <~ ")" ^^ { e => _Statistic(StatKind.StdDev, e) }        |
    "pstddev("     ~> guardedExpr <~ ")" ^^ { e => _Statistic(StatKind.PStdDev, e) }       |
    "covariance("  ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _PairStatistic(PairStatKind.Covariance, a, b) }  |
    "correlation(" ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _PairStatistic(PairStatKind.Correlation, a, b) } |
    // F_0062: the optional third argument is ridge's penalty -- an arity overload kept as an
    // optional group, so the two-argument form never matches first and chokes on the comma.
    "regress("     ~> guardedExpr ~ ("," ~> guardedExpr) ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case a ~ b ~ None    => _Regress(a, b)
      case a ~ b ~ Some(l) => _RidgeRegress(a, b, l) }                                                     |
    "wregress("    ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case a ~ b ~ w => _WeightedRegress(a, b, w) }                                                         |
    // F_0057: one recursive-least-squares update, state in and state out as [[theta', P']].
    "rls(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) <~ ")" ^^ { case t ~ p ~ f ~ y ~ l => _Rls(t, p, f, y, l) }                          |
    // F_0130: the options are slot words after the two operands, never reserved; with none the
    // published _Test is built as before.
    "ttest("       ~> guardedExpr ~ ("," ~> guardedExpr) ~ opt("," ~> slotWord("pooled")) ~ opt("," ~> alternativeWord) <~ ")" ^^ {
      case a ~ b ~ None ~ None => _Test(TestKind.TTest, a, b)
      case a ~ b ~ p ~ alt     => _TTest(a, b, p.isDefined, alt.getOrElse(Alternative.TwoSided)) }               |
    "confint("     ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _Test(TestKind.ConfInt, a, b) }   |
    "chisqtest("   ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _Test(TestKind.ChiSqTest, a, b) } |
    "chisqtest("   ~> guardedExpr <~ ")" ^^ _ChiSqTable.apply                                                         |
    // F_0131: the F distribution and its two tests.
    "fdist("       ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")" ^^ { case a ~ b => _DistributionOf(DistKind.FDist, List(a, b)) } |
    "vartest("     ~> guardedExpr ~ ("," ~> guardedExpr) ~ opt("," ~> alternativeWord) <~ ")" ^^ {
      case a ~ b ~ alt => _VarTest(a, b, alt.getOrElse(Alternative.TwoSided)) }                                  |
    "anova("       ~> guardedExpr ~ rep1("," ~> guardedExpr) <~ ")" ^^ { case g ~ gs => _Anova(g :: gs) }          |
    // proptest: the forms ending in an alternative are tried FIRST, since `less` would otherwise
    // parse as a free variable in an operand slot.
    "proptest(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> alternativeWord) <~ ")" ^^ {
      case x ~ n ~ p ~ alt => _PropTest(List(x, n, p), alt) }                                                    |
    "proptest(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> alternativeWord) <~ ")" ^^ {
      case x1 ~ n1 ~ x2 ~ n2 ~ alt => _PropTest(List(x1, n1, x2, n2), alt) }                                   |
    "proptest(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case x1 ~ n1 ~ x2 ~ n2 => _PropTest(List(x1, n1, x2, n2), Alternative.TwoSided) }                        |
    "proptest(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case x ~ n ~ p => _PropTest(List(x, n, p), Alternative.TwoSided) }                                         |
    // F_0050: the conjugate families and Bayesian updating.  `posterior` takes the likelihood
    // as a family with its unknown parameter left FREE (`binomial(10, p)`), so its second
    // argument is an ordinary expression that the node reads structurally at eval time.
    "betadist("    ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _DistributionOf(DistKind.BetaDist, List(a, b)) }  |
    "gammadist("   ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ b => _DistributionOf(DistKind.GammaDist, List(a, b)) } |
    "bayes("       ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case p ~ _ ~ l => _Bayes(p, l) }                                   |
    "posterior("   ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case p ~ _ ~ l ~ _ ~ d => _Posterior(p, l, d) }                                                                                |
    // F_0067: seeded draws by inversion (the optional fourth argument is the offset into the
    // stream, Decision B -- an optional group, so the three-argument form never chokes on a
    // comma) and a maximal-length PRBS. Both answer an n x 1 column (Decision A).
    "draw("        ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case d ~ n ~ s ~ o => _Draw(d, n, s, o) }                                                                                     |
    "prbs("        ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case o ~ n ~ s => _Prbs(o, n, s) }                                                                                            |
    // The two distribution families the inference tier needs.
    "studentt("    ~> guardedExpr <~ ")" ^^ { a => _DistributionOf(DistKind.StudentT, List(a)) }   |
    "chisq("       ~> guardedExpr <~ ")" ^^ { a => _DistributionOf(DistKind.ChiSquared, List(a)) } |    "pdf("      ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case d ~ _ ~ x => _DistributionQuery(Query.Pdf, d, List(x)) }      |
    "cdf("      ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case d ~ _ ~ x => _DistributionQuery(Query.Cdf, d, List(x)) }      |
    // F_0129: quantile dispatches on its first argument, a distribution or a sample, the
    // `variance` precedent; the optional third argument chooses type 6 or 7 for a sample.
    "quantile(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ opt("," ~> guardedExpr) <~ ")" ^^ {
      case x ~ p ~ m => _Quantile(x, p, m) }                                                                                         |
    "median("   ~> guardedExpr <~ ")" ^^ { e => _Statistic(StatKind.Median, e) }                                                     |
    "sort("     ~> guardedExpr <~ ")" ^^ _Sort.apply                                                                               |
    // F_0137: discrete-time Fourier analysis. "idft(" and "dft(" never compete: a literal is
    // matched from the start of the token.
    "dft("      ~> guardedExpr <~ ")" ^^ { x => _Dft(x, inverse = false) }                                                     |
    "idft("     ~> guardedExpr <~ ")" ^^ { x => _Dft(x, inverse = true) }                                                      |
    "conv("     ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")" ^^ { case x ~ h => _Conv(x, h) }                                  |
    "bincounts(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case x ~ lo ~ hi ~ k => _BinCounts(x, lo, hi, k) }                                                                           |
    "prob("     ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case d ~ _ ~ lo ~ _ ~ hi => _DistributionQuery(Query.Prob, d, List(lo, hi)) }                                               |
    // The predicate form: `prob(X < 2)`, `prob(0 < X and X < 1)`.  Takes a full LOGIC
    // expression so `and` is available, and is tried after the three-argument form so the
    // interval spelling is not shadowed.
    "prob("     ~> guardedLogicExpr <~ ")" ^^ { p => _DistributionQuery(Query.ProbOf, p, Nil) } |
    "expect("   ~> guardedExpr ~ "," ~ variable <~ ")" ^^ { case e ~ _ ~ v => _Expectation(e, Some(v)) }                          |
    "expect("   ~> guardedExpr <~ ")"                  ^^ { e => _Expectation(e, None) }                                          |
    "variance(" ~> guardedExpr ~ "," ~ variable <~ ")" ^^ { case e ~ _ ~ v => _Variance(e, Some(v)) }                             |
    // The ONE-argument form belongs to `statistics`, which dispatches on the argument:
    // a distribution delegates back to `probability.Moments`, a matrix is a sample.  The
    // two-argument form above stays the linearity rule table and is untouched.
    "variance(" ~> guardedExpr <~ ")"        ^^ { e => _Statistic(StatKind.Variance, e) }        |    "abs("     ~> guardedExpr <~ ")"                                     ^^ Abs.apply                     |
    // F_0501: the parts of a complex number.
    "re("      ~> guardedExpr <~ ")"                                     ^^ Re.apply                      |
    "im("      ~> guardedExpr <~ ")"                                     ^^ Im.apply                      |
    "arg("     ~> guardedExpr <~ ")"                                     ^^ Arg.apply                     |
    "conj("    ~> guardedExpr <~ ")"                                     ^^ Conj.apply                    |
    // F_0324: the integer parts, and the remainder with the divisor's sign.
    "floor("   ~> guardedExpr <~ ")"                                     ^^ Floor.apply                   |
    "ceil("    ~> guardedExpr <~ ")"                                     ^^ Ceil.apply                    |
    // F_0448: `round(x, mode)`, `round(x, n)` and `round(x, n, mode)`.  One production, so a nested
    // `round` is parsed once; `round(x, away)` is `round(x)`, the default mode.
    "round("   ~> guardedExpr ~ opt("," ~> roundTail) <~ ")" ^^ {
      case x ~ None                         => Round(x)
      case x ~ Some((None, RoundMode.Away)) => Round(x)
      case x ~ Some((None, m))              => RoundBy(x, m)
      case x ~ Some((Some(n), m))           => RoundTo(x, n, m)
    }                                                                                                       |
    "mod("     ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")"              ^^ { case a ~ b => Mod(a, b) }   |
    // F_0170: a decimal made exact, when asked for; the digits are optional.
    "rationalize(" ~> guardedExpr ~ opt("," ~> guardedExpr) <~ ")" ^^ { case e ~ d => _Rationalize(e, d) } |
    // F_0481: a Double's exact binary value.
    "dyadic("  ~> guardedExpr <~ ")"                       ^^ { x => _Dyadic(x) }                       |
    // F_0473: a value written to n decimals, for reading, and the digits an exact value carries.
    "decimal(" ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")" ^^ { case x ~ n => _Decimal(x, n) }          |
    "digits("  ~> guardedExpr <~ ")"                       ^^ { x => _Digits(x) }                       |
    // F_0056, Decision A (the numpy split): maximum/minimum are the element-wise JOIN, two or
    // more operands; max/min are the REDUCTION of one array.  No prefix clash: "max(" needs
    // the bracket right after the x, which "maximum(" does not have.
    "maximum("  ~> guardedExpr ~ rep1("," ~> guardedExpr) <~ ")" ^^ { case a ~ bs => _Join(Extreme.Max, a :: bs) } |
    "minimum("  ~> guardedExpr ~ rep1("," ~> guardedExpr) <~ ")" ^^ { case a ~ bs => _Join(Extreme.Min, a :: bs) } |
    "max("      ~> guardedExpr <~ ")"                    ^^ { e => _Extreme(Extreme.Max, e) }                    |
    "min("      ~> guardedExpr <~ ")"                    ^^ { e => _Extreme(Extreme.Min, e) }                    |
    "clamp("    ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case v ~ lo ~ hi => _Clamp(v, lo, hi) }                                                                |
    "softplus(" ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")" ^^ { case v ~ k => _Softplus(v, k) }            |
    "erf("     ~> guardedExpr <~ ")"                                     ^^ Erf.apply                     |
    "erfc("    ~> guardedExpr <~ ")"                                     ^^ Erfc.apply                    |
    "digamma(" ~> guardedExpr <~ ")"                                     ^^ Digamma.apply                 |
    "gammaP("  ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ x => GammaP(a, x) }            |
    "gammaQ("  ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case a ~ _ ~ x => GammaQ(a, x) }            |
    "betaI("   ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case x ~ _ ~ a ~ _ ~ b => BetaI(x, a, b) }                                                          |
    // Special integral functions. "Si("/"Ci("/"Ei(" are case-sensitive literals, so
    // they cannot shadow "sin(" and friends; "fresnelS(" is listed before "fresnelC(" only
    // for tidiness -- the two do not prefix each other.
    // Numeric sequences. `fib` alone takes the 3-argument seeded form, listed first
    // so the greedy 1-argument alternative cannot claim it and then choke on the comma.
    "fib("      ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case n ~ _ ~ a ~ _ ~ b => _Sequence(SeqKind.Fibonacci, n, List(a, b)) }                            |
    "fib("        ~> guardedExpr <~ ")" ^^ { n => _Sequence(SeqKind.Fibonacci, n)  }                      |
    "lucas("      ~> guardedExpr <~ ")" ^^ { n => _Sequence(SeqKind.Lucas, n)      }                      |
    "pell("       ~> guardedExpr <~ ")" ^^ { n => _Sequence(SeqKind.Pell, n)       }                      |
    "jacobsthal(" ~> guardedExpr <~ ")" ^^ { n => _Sequence(SeqKind.Jacobsthal, n) }                      |
    "catalan("    ~> guardedExpr <~ ")"                                  ^^ Catalan.apply                 |
    "harmonic("   ~> guardedExpr <~ ")"                                  ^^ Harmonic.apply                |
    // F_0005: each with the number of arguments it takes, gcd and lcm with two or more.
    NumberFunction.values.toList.map { f =>
      (f.word + "(") ~> rep1sep(guardedExpr, ",") <~ ")" ^? { case as if f.takes(as.size) => _NumberTheory(f, as) }
    }.reduceLeft(_ | _)                                                                                   |
    "binom(" ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case n ~ _ ~ k => Binom(n, k) }              |
    // F_0471: tabulate(e, r, c, m, n), the m-by-n matrix of e over two BINDERS; first, so the four-argument form
    // below cannot claim the input and then fail on the fifth argument.
    "tabulate(" ~> guardedExpr ~ ("," ~> variable) ~ ("," ~> variable) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) <~ ")" ^^ {
      case e ~ r ~ c ~ m ~ n => _TabulateMatrix(e, r, c, m, n) }                                          |
    // tabulate(e, k, lo, hi): k is a BINDER, lo/hi ordinary children (the _DefIntegral shape)
    "tabulate(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ lo ~ _ ~ hi => _Tabulate(e, v, lo, hi) }                                       |
    // F_0037: the same shape, folding the terms rather than listing them.  `tabulate` yields
    // the terms, these yield their total -- which is why a summation could not be converted
    // from the math editor until the nodes existed.
    "sum(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ lo ~ _ ~ hi => _Reduction(ReduceKind.Sum, e, v, lo, hi) }                     |
    "product(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ lo ~ _ ~ hi => _Reduction(ReduceKind.Product, e, v, lo, hi) }                 |
    "Si("       ~> guardedExpr <~ ")"                                    ^^ Si.apply                      |
    "Ci("       ~> guardedExpr <~ ")"                                    ^^ Ci.apply                      |
    "Ei("       ~> guardedExpr <~ ")"                                    ^^ Ei.apply                      |
    "li("       ~> guardedExpr <~ ")"                                    ^^ Li.apply                      |
    "fresnelS(" ~> guardedExpr <~ ")"                                    ^^ FresnelS.apply                |
    "fresnelC(" ~> guardedExpr <~ ")"                                    ^^ FresnelC.apply                |
    "Gamma("  ~> guardedExpr <~ ")"                                       ^^ Gamma.apply                   |
    // Greek aliases. No ReservedWords entry is needed: the variable regex is
    // ASCII-only, so no Greek letter can ever be a variable name and there is nothing to
    // collide with. toString keeps emitting the ASCII spelling, so :save scripts stay
    // portable to terminals that cannot render or type these.
    // Capital Beta is NOT offered: U+0392 is a homoglyph of Latin B, so BETA(2,3) and
    // B(2,3) would be indistinguishable on screen; lowercase beta is visually distinct.
    "Γ("  ~> guardedExpr <~ ")"                                          ^^ Gamma.apply                   |
    "β("   ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case x ~ _ ~ y => Beta(x, y) }                |
    "Beta("   ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case x ~ _ ~ y => Beta(x, y) }                |
    // Fuzzy tier: truth(x) converts a scalar degree into a truth value (and is the
    // printed form of a graded _Truth); the hedges and curves produce degrees directly.
    "truth("    ~> guardedExpr <~ ")"                                     ^^ _TruthOf.apply                |
    // F_0133: the normal forms, taking a full logic expression like the hedges do.
    // F_0322: logical equivalence of two formulas, a full logic expression on each side.
    "equivalent(" ~> guardedMembership ~ ("," ~> guardedMembership) <~ ")" ^^ { case f ~ g => _Equivalent(f, g) } |
    "cnf("      ~> guardedMembership <~ ")" ^^ (e => _NormalForm(NormalKind.CNF, e))                  |
    "dnf("      ~> guardedMembership <~ ")" ^^ (e => _NormalForm(NormalKind.DNF, e))                  |
    // F_0325 step 2: a minimal sum of products / product of sums, the cnf/dnf node's shape
    "mindnf("   ~> guardedMembership <~ ")" ^^ (e => _MinimalForm(MinimalKind.MinDNF, e))             |
    "mincnf("   ~> guardedMembership <~ ")" ^^ (e => _MinimalForm(MinimalKind.MinCNF, e))             |
    "very("     ~> guardedMembership <~ ")"                               ^^ Very.apply                    |
    "somewhat(" ~> guardedMembership <~ ")"                               ^^ Somewhat.apply                |
    "trimf("  ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case x ~ _ ~ a ~ _ ~ b ~ _ ~ c => TriMF(x, a, b, c)
    }                                                                                                      |
    "trapmf(" ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case x ~ _ ~ a ~ _ ~ b ~ _ ~ c ~ _ ~ d => TrapMF(x, a, b, c, d)
    }                                                                                                      |
    "gaussmf(" ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case x ~ _ ~ m ~ _ ~ s => GaussMF(x, m, s)
    }                                                                                                      |
    "sigmf(" ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case x ~ _ ~ a ~ _ ~ c => SigMF(x, a, c)
    }

  /** A slot word, matched whole: `pooledly` is not `pooled`. */
  private def slotWord(w: String): Parser[String] = s"$w(?![a-zA-Z0-9_])".r

  /** A one-sided alternative in a test's trailing slot (F_0130): `less` or `greater`. */
  private lazy val alternativeWord: Parser[Alternative] =
    (slotWord("less") ^^^ Alternative.Less) | (slotWord("greater") ^^^ Alternative.Greater)

  /** The method word in `defuzz`'s last slot (F_0136), word-boundary guarded so `momentum`
   *  is not read as `mom`. */
  private lazy val defuzzMethod: Parser[DefuzzMethod] =
    DefuzzMethod.values.toList.map[Parser[DefuzzMethod]](m => slotWord(m.word) ^^^ m).reduceLeft(_ | _)

  /** Direction token for `limit(expr, var, point, +/-)`. */
  private lazy val limitDir: Parser[LimitDir] = ("+" | "-") ^^ {
    case "+" => LimitDir.FromRight
    case "-" => LimitDir.FromLeft
  }

  /** All functional keywords (operators over bound variables) and their AST mappings. */
  lazy val functional: Parser[_Expression] =
    "limit("  ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ opt("," ~> limitDir) <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ pt ~ None      => _Limit(e, v, pt, LimitDir.Both)
      case e ~ _ ~ v ~ _ ~ pt ~ Some(dir) => _Limit(e, v, pt, dir)
    }                                                                                             |
    "laplace(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case e ~ _ ~ t ~ _ ~ s              => _Laplace(e, t, s)
    }                                                                                             |
    // F_0494: a model in named unknowns, after the three-argument form so that one is read as
    // before; the primes are read in the model only.
    // A fourth argument that is not a variable names both forms (F_0529), not a bare variable error.
    "laplace(" ~> withPrimes(guardedExpr) ~ ("," ~> unknownNames) ~ ("," ~> variable) ~
      // the empty regex skips the whitespace first, so the failure sits where variable's does, and replaces it
      ("," ~> (variable | ("""\s*""".r ~> failure("laplace takes laplace(f, t, s) or laplace(model, y, t, s[, initial])")))) ~
      opt("," ~> guardedExpr) <~ ")" ^^ {
      case e ~ us ~ t ~ s ~ init          => _LaplaceUnknown(e, us, t, s, init)
    }                                                                                             |
    // fourierSeries(...) is listed before fourier(...) so the longer keyword wins; the
    // two are different operations -- a series in t versus a transform into w.
    "fourierSeries(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ p ~ _ ~ n      => _FourierSeries(e, v, p, n)
    }                                                                                             |
    // F_0141: fourierCausal is the transform of x(t)·u(t); fourier is two-sided.
    "fourierCausal(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case e ~ _ ~ t ~ _ ~ w              => _FourierCausal(e, t, w)
    }                                                                                             |
    "fourier(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case e ~ _ ~ t ~ _ ~ w              => _Fourier(e, t, w)
    }                                                                                             |
    "invlaplace(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case f ~ _ ~ s ~ _ ~ t              => _InverseLaplace(f, s, t)
    }                                                                                             |
    // invztrans(...) is listed BEFORE ztrans(...) although neither is a prefix of the other,
    // so the order is not load-bearing here -- it simply keeps each transform beside its
    // inverse, as laplace/invlaplace are.  One-sided by design, matching laplace.
    "invztrans(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case f ~ _ ~ zv ~ _ ~ nv            => _InverseZTransform(f, zv, nv)
    }                                                                                             |
    "ztrans(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable <~ ")" ^^ {
      case x ~ _ ~ nv ~ _ ~ zv            => _ZTransform(x, nv, zv)
    }                                                                                             |
    // ode(rhs, depVar, indepVar, t0, y0, target): first-order IVP y' = rhs, y(t0) = y0,
    // evaluated at target.  depVar/indepVar are variables; rhs/t0/y0/target are expressions.
    // F_0051: the state may instead be a COLUMN of names, [[x], [v]], each bound to its
    // component -- a separate node, since _ODE's depVar is one published _Variable.  The
    // column form is tried first; a bare name cannot start with `[`, so the two never overlap.
    "ode(" ~> guardedExpr ~ "," ~ variableColumn ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case rhs ~ _ ~ ys ~ _ ~ t ~ _ ~ t0 ~ _ ~ y0 ~ _ ~ tgt => _ODESystem(rhs, ys, t, t0, y0, tgt)
    }                                                                                             |
    "ode(" ~> guardedExpr ~ "," ~ variable ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case rhs ~ _ ~ y ~ _ ~ t ~ _ ~ t0 ~ _ ~ y0 ~ _ ~ tgt => _ODE(rhs, y, t, t0, y0, tgt)
    }                                                                                             |
    // F_0051: the public step and trajectory, the method always named (slot-matched, not
    // reserved -- the minimize precedent).
    "odeStep(" ~> guardedExpr ~ ("," ~> odeStateSpec) ~ ("," ~> variable) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> odeMethod) <~ ")" ^^ {
      case rhs ~ st ~ t ~ t0 ~ y0 ~ h ~ m => _OdeStep(rhs, st, t, t0, y0, h, m)
    }                                                                                             |
    "odeSolve(" ~> guardedExpr ~ ("," ~> odeStateSpec) ~ ("," ~> variable) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> odeMethod) <~ ")" ^^ {
      case rhs ~ st ~ t ~ t0 ~ y0 ~ t1 ~ h ~ m => _OdeSolve(rhs, st, t, t0, y0, t1, h, m)
    }                                                                                             |
    // F_0417 fis(inputs, outputs, rules, inference): a fuzzy inference system, the owner's option 1.
    // The tables, the curves without their crisp argument, the quoted rules and the inference words
    // are read only in these slots; each rule is read here, so one that does not read is a parse
    // error naming it rather than a system that never builds.
    "fis(" ~> fisTable ~ ("," ~> fisTable) ~ ("," ~> fisRules) ~ ("," ~> fisInference) <~ ")" >> {
      case ins ~ outs ~ rules ~ inference =>
        val names = ins.map(_.name)
        rules.iterator.zipWithIndex
          .map((r, i) => FuzzyRuleText.read(r, names).left.map(w => s"fis rule ${i + 1}: $w"))
          .collectFirst { case Left(w) => w }
          .fold(success(_FuzzySystem(ins, outs, rules, inference): _Expression))(err)
    }                                                                                             |
    "evalfis(" ~> guardedExpr ~ ("," ~> guardedExpr) <~ ")" ^^ { case f ~ x => _EvalFis(f, x) } |
    // defuzz(e, v, lo, hi): centre-of-gravity defuzzification over [lo, hi].
    // The bounds are expressions for the same reason the integral's are (F_0040): a
    // defuzzification over `0` to `2*pi` is as ordinary as one over `0` to `10`.
    // F_0136: the method form is tried FIRST, the fib/step arity precedent; the method words
    // are slot-matched and not reserved.
    "defuzz(" ~> guardedMembership ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ defuzzMethod <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ l ~ _ ~ h ~ _ ~ m => _DefuzzifyBy(m, e, v, l, h)
    }                                                                                             |
    "defuzz(" ~> guardedMembership ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ l ~ _ ~ h => _Defuzzify(e, v, l, h)
    }                                                                                             |
    // taylor(e, v, point, n); maclaurin(e, v, n) is sugar for point = 0, the same
    // relationship log(x) has with LogBase(x, 10).
    "taylor(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ p ~ _ ~ n => _Taylor(e, v, p, n)
    }                                                                                             |
    "maclaurin(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ n => _Taylor(e, v, literalInt(0), n)
    }                                                                                             |
    // pade(e, v, m, n): the [m/n] rational approximant about zero.
    "pade(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ {
      case e ~ _ ~ v ~ _ ~ m ~ _ ~ n => _Pade(e, v, m, n)
    }                                                                                             |
    "derive("   ~> guardedExpr ~ "," ~ variable <~ ")"                                           ^^ { case e ~ _ ~ v             => _Derivative(e, v)            } |
    // The limits are ordinary EXPRESSIONS (F_0040).  They took `signedValue` -- an optional
    // sign and one atom -- until 2026-09-24, so `integral(sin(x), x, 0, 2*pi)` was a parse
    // error at the `*`: the commonest definite integral there is.  Every other bounded
    // construct (`ode`, `taylor`, `pade`, `laurent`, `tabulate`, `sum`) already took
    // `guardedExpr`, which also carries the nesting-depth guard an atom never needed.
    "integral(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")"  ^^ { case e ~ _ ~ v ~ _ ~ l ~ _ ~ u => _DefIntegral(e, v, l, u) } |
    "integral(" ~> guardedExpr ~ "," ~ variable <~ ")"                                           ^^ { case e ~ _ ~ v             => _Integral(e, v)              } |
    // Base conversion.  `tobase` covers any radix 2..36; `balanced` is ternary with
    // the {-1, 0, 1} digit set that the symmetric ternary logic already uses.
    "tobase(" ~> guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case e ~ _ ~ b => _ToBase(e, b) } |
    "balanced(" ~> guardedExpr <~ ")"                   ^^ { e              => _Balanced(e)  } |    // Laurent series.  The five-argument form states the pole order; the four-argument
    // form omits it and lets `singularitiesOf` detect it.  Longest first, or the 4-arg rule
    // would match and then choke on the extra comma.
    "laurent(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")" ^^ { case e ~ _ ~ v ~ _ ~ a ~ _ ~ m ~ _ ~ n => _Laurent(e, v, a, Some(m), n) } |
    "laurent(" ~> guardedExpr ~ "," ~ variable ~ "," ~ guardedExpr ~ "," ~ guardedExpr <~ ")"                     ^^ { case e ~ _ ~ v ~ _ ~ a ~ _ ~ n         => _Laurent(e, v, a, None, n)    } |    // Domain analysis.  The optional third argument selects the number system; it is
    // matched as a bare literal only in this position, so `real` and `complex` stay usable
    // as ordinary variable names everywhere else and need no `ReservedWords` entry.
    "domain(" ~> guardedExpr ~ "," ~ variable ~ opt("," ~> ("real" | "complex")) <~ ")"        ^^ { case e ~ _ ~ v ~ k          => _Domain(e, v, domainKind(k))          } |
    "differentiable(" ~> guardedExpr ~ "," ~ variable ~ opt("," ~> ("real" | "complex")) <~ ")" ^^ { case e ~ _ ~ v ~ k         => _Differentiable(e, v, domainKind(k))  } |
    "singularities(" ~> guardedExpr ~ "," ~ variable <~ ")"                                     ^^ { case e ~ _ ~ v             => _Singularities(e, v)                  } |
    // guardedLogicExpr, not guardedExpr: `logicExpr` sits ABOVE `equationExpr`, so this
    // accepts everything the narrower rule did -- "solve(x = 5, x)", "solve(h, x)",
    // "solve(x^2 - 4 > 0, x)" -- and additionally the connectives, which inequality solving needs for
    // "solve(2x > 2 and x < 5, x)".  With guardedExpr the argument stopped below `and`/`or`
    // and those spelled out as "'and' is a reserved word and cannot be used as a variable".
    "solve("    ~> guardedLogicExpr ~ "," ~ variable <~ ")"                                       ^^ { case e ~ _ ~ v             => _Solve(e, v)                 } |
    // equations is a matrix of _Equation nodes; variables are listed after the first comma.
    "solveSystem(" ~> guardedExpr ~ "," ~ rep1sep(variable, ",") <~ ")"                          ^^ { case eqs ~ _ ~ vars         => _SolveSystem(eqs, vars)      } |
    // Vector calculus: field/scalar, then the ORDERED coordinate tuple -- the same
    // shape as solveSystem, because the coordinate list is exactly as position-significant
    // as a solve-variable list and must never be inferred from freeVars.
    // The optional trailing coordinate system follows the tuple; omitted means
    // Cartesian, so every Cartesian spelling parses unchanged.
    "grad("      ~> guardedExpr ~ "," ~ rep1sep(variable, ",") ~ opt("," ~> coordSystem) <~ ")" ^^ { case f ~ _ ~ vs ~ s => _Grad(f, vs.toVector, cSys(s))      } |
    "div("       ~> guardedExpr ~ "," ~ rep1sep(variable, ",") ~ opt("," ~> coordSystem) <~ ")" ^^ { case f ~ _ ~ vs ~ s => _Div(f, vs.toVector, cSys(s))       } |
    "curl("      ~> guardedExpr ~ "," ~ rep1sep(variable, ",") ~ opt("," ~> coordSystem) <~ ")" ^^ { case f ~ _ ~ vs ~ s => _Curl(f, vs.toVector, cSys(s))      } |
    "laplacian(" ~> guardedExpr ~ "," ~ rep1sep(variable, ",") ~ opt("," ~> coordSystem) <~ ")" ^^ { case f ~ _ ~ vs ~ s => _Laplacian(f, vs.toVector, cSys(s)) } |
    "jacobian("  ~> guardedExpr ~ "," ~ rep1sep(variable, ",") ~ opt("," ~> coordSystem) <~ ")" ^^ { case f ~ _ ~ vs ~ s => _Jacobian(f, vs.toVector, cSys(s))  } |
    "hessian("   ~> guardedExpr ~ "," ~ rep1sep(variable, ",") ~ opt("," ~> coordSystem) <~ ")" ^^ { case f ~ _ ~ vs ~ s => _Hessian(f, vs.toVector, cSys(s))   } |
    // F_0010 optimization.  The symbolic four take the variable tuple as trailing varargs,
    // grad's convention; `minimize` takes it as a COLUMN of names, because a varargs tuple
    // cannot be followed by a starting point, bounds and a method.
    "stationary(" ~> guardedExpr ~ "," ~ rep1sep(variable, ",") <~ ")" ^^ { case f ~ _ ~ vs => _Stationary(f, vs.toVector) } |
    "convex("     ~> guardedExpr ~ "," ~ rep1sep(variable, ",") <~ ")" ^^ { case f ~ _ ~ vs => _Convex(f, vs.toVector)     } |
    "lagrange("   ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ rep1sep(variable, ",") <~ ")" ^^ {
      case f ~ _ ~ g ~ _ ~ vs => _Lagrange(f, g, vs.toVector) } |
    "kkt("        ~> guardedExpr ~ "," ~ guardedExpr ~ "," ~ guardedExpr ~ "," ~ rep1sep(variable, ",") <~ ")" ^^ {
      case f ~ _ ~ g ~ _ ~ h ~ _ ~ vs => _KKT(f, g, h, vs.toVector) } |
    // The method-only tail is tried FIRST: a method word would otherwise parse as a variable
    // in the lower-bound slot and the call would fail one argument later.
    "minimize("   ~> guardedExpr ~ ("," ~> variableColumn) ~ ("," ~> guardedExpr) ~ (
        ("," ~> minimizeMethod <~ ")") ^^ { m => (Option.empty[(_Expression, _Expression)], m) } |
        ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> minimizeMethod) <~ ")" ^^ {
          case lo ~ hi ~ m => (Some((lo, hi)), m) }
      ) ^^ { case f ~ vs ~ x0 ~ ((b, m)) => _Minimize(f, vs, x0, b, m) } |
    // F_0066: nlp(f, vars, x0, g, h[, lb, ub], method) -- minimize's shape with the two
    // constraint groups after the start; the method-only tail first, for the same reason.
    "nlp(" ~> guardedExpr ~ ("," ~> variableColumn) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) ~ (
        ("," ~> nlpMethod <~ ")") ^^ { m => (Option.empty[(_Expression, _Expression)], m) } |
        ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> nlpMethod) <~ ")" ^^ {
          case lo ~ hi ~ m => (Some((lo, hi)), m) }
      ) ^^ { case f ~ vs ~ x0 ~ g ~ h ~ ((b, m)) => _Nlp(f, vs, x0, g, h, b, m) } |
    // F_0053: qp(H, f, A, b, lb, ub) and qp(H, f, A, b, Aeq, beq, lb, ub). The two trailing
    // arguments are optional rather than a second alternative, so the 6-argument form never
    // matches first and chokes on the seventh.
    "qp(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ opt(("," ~> guardedExpr) ~ ("," ~> guardedExpr)) <~ ")" ^^ {
      case h ~ f ~ a ~ b ~ p5 ~ p6 ~ Some(p7 ~ p8) => _QP(h, f, a, b, Some((p5, p6)), p7, p8)
      case h ~ f ~ a ~ b ~ p5 ~ p6 ~ None          => _QP(h, f, a, b, None, p5, p6) } |
    // F_0011: lp(f, A, b, lb, ub) and lp(f, A, b, Aeq, beq, lb, ub), qp's optional-group shape.
    "lp(" ~> guardedExpr ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> guardedExpr) ~ opt(("," ~> guardedExpr) ~ ("," ~> guardedExpr)) <~ ")" ^^ {
      case f ~ a ~ b ~ p4 ~ p5 ~ Some(p6 ~ p7) => _LP(f, a, b, Some((p4, p5)), p6, p7)
      case f ~ a ~ b ~ p4 ~ p5 ~ None          => _LP(f, a, b, None, p4, p5) } |
    // F_0063: lsqfit in two forms, told apart by the second argument -- a COLUMN of parameter
    // names (the residual form) or one bare name, the independent variable (the curve-fit form,
    // Decision D). A bare name cannot start with `[`, so the two never overlap.
    "lsqfit(" ~> guardedExpr ~ ("," ~> variableColumn) ~ ("," ~> guardedExpr) ~ lsqTail ^^ {
      case r ~ ps ~ p0 ~ ((b, c)) => _LsqFit(r, ps, p0, b, c) } |
    "lsqfit(" ~> guardedExpr ~ ("," ~> variable) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~
      ("," ~> variableColumn) ~ ("," ~> guardedExpr) ~ lsqTail ^^ {
      case f ~ tv ~ td ~ yd ~ ps ~ p0 ~ ((b, c)) => _CurveFit(f, tv, td, yd, ps, p0, b, c) } |
    // F_0319: nsolve(F, [[x], [y]], x0[, lb, ub]) -- minimize's column of names, the bounds an optional
    // group (qp's shape); a cell of F is an expression meaning F = 0 or an equation l = r.
    "nsolve(" ~> guardedExpr ~ ("," ~> variableColumn) ~ ("," ~> guardedExpr) ~
      opt(("," ~> guardedExpr) ~ ("," ~> guardedExpr)) <~ ")" ^^ {
      case f ~ vs ~ x0 ~ Some(lo ~ hi) => _NSolve(f, vs, x0, Some((lo, hi)))
      case f ~ vs ~ x0 ~ None          => _NSolve(f, vs, x0, None) }

  /** `lsqfit`'s optional bounds and `cov`, closing the call (F_0063).  `cov` alone is tried
   *  FIRST, or it would parse as a variable in the lower-bound slot (the `minimize` method rule). */
  private lazy val lsqTail: Parser[(Option[(_Expression, _Expression)], Boolean)] =
    ("," ~> "cov" <~ ")") ^^^ ((Option.empty[(_Expression, _Expression)], true)) |
    (("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ opt("," ~> "cov") <~ ")") ^^ {
      case lo ~ hi ~ c => (Some((lo, hi)), c.isDefined) } |
    ")" ^^^ ((Option.empty[(_Expression, _Expression)], false))

  /** A Riccati-family node from its argument list, defined only at the arity the function takes
   *  (F_0065): a wrong count fails the production, so the call is a parse error rather than a
   *  node no evaluation could answer.
   *  @param kind  the function
   *  @param arity its argument count
   *  @return the partial builder `^?` applies */
  private def riccati(kind: RiccatiKind, arity: Int): PartialFunction[List[_Expression], _Expression] =
    case args if args.size == arity => _Riccati(kind, args)

  /** A column of variable names, `[[x], [y]]` — `minimize`'s variable tuple. */
  private lazy val variableColumn: Parser[Vector[_Variable]] =
    "[" ~> rep1sep("[" ~> variable <~ "]", ",") <~ "]" ^^ (_.toVector)

  /** A `fis(...)` table (F_0417): one row per variable, `[name, lo, hi, term, curve, ...]`.  Rows may
   *  differ in length, unlike a matrix's, since variables have different numbers of terms. */
  private lazy val fisTable: Parser[List[FisVariable]] =
    "[" ~> rep1sep(fisRow, ",") <~ "]"

  private lazy val fisRow: Parser[FisVariable] =
    ("[" ~> variable) ~ ("," ~> guardedExpr) ~ ("," ~> guardedExpr) ~ rep("," ~> variable ~ ("," ~> fisCurve)) <~ "]" ^^ {
      case v ~ lo ~ hi ~ terms => FisVariable(v.variable, lo, hi, terms.map { case t ~ ((w, ps)) => FisTerm(t.variable, w, ps) })
    }

  /** A curve in a `fis(...)` table: the prompt's curve word without its crisp argument, its arity checked. */
  private lazy val fisCurve: Parser[(String, List[_Expression])] =
    fisCurveOf("trapmf(", 4) | fisCurveOf("trimf(", 3) | fisCurveOf("gaussmf(", 2) | fisCurveOf("sigmf(", 2)

  /** One curve of [[fisCurve]]: the call written as a literal, so `CheckReservedWords` reads its word. */
  private def fisCurveOf(call: String, n: Int): Parser[(String, List[_Expression])] =
    val w = call.dropRight(1)
    (call ~> rep1sep(guardedExpr, ",") <~ ")") ^? (
      { case ps if ps.size == n => (w, ps) },
      ps => s"$w takes $n parameters in a fis table, not ${ps.size}")

  /** The quoted rules of a `fis(...)`: the one slot a string is read in (F_0417), with no quote or
   *  backslash inside, so the printed form needs no escapes. */
  private lazy val fisRules: Parser[List[String]] =
    "[" ~> rep1sep("\"[^\"\\\\]*\"".r ^^ (s => s.substring(1, s.length - 1)) ^? (
      { case s if !s.exists(c => c == '\n' || c == '\r') => s }, _ => "a fis rule is written on one line"), ",") <~ "]"

  /** `mamdani` with an optional defuzzification word and an optional grid size (F_0463), or `sugeno`: slot words,
   *  not reserved. */
  private lazy val fisInference: Parser[FuzzyInference] =
    (slotWord("mamdani") ~> opt("," ~> defuzzMethod) ~ opt("," ~> fisSamples) ^^ { case m ~ n =>
      FuzzyInference.Mamdani(m.getOrElse(DefuzzMethod.Centroid), n.getOrElse(DefaultDefuzzSamples)) }) |
      (slotWord("sugeno") ^^^ FuzzyInference.Sugeno)

  /** A Mamdani `fis(...)`'s output grid size, written as digits (F_0463); `fuzzyController` checks it. */
  private lazy val fisSamples: Parser[Int] =
    "[0-9]+(?![0-9a-zA-Z_.])".r ^? ({ case s if s.toIntOption.isDefined => s.toInt }, s => s"the grid size $s is too large")

  /** An ordered tuple of names written as a column, or one bare name (F_0059's `linearize`). */
  private lazy val nameTuple: Parser[Vector[_Variable]] =
    variableColumn | variable ^^ (v => Vector(v))

  /** How an ODE system's state is named (F_0051): a column of names, or one name. */
  private lazy val odeStateSpec: Parser[OdeState] =
    variableColumn ^^ (vs => OdeState.Components(vs)) | variable ^^ (v => OdeState.Whole(v))

  /** An ODE integration method, slot-matched.  `rk45` BEFORE `rk4`, longest first, or `rk4`
   *  matches the prefix and `5` is left dangling. */
  private lazy val odeMethod: Parser[OdeMethod] =
    "rk45" ^^^ OdeMethod.RK45 | "rk4" ^^^ OdeMethod.RK4 | "euler" ^^^ OdeMethod.Euler

  /** `minimize`'s method keyword, matched only in that slot so none of them is reserved. */
  private lazy val minimizeMethod: Parser[MinimizeMethod] =
    "pbfgs" ^^^ MinimizeMethod.ProjectedBFGS | "bfgs" ^^^ MinimizeMethod.BFGS |
    "newton" ^^^ MinimizeMethod.Newton | "gd" ^^^ MinimizeMethod.GradientDescent

  /** `c2d`'s method word (F_0092, F_0009), matched only in that slot, so none is reserved —
   *  `impulse` included, which names a function elsewhere and is matched here as a word.  Built
   *  from [[control.DiscretisationMethod.keyword]], the one list of the words (F_0110), longest
   *  first so that no word can match as the prefix of another. */
  private lazy val c2dMethod: Parser[DiscretisationMethod] =
    DiscretisationMethod.values.toList.sortBy(m => -DiscretisationMethod.keyword(m).length)
      .map(m => literal(DiscretisationMethod.keyword(m)) ^^^ m).reduce(_ | _)

  /** `nlp`'s method keyword, matched only in that slot so neither is reserved (F_0066). */
  private lazy val nlpMethod: Parser[NlpMethod] =
    "sqp" ^^^ NlpMethod.SQP | "auglag" ^^^ NlpMethod.AugLag

  /** The coordinate-system keyword of a vector operator.
   *
   *  `sphericalmaths` is listed BEFORE `spherical`, the longest-first rule the relational
   *  operators already follow: the shorter alternative matches the prefix and would leave
   *  `maths` dangling.
   */
  private lazy val coordSystem: Parser[String] =
    "cartesian" | "cylindrical" | "sphericalmaths" | "spherical"

  /** The coordinate system a vector operator was written in, defaulting to Cartesian. */
  private def cSys(s: Option[String]): CoordinateSystem = s match
    case Some("cylindrical")    => CoordinateSystem.Cylindrical
    case Some("spherical")      => CoordinateSystem.Spherical
    case Some("sphericalmaths") => CoordinateSystem.SphericalMaths
    case _                      => CoordinateSystem.Cartesian

  /** The domain-analysis number system, defaulting to the reals when unstated. */
  private def domainKind(k: Option[String]): DomainKind =
    if k.contains("complex") then DomainKind.Complex else DomainKind.Real

  /** A signed atom: an optional sign and one number, constant or variable.
   *
   *  **No longer used by the grammar** (F_0040).  It was what `integral`'s and `defuzz`'s
   *  bounds took, which made `integral(sin(x), x, 0, 2*pi)` a parse error; both now take
   *  `guardedExpr` like every other bounded construct.  Kept rather than deleted because it
   *  is a public member of a published module and removing one is a binary break for no gain
   *  -- a `lazy val` nothing forces costs nothing at run time, and the empty
   *  `mimaBinaryIssueFilters` list is a state worth preserving.
   */
  lazy val signedValue: Parser[_Expression] = opt("+" | "-") ~ value ^^
    {
      case sign ~ e => applySign(sign, e)
    }

  /** A bare value: number, constant, or variable. */
  lazy val value:    Parser[_Expression] = basedLiteral | number | namedConstant | constant | variable

  /** The named constants as symbols (F_0289): `pi`, `e`, `eulergamma`, `goldenratio` and the glyphs
   *  `π`, `γ`, `φ`, each a [[core._Constant]].  Tried before [[constant]], whose `pi` and `e` arms
   *  are therefore no longer reached; it keeps them, and its `_Value` type, because it is a public
   *  member of a published module.  In exact mode the node is marked exact, so it stays symbolic
   *  even under an environment that does not say exact mode — a library caller's exact parse.
   */
  lazy val namedConstant: Parser[_Expression] =
    """(eulergamma|goldenratio|pi|e)(?![a-zA-Z0-9_])""".r ^^ namedNode |
    """[πγφ]""".r                                         ^^ namedNode

  private def namedNode(word: String): _Expression =
    _Constant.named(word).fold[_Expression](_Variable(word))(k => _Constant(k, exactPrecision.get().isDefined))

  /** A based integer literal: `0b1011`, `0o17`, `0xff`, and `0t1T0` for balanced ternary.
   *
   *  **Listed before `number` in `value`**, and it has to be: the ordinary numeric regex
   *  happily matches the leading `0` of `0xff` and leaves `xff` behind to fail as a stray
   *  variable, so a later alternative never gets the chance.
   *
   *  The digits are word-boundary guarded so `0b1011x` is a parse error rather than a
   *  literal followed by a variable.
   */
  lazy val basedLiteral: Parser[_Value] =
    """0[bB][01]+(?![a-zA-Z0-9_])""".r        ^^ { s => based(s.drop(2), 2)  } |
    """0[oO][0-7]+(?![a-zA-Z0-9_])""".r       ^^ { s => based(s.drop(2), 8)  } |
    """0[xX][0-9a-fA-F]+(?![a-zA-Z0-9_])""".r ^^ { s => based(s.drop(2), 16) } |
    """0[tT][01Tt]+(?![a-zA-Z0-9_])""".r      ^^ { s =>
      _Based.parseBigBalanced(s.drop(2)).fold[_Value](_Number(Double.NaN))(n =>
        if exactPrecision.get().isDefined then _Based.ofExact(n, 3, balanced = true)   // F_0323
        else _Based.of(n.toDouble, 3, balanced = true))
    }

  /** Builds a based literal, or NaN when the digits do not parse (unreachable: the regex
   *  already restricts the digit set for each prefix).
   */
  private def based(digits: String, base: Int): _Value =
    // Read without a bound, then held to what a based value can represent exactly (F_0186): the
    // `Long` reader wrapped `0x10000000000000000` to `0`.
    // In exact mode the literal is exact (F_0323): a based integer written under `exact on` was a
    // `Double`, so `0b1010 + 0b0110` answered `16.0` with the `rationalize` note.
    _Based.parseBigDigits(digits, base).fold[_Value](_Number(Double.NaN))(n =>
      if exactPrecision.get().isDefined then _Based.ofExact(n, base) else _Based.of(n.toDouble, base))
  /** An unsigned floating-point literal.
   *
   *  Unsigned by design — a `-` is always a grammar operator, never part of the token.
   *  Scientific notation exponent signs (`3E-5`) are handled by the regex and are unaffected.
   */
  lazy val number:   Parser[_Value]     = """(\d+(\.\d*)?|\d*\.\d+)([eE][+-]?\d+)?""".r ^^ { s =>
    // Exact mode reads the literal AS WRITTEN, which is the whole reason the mode has to
    // exist at parse time: "0.1".toDouble is already the nearest dyadic, and no later stage
    // can recover the tenth that was meant.  _Rational.fromDecimalString keeps it a tenth.
    exactPrecision.get() match
      case Some(_) => _Rational.fromDecimalString(s).getOrElse(_Number(s.toDouble))
      case None    => _Number(s.toDouble)
  }

  /** The built-in constants `pi`, `e`, `i`, `inf`, `true`, `false`, and `unknown`, all
   *  word-boundary guarded.
   *
   *  `i` is the imaginary unit (`_Complex(0, 1)`); `3i` is implicit multiplication
   *  yielding `_Complex(0, 3)`, while `i1` or `idx` stay ordinary variables (`im` is the
   *  imaginary part since 3.9.2, F_0501).
   *  `true`/`false` are the boolean literals (`_Bool`) and `unknown` is the third Kleene
   *  truth value (`_Truth.Unknown`); the guard keeps `truex` an ordinary variable.
   */
  lazy val constant: Parser[_Value]     =
    // `_` belongs to a name (F_0203): without it in the guard `e_x` read as `e` and a dangling
    // `_x`, so a name the assignment accepted could never be read back.
    """pi(?![a-zA-Z0-9_])""".r  ^^ { _ => irrational(math.Pi, piAt) } |
    """e(?![a-zA-Z0-9_])""".r   ^^ { _ => irrational(math.E, eAt)   } |
    // F_0502: exact mode reads `i` as the exact unit, as it reads a literal exactly
    """i(?![a-zA-Z0-9_])""".r   ^^ { _ => if exactPrecision.get().isDefined then _ExactComplex.I else _Complex.of(0, 1) } |
    """inf(?![a-zA-Z0-9_])""".r ^^^ _Number(Double.PositiveInfinity) |
    """true(?![a-zA-Z0-9_])""".r    ^^^ _Bool(true)                 |
    """false(?![a-zA-Z0-9_])""".r   ^^^ _Bool(false)                |
    """unknown(?![a-zA-Z0-9_])""".r ^^^ _Truth.Unknown

  /** A user-defined variable name.
   *
   *  Matches `[a-zA-Z][a-zA-Z0-9_]*` and rejects any string in `ReservedWords`.
   *  The regex is greedy so `simplify` cannot fall back to variable `simplif` times `y`.
   *  Inside a `laplace` model a name may end in primes, `y''`, the derivative of an unknown (F_0494).
   */
  lazy val variable: Parser[_Variable]  = """[a-zA-Z][a-zA-Z0-9_]*""".r ~ primes ^? (
    { case s ~ p if !ReservedWords.contains(s) => _Variable(s + p) },
    { case s ~ _ => s"'$s' is a reserved word and cannot be used as a variable" }
  )

  /** The unknowns of a `laplace` model (F_0494): one name, or a row of them, `[[y, u]]`. */
  private lazy val unknownNames: Parser[List[_Variable]] =
    "[" ~> "[" ~> rep1sep(variable, ",") <~ "]" <~ "]" | variable ^^ (v => List(v))

  /** The top-level production: a full logic expression (connectives bind loosest;
   *  a plain arithmetic or equation expression passes through unchanged).
   */
  lazy val topLevel: Parser[_Expression] = logicExpr

  /** Parses `str` and returns a `ParseResult` containing the AST or an error message.
   *
   *  @param str   the input string to parse
   *  @param exact `Some(digits)` builds exact literals (`core._Rational`) and approximates
   *               the irrational constants to that working precision; `None`, the default,
   *               is the unchanged `Double` path.  Passed explicitly rather than read from
   *               an `Environment`, mirroring `logic.simplifyLogic`'s `symmetric` and
   *               `semantics` parameters — the parser predates any environment and has no
   *               business depending on one.
   *  @return `Success(expr)` on success, or `Failure`/`Error` with a description
   */
  def parse(str: String, exact: Option[Int] = None): ParseResult[_Expression] =
    val previous = exactPrecision.get()
    exactPrecision.set(exact)
    try parseAll(topLevel, str) match
      // F_0078: depth, not nesting, is what the walkers' stack pays for -- a flat chain of
      // terms is a deep tree that MaxDepth never sees. Refused here, with a message, rather
      // than accepted to overflow `simplify` in the browser a step later.
      case Success(e, next) if tooDeep(e) =>
        Failure(s"expression is deeper than $MaxExpressionDepth levels (a sum or product of " +
                s"that many terms is that deep)", next)
      case other => other
    finally exactPrecision.set(previous)
