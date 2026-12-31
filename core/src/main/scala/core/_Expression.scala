package it.grypho.scala.leonardo
package core


/** Base trait of every expression tree node, shared across all domains.
 *
 *  The dual-evaluation contract: `eval` returns `Right` when the expression fully reduces
 *  to a concrete [[_Value]]; `Left` when some variable is still free and the node is
 *  returned in its most-reduced symbolic form.
 *
 *  `children` / `rebuild` enable generic structural traversal so algorithms that visit
 *  every node type (`Substitute`, `Analysis`, …) do not need to match each case explicitly.
 *  Binder positions (e.g. the differentiation variable) are excluded from `children`;
 *  `rebuild` carries them through unchanged.
 *
 *  `freeVars` is cached per instance — computed once from `children`, then O(1).
 *  New node types inherit a correct default automatically.
 */
trait _Expression:
  /** Reduces this expression in the given environment.
   *  @param env variable bindings and display precision
   *  @return `Right(v)` when all free variables resolved to concrete values;
   *          `Left(e)` when reduction is partial or impossible
   */
  def eval(env: Environment): Either[_Expression, _Value]

  /** Sub-expressions subject to recursive structural traversal.
   *  Binder positions (e.g. the differentiation variable) are excluded.
   */
  def children: List[_Expression]

  /** Reconstructs the same node shape with replacement sub-expressions.
   *  @param newChildren replacements in the same order and count as `children`
   */
  def rebuild(newChildren: List[_Expression]): _Expression

  /** Cached set of free variable names; O(1) after the first access. */
  lazy val freeVars: Set[String] = children.flatMap(_.freeVars).toSet


/** Marker trait for a fully-reduced, concrete result — a number, a matrix, or a boolean —
 *  as opposed to a symbolic atom (free variable) that is not yet concrete.
 */
trait _Value extends _Expression


/** Marker trait for expression nodes whose children may receive per-element algorithm
 *  passes (derive, simplify, expand, integrate).
 *
 *  An algorithm may distribute over `children` and `rebuild` the same shape only when this
 *  trait is present **and** the distribution is mathematically valid for *all* such
 *  algorithms.  Linear containers qualify; product-like nodes that require product rules
 *  must not be marked.  Lives in `core` so domain packages can opt in without creating a
 *  cross-domain import.
 */
trait _ElementWise extends _Expression


/** Marker trait for a symbolic matrix node whose `children` are its cells in row-major
 *  order and whose `rebuild` preserves the `rows × cols` shape.
 *
 *  Lets `core` and `scalar` algorithms distribute a scalar function element-wise over a
 *  symbolic matrix argument (`exp(A)`, `sin(A)`, … over a matrix with free-variable cells)
 *  without importing the `matrix` package — they see only this marker and the generic
 *  `children` / `rebuild`.  Narrower than [[_ElementWise]] on purpose: only the matrix
 *  literal opts in.  The dense counterpart ([[_MatrixValue]]) is handled numerically and
 *  is not marked.
 */
trait _MatrixShaped extends _Expression:
  /** Number of rows in the symbolic matrix. */
  def rows: Int
  /** Number of columns in the symbolic matrix. */
  def cols: Int


/** Shape trait for a matrix **product** node `left · right`, exposing its two operands in order.
 *
 *  Lets a package below `matrix` recognise a matrix product structurally without importing
 *  `matrix` — the [[_MatrixShaped]] precedent.  `ode` reads a linear system `A·y` through it
 *  (F_0006): a literal coefficient builds `matrix.MatProduct`, and `ode` imports only `core`
 *  and `scalar`.  Recognising the node by class name instead would keep compiling after a
 *  rename and silently stop matching.  The operand order is the product's and is load-bearing,
 *  since a matrix product does not commute.
 */
trait _MatrixProductShaped extends _Expression:
  /** The left factor. */
  def left: _Expression
  /** The right factor. */
  def right: _Expression


/** Shape trait for a matrix **sum** node `left + right`, exposing its two operands.
 *
 *  The counterpart of [[_MatrixProductShaped]], for the same reason: `ode` recognises the affine
 *  system `A·y + b` written with a literal matrix, which builds `matrix.MatSum`.
 */
trait _MatrixSumShaped extends _Expression:
  /** The left operand. */
  def left: _Expression
  /** The right operand. */
  def right: _Expression


/** A node whose answer is phrased in a variable its operands need not name: `invlaplace(F, s, t)` answers a function of
 *  `t`, `integral(1, t)` is `t` (F_0548).
 *
 *  The variable stays out of `children`, so a substitution cannot rewrite it, and is reported free here.  Without that
 *  an unevaluated call read as a constant to the call around it, and `laplace(invlaplace(F, s, t), t, s)` answered
 *  `f(t)/s`.  Lives in `core` for the reason [[_MatrixShaped]] does: `scalar`, `transform` and `control` all have such
 *  nodes.
 */
trait _AnswersIn extends _Expression:
  /** The variable the answer is phrased in. */
  def answerVariable: _Variable

  /** The operands' free variables and [[answerVariable]]. */
  override lazy val freeVars: Set[String] = children.flatMap(_.freeVars).toSet + answerVariable.variable


/** Marker trait for a node that is notation for an ordinary expression it evaluates into (F_0488), even with
 *  free variables: `feedback(G, H, s)` is the rational it normalises to, `step(G, s, t)` the response in `t`.
 *
 *  A pass that reads an operand's *shape* (a limit's tiers, which differentiate and expand) cannot read such a call,
 *  and `limit((1 - feedback(G, 1, s))/s, s, 0)` was refused while the rational written out answered `2`.  The pass
 *  asks [[rewriteCalls]] first.  Lives in `core` so `scalar` can see the nodes `control` defines without importing it,
 *  the [[_MatrixShaped]] precedent.
 */
trait _Rewrites extends _Expression

/** `e` with every [[_Rewrites]] node replaced by the expression it evaluates into in `env` (F_0488), bottom-up, so a
 *  control call nested in another reads its operand already rewritten.  A node whose evaluation is itself (no rule
 *  applies) is kept.  An [[_AnswersIn]] node is evaluated with its answer's variable unbound (F_0548), so a session
 *  value of `p` does not reach the `p` a nested `laplace(f, t, p)` hands to the call around it.
 *
 *  @param e   the expression
 *  @param env the environment, with the variable a pass reads over left unbound
 *  @return the expression with no rewriting node left that could rewrite
 */
private[leonardo] def rewriteCalls(e: _Expression, env: Environment): _Expression =
  val kids  = e.children
  val next  = kids.map(rewriteCalls(_, env))
  // Rebuilt only when a child changed: an expression with no such call passes through as the same instance.
  val inner = if next.corresponds(kids)(_ eq _) then e else e.rebuild(next)
  inner match
    case r: _Rewrites => r.eval(answerScope(r, env)).toExpression
    case other        => other

/** `env` with the variable `e`'s answer is phrased in left unbound, when `e` is an [[_AnswersIn]] node. */
private def answerScope(e: _Expression, env: Environment): Environment = e match
  case a: _AnswersIn => env.withoutBindings(List(a.answerVariable.variable))
  case _             => env

/** Companion for the concrete real scalar value [[_Number]]. */
object _Number:

  /** Matches any value that **reads as a real number**, including an exact
   *  [[_Rational]] — the widening reader for the numeric tier.
   *
   *  This replaces the synthesized case-class extractor deliberately, and it is the single
   *  decision that let the exact tier be added without editing the hundred-odd
   *  `case _Number(x)` sites across the library.  The rule it establishes:
   *
   *  > `case _Number(x)` means "reads as the real number `x`".  Code that must *preserve*
   *  > exactness matches `case r: _Rational` explicitly, **and must place that case first**.
   *
   *  The default is therefore float contagion and exactness is opt-in, which is the safe
   *  direction: the worst a missed opt-in can do is degrade a result to the `Double`
   *  behaviour it already had, never produce a wrong one.  `scalar._Operation` is where the
   *  opt-in lives, and `RationalTest` pins the ordering it depends on.
   *
   *  Note this cannot change any existing behaviour: outside the parser's exact mode no
   *  `_Rational` is ever constructed, so the extra arm is unreachable and the `Double` path
   *  stays byte-identical.
   *
   *  @param e the expression to read
   *  @return `Some(d)` for a `_Number` or a `_Rational`, `None` otherwise
   */
  def unapply(e: _Expression): Option[Double] = e match
    case n: _Number   => Some(n.d)
    case r: _Rational => Some(r.toDouble)
    // F_0231: a surd reads as the real number it is -- float contagion, exactness opt-in.
    case s: _Surd     => Some(s.toDouble)
    // A based integer reads as its value: the base is a display property, so every
    // existing `case _Number(x)` site keeps matching and arithmetic simply yields decimal.
    case b: _Based    => Some(b.value)
    case _            => None

  private val factorTable: Array[Double] = Array.tabulate(16)(i => scala.math.pow(10.0, i))

  /** Rounds `d` to `precision` decimal places for display; returns `d` unchanged when it
   *  is NaN, infinite, or too large for the rounded value to fit in a `Long`.
   */
  private[core] def round(d: Double, precision: Int): Double =
    if !d.isFinite then d
    else
      val factor = if precision >= 0 && precision < factorTable.length then factorTable(precision)
                   else scala.math.pow(10, precision)
      // guard: d * factor must fit in Long, otherwise rounding is meaningless
      if scala.math.abs(d) * factor > Long.MaxValue.toDouble then d
      else (d * factor).round.toDouble / factor

  /** `d` as a display shows it at `precision` decimal places (F_0470): rounded by `round`, unless that would show a
   *  non-zero value as `0.0`, when it keeps `precision` **significant** digits instead, the rule an exact value has
   *  had since 4.N.  `1e-8` at five places is `1.0E-8`, not `0.0`.  Display only: `toString`, a format, keeps
   *  `round`.
   *  @param d         the value
   *  @param precision decimal places to show
   *  @return the value to render */
  private[leonardo] def displayed(d: Double, precision: Int): Double =
    val rounded = round(d, precision)
    if rounded != 0.0 || d == 0.0 || !d.isFinite then rounded
    else _Rational.exactDecimal(d).round(new java.math.MathContext(scala.math.max(precision, 1))).doubleValue

  /** Renders a `Double` identically on every platform (issue F_0003).
   *
   *  **Every display path must go through here rather than interpolating a `Double`.**
   *  Scala.js renders a `Double` the JavaScript way, not the Java way — `1` for `1.0`, and
   *  `0.00003` for `3.0E-5` — so a bare `s"$d"` produces a different string in a browser than
   *  on the JVM.  Since `toString` output is what `:save` writes and what the round-trip
   *  invariant re-parses, that would make the two builds serialise different dialects.
   *
   *  The JVM implementation is `d.toString`; the Scala.js one rebuilds the JDK's presentation.
   *  See `core/jvm-src` and `core/js-src`.
   */
  private[leonardo] def render(d: Double): String = DoubleRender.render(d)

/** Concrete real scalar value.
 *
 *  Rounding is a display concern only: `toString` and `display` round for output; `eval`
 *  propagates the stored `Double` as-is.  `±∞` serialises as `"inf"` / `"-inf"` for
 *  round-trip safety through the parser.
 *
 *  @param d the exact double-precision value
 */
case class _Number(d: Double) extends _Value:
  /** Renders this number at [[Environment.DefaultPrecision]] decimal places.
   *  `±∞` renders as `"inf"` / `"-inf"` for round-trip safety.
   */
  override def toString: String =
    if d.isPosInfinity then "inf"
    else if d.isNegInfinity then "-inf"
    else _Number.render(_Number.round(d, Environment.DefaultPrecision))

  /** Renders this number at `precision` decimal places for REPL display, or at `precision` significant digits when
   *  it would otherwise show a non-zero value as `0.0` (F_0470).
   *  @param precision number of decimal places to show
   */
  def display(precision: Int): String =
    if d.isPosInfinity then "inf"
    else if d.isNegInfinity then "-inf"
    else _Number.render(_Number.displayed(d, precision))

  /** Returns `Right(this)` — a concrete number needs no further reduction. */
  override def eval(env: Environment): Either[_Expression, _Value] = Right(this)

  override def children: List[_Expression] = List.empty
  override def rebuild(c: List[_Expression]): _Expression = this


/** Concrete boolean value — the result of a fully-reduced relation.
 *  @param b the truth value
 */
case class _Bool(b: Boolean) extends _Value:
  override def toString: String = b.toString
  /** Returns `Right(this)` — a concrete boolean needs no further reduction. */
  override def eval(env: Environment): Either[_Expression, _Value] = Right(this)
  override def children: List[_Expression] = List.empty
  override def rebuild(c: List[_Expression]): _Expression = this


/** A free variable: a symbolic atom that is not yet a concrete value.
 *
 *  `eval` returns `Right` only when `variable` is bound to a [[_Value]] in the environment;
 *  otherwise it stays `Left(this)`.
 *
 *  @param variable the variable name
 */
case class _Variable(variable: String) extends _Expression:
  override def toString: String = variable

  /** Looks up this variable in `env` and delegates `eval` to the bound value if found.
   *  @param env variable bindings; this variable's name is the lookup key
   */
  override def eval(env: Environment): Either[_Expression, _Value] =
    env.get(variable) match
      case Some(n) => n.eval(env)
      case None    => Left(this)

  override def children: List[_Expression] = List.empty
  override def rebuild(c: List[_Expression]): _Expression = this
  override lazy val freeVars: Set[String] = Set(variable)


extension (result: Either[_Expression, _Value])
  /** Collapses an `eval` result back to a plain [[_Expression]].
   *  Used when rebuilding a symbolic node from partially-reduced operands.
   */
  def toExpression: _Expression = result match
    case Left(e)  => e
    case Right(v) => v
