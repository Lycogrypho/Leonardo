package it.grypho.scala.leonardo
package scalar

import core.*
import scala.math.{pow, exp, log, sin, cos, tan, asin, acos, atan}


/** Attempts to compile expression `e` into a raw `Double => Double` closure over `v`,
 *  resolving any other free variables from `env`.
 *
 *  When `Some(f)` is returned, `f(x)` evaluates `e` with `v` bound to `x` at full
 *  `Double` precision with no per-sample allocation, no tree traversal, and no environment
 *  lookup — O(1) per sample after compilation.  This is the fast path in `_DefIntegral.eval`
 *  (Simpson's rule) and in [[sample]].
 *
 *  `None` is returned for expressions that contain unresolvable symbolic nodes
 *  (`_Derivative`, `_Integral`, unbound variables, complex values, etc.).
 *
 *  @param e   the expression to compile
 *  @param v   the free variable that maps to the closure argument `x`
 *  @param env environment for resolving any other free variables
 *  @return `Some(f)` when the expression is fully compilable, `None` otherwise
 */
def compile(e: _Expression, v: _Variable, env: Environment): Option[Double => Double] =
  kernel(e, Leaves(Map(v.variable -> ((x, _) => x))), env).map(k => (x: Double) => k.at(x, NoArgs))

/** Compiles `e` into a closure over several variables, read positionally (F_0058).
 *
 *  `f(xs)` evaluates `e` with `vars(i)` bound to `xs(i)`; `xs` must hold one value per
 *  variable, in the order given.  Any other free name is resolved from `env` at compile time,
 *  and a name in `vars` shadows a binding of the same name in `env`.  The closure is pure — it
 *  reads `xs` and writes nothing — so one compiled function may be shared across threads, and
 *  the caller may reuse its argument array between calls.
 *
 *  It is the same table as the one-variable form, not a second one: a node the table does not
 *  cover declines both, and a function added to it reaches both.
 *
 *  @param e    the expression to compile
 *  @param vars the variables, in argument order; a repeated name declines
 *  @param env  environment for resolving every other free variable
 *  @return `Some(f)` when the expression is fully compilable, `None` for a node the table does
 *          not cover, a free name neither in `vars` nor bound to a number, or a repeated variable
 */
def compile(e: _Expression, vars: Seq[_Variable], env: Environment): Option[Array[Double] => Double] =
  positionalLeaves(vars).flatMap(kernel(e, _, env)).map(k => (xs: Array[Double]) => k.at(0.0, xs))

/** Compiles a symbolic matrix into a closure returning its cells, row-major (F_0058).
 *
 *  The cells are compiled exactly as [[compile]] compiles one expression, over the same
 *  positional variables, so a Jacobian built by `jacobian(F, x, y, …)` evaluates in one call
 *  without walking the tree.  The argument must already BE a matrix — a `_MatrixShaped` literal
 *  or a dense value; a matrix operation is not evaluated here, so evaluate it first.  Each call
 *  returns a fresh array of `rows · cols` values.
 *
 *  @param m    the matrix to compile
 *  @param vars the variables, in argument order; a repeated name declines
 *  @param env  environment for resolving every other free variable
 *  @return `Some(f)` when every cell compiles, `None` for a non-matrix or any cell that declines
 */
def compileMatrix(m: _Expression, vars: Seq[_Variable], env: Environment): Option[Array[Double] => Array[Double]] =
  val cells = m match
    case s: _MatrixShaped => Some(s.children)
    case d: _MatrixValue  => Some(d.toVector.toList.map(_Number(_)))
    case _                => None
  for
    leaves <- positionalLeaves(vars)
    cs     <- cells
    ks      = cs.map(kernel(_, leaves, env))
    if ks.forall(_.isDefined)
  yield
    val compiled = ks.flatten.toArray
    (xs: Array[Double]) => compiled.map(_.at(0.0, xs))


/** The cells of a problem at a point of `vars`, as `eval` reads them, compiled where the table allows (F_0511).
 *
 *  For a driver that evaluates the same cells thousands of times and whose answers must be those of
 *  the tree.  Each cell is compiled on its own; one the table does not cover is evaluated as a tree,
 *  and so is any cell at a point where its closure gives no finite number: `abs(ln(-1))` is `π` for
 *  `eval`, through the complex logarithm, and NaN for a closure.  The converse, a closure answering
 *  where `eval` declines, is what the **strict** compilation excludes: see [[strictKernel]].
 *
 *  @param cells the expressions
 *  @param vars  the variables, in argument order; the last of a repeated name is the one read
 *  @param env   environment for resolving every other free variable
 *  @return the cells' values at a point, `None` when one is not a finite real there
 */
private[leonardo] def evaluatorOf(cells: Vector[_Expression], vars: Vector[_Variable],
                                  env: Environment): Array[Double] => Option[Array[Double]] =
  val leaves   = Leaves(byPosition(vars.map(_.variable)), strict = true)
  val compiled = cells.map(kernel(_, leaves, env)).toArray
  (xs: Array[Double]) =>
    lazy val at = vars.indices.foldLeft(env)((acc, i) => acc.withBinding(vars(i).variable, _Number(xs(i))))
    def tree(i: Int): Double = cells(i).eval(at) match
      case Right(_Number(d)) => d
      case _                 => Double.NaN
    val out = new Array[Double](cells.size)
    var i   = 0
    var ok  = true
    while ok && i < out.length do
      val fast = compiled(i) match
        case Some(k) => k.at(0.0, xs)
        case None    => Double.NaN
      out(i) = if fast.isFinite then fast else tree(i)
      ok = out(i).isFinite
      i += 1
    Option.when(ok)(out)


/** A compiled expression: the one shape every `compile` form is built from.
 *
 *  A leaf reads exactly one of its two arguments — `x` in the one-variable form, `xs` in the
 *  positional one — so the table below is written once and serves both, and the one-variable
 *  form keeps its promise of no allocation per sample (wrapping `x` in an array would break it).
 *  A trait rather than a function type so the call is a primitive `double` method, with no
 *  boxing at any node.
 */
private trait Kernel:
  def at(x: Double, xs: Array[Double]): Double

/** A constant leaf, recognised by the node above it so it is read without a call. */
private final class ConstK(val d: Double) extends Kernel:
  def at(x: Double, xs: Array[Double]): Double = d

/** A positional variable `xs(i)`, recognised by the node above it so it is read without a call. */
private final class ArgK(val i: Int) extends Kernel:
  def at(x: Double, xs: Array[Double]): Double = xs(i)

/** The empty positional argument the one-variable form passes. */
private val NoArgs: Array[Double] = Array.emptyDoubleArray

/** How each variable is read, and whether the compilation is the strict one of [[evaluatorOf]]. */
private final class Leaves(reads: Map[String, Kernel], val strict: Boolean = false):
  def get(name: String): Option[Kernel] = reads.get(name)
  def occursIn(e: _Expression): Boolean = e.freeVars.exists(reads.contains)

/** `xs(i)` for the i-th name; a repeated name reads its last position, as a later binding shadows
 *  an earlier one. */
private def byPosition(names: Seq[String]): Map[String, Kernel] = names.zipWithIndex.map((n, i) => n -> ArgK(i)).toMap

/** One leaf per variable reading `xs(i)`; `None` when a name repeats. */
private def positionalLeaves(vars: Seq[_Variable]): Option[Leaves] =
  val names = vars.map(_.variable)
  Option.when(names.distinct.size == names.size)(Leaves(byPosition(names)))

// The combinators below do two things the measurement asked for (F_0058, Done.md): an operation
// whose operands are all constant is computed ONCE, here, rather than per call; and an operand
// that is a constant or a positional variable is read in place rather than through `at`. Both
// apply `f` to exactly the doubles the plain closure would, so the answers are bit-identical --
// only the number of interface calls per evaluation falls. The full constant/variable matrix is
// spelled out for the four arithmetic operators alone, where a call is a large share of the cost;
// a special function costs far more than the call that reaches it, so it only gets the folding.

// Scala 3.3.9 warns (E197) that each SAM lambda below is a new anonymous class at every inline site.
// That duplication IS the design: every operator gets its own kernel class with its `f` inlined, which is
// what makes the compiled path 7-10x faster than `eval` (F_0058).  Silenced here, and only here.
@annotation.nowarn("msg=New anonymous class definition will be duplicated")
private inline def lift1(ka: Kernel)(inline f: Double => Double): Kernel = ka match
  case c: ConstK => ConstK(f(c.d))
  case a: ArgK   => val i = a.i; (_, xs) => f(xs(i))
  case _         => (x, xs) => f(ka.at(x, xs))

@annotation.nowarn("msg=New anonymous class definition will be duplicated")
private inline def fold2(ka: Kernel, kb: Kernel)(inline f: (Double, Double) => Double): Kernel = (ka, kb) match
  case (a: ConstK, b: ConstK) => ConstK(f(a.d, b.d))
  case _                      => (x, xs) => f(ka.at(x, xs), kb.at(x, xs))

@annotation.nowarn("msg=New anonymous class definition will be duplicated")
private inline def fold3(ka: Kernel, kb: Kernel, kc: Kernel)
                        (inline f: (Double, Double, Double) => Double): Kernel = (ka, kb, kc) match
  case (p: ConstK, q: ConstK, r: ConstK) => ConstK(f(p.d, q.d, r.d))
  case _                                 => (x, xs) => f(ka.at(x, xs), kb.at(x, xs), kc.at(x, xs))

@annotation.nowarn("msg=New anonymous class definition will be duplicated")
private inline def lift2(ka: Kernel, kb: Kernel)(inline f: (Double, Double) => Double): Kernel = (ka, kb) match
  case (a: ConstK, b: ConstK) => ConstK(f(a.d, b.d))
  case (a: ConstK, b: ArgK)   => val (c, j) = (a.d, b.i); (_, xs) => f(c, xs(j))
  case (a: ArgK, b: ConstK)   => val (i, c) = (a.i, b.d); (_, xs) => f(xs(i), c)
  case (a: ArgK, b: ArgK)     => val (i, j) = (a.i, b.i); (_, xs) => f(xs(i), xs(j))
  case (a: ConstK, _)         => val c = a.d; (x, xs) => f(c, kb.at(x, xs))
  case (_, b: ConstK)         => val c = b.d; (x, xs) => f(ka.at(x, xs), c)
  case (a: ArgK, _)           => val i = a.i; (x, xs) => f(xs(i), kb.at(x, xs))
  case (_, b: ArgK)           => val j = b.i; (x, xs) => f(ka.at(x, xs), xs(j))
  case _                      => (x, xs) => f(ka.at(x, xs), kb.at(x, xs))

private inline def unary(a: _Expression, leaves: Leaves, env: Environment)
                        (inline f: Double => Double): Option[Kernel] =
  kernel(a, leaves, env).map(ka => lift1(ka)(f))

/** The four arithmetic operators: every constant/variable pairing specialised. */
private inline def arith(a: _Expression, b: _Expression, leaves: Leaves, env: Environment)
                        (inline f: (Double, Double) => Double): Option[Kernel] =
  for ka <- kernel(a, leaves, env); kb <- kernel(b, leaves, env) yield lift2(ka, kb)(f)

private inline def binary(a: _Expression, b: _Expression, leaves: Leaves, env: Environment)
                         (inline f: (Double, Double) => Double): Option[Kernel] =
  for ka <- kernel(a, leaves, env); kb <- kernel(b, leaves, env) yield fold2(ka, kb)(f)

private inline def ternary(a: _Expression, b: _Expression, c: _Expression,
                           leaves: Leaves, env: Environment)
                          (inline f: (Double, Double, Double) => Double): Option[Kernel] =
  for ka <- kernel(a, leaves, env); kb <- kernel(b, leaves, env); kc <- kernel(c, leaves, env)
  yield fold3(ka, kb, kc)(f)

/** The compilation of `e`: the table, held to `eval`'s own answers when the leaves are strict. */
private def kernel(e: _Expression, leaves: Leaves, env: Environment): Option[Kernel] =
  if leaves.strict then strictKernel(e, leaves, env) else table(e, leaves, env)

/** `table` with its differences from `eval` closed (F_0511), so that a finite value of the closure is
 *  the value of the tree.
 *
 *  - **A zero factor is zero**, as it is for `eval`.
 *  - **A non-finite intermediate is NaN**, which every node above hands on, where the plain closure lets
 *    `exp(-1/x^2)` at `0` go through `-∞` to a finite `0` and `eval` declines it.  `Sum` and `Product`
 *    are left alone, since `eval` itself carries an overflow through them.
 *  - **A part without variables is `eval`'s value of it**, computed once: `10^20 + 1 - 10^20` over exact
 *    numbers is `1`, which two roundings would make `0`.  This also covers a part the table does not,
 *    such as a definite integral used as a coefficient. */
private def strictKernel(e: _Expression, leaves: Leaves, env: Environment): Option[Kernel] =
  def closedValue: Option[Kernel] =
    def number(x: _Expression): Option[Kernel] = x.eval(env) match
      case Right(_Number(d)) if d.isFinite => Some(ConstK(d))
      case _                               => None
    number(e).orElse(number(foldConstants(e, env)))
  table(e, leaves, env) match
    case leaf if e.children.isEmpty               => leaf
    case Some(_: ConstK)                          => closedValue
    case None                                     => if leaves.occursIn(e) then None else closedValue
    case some @ Some(k) => e match
      case _: Sum | _: Product | _: Ratio | _: Power => some   // strict in the table
      case _                                         => Some((x, xs) => finiteOrNaN(k.at(x, xs)))

private inline def finiteOrNaN(d: Double): Double = if d.isFinite then d else Double.NaN

/** The compilation table: `leaves` says how each variable is read, `env` supplies the rest. */
private def table(e: _Expression, leaves: Leaves, env: Environment): Option[Kernel] = e match
  case _Number(d)    => Some(ConstK(d))
  case c: _Constant  => Some(ConstK(c.kind.value))   // F_0289: a closure is a Double reading
  case _: _Complex   => None    // a complex value has no Double closure
  case _: _ExactComplex => None   // nor an exact one (F_0502)
  case _Variable(n)  => leaves.get(n).orElse(env.get(n).collect { case _Number(d) => ConstK(d) })
  case Sum(a, b)     => arith(a, b, leaves, env)(_ + _)
  // `eval` answers 0 for a zero factor whatever the other is, undefined included
  case Product(a, b) if leaves.strict =>
    arith(a, b, leaves, env)((p, q) => if p == 0.0 || q == 0.0 then 0.0 else p * q)
  case Product(a, b) => arith(a, b, leaves, env)(_ * _)
  case Ratio(a, b) if leaves.strict => arith(a, b, leaves, env)((p, q) => finiteOrNaN(p / q))
  case Ratio(a, b)   => arith(a, b, leaves, env)(_ / _)
  // `pow(NaN, 0)` is 1, the one operation that forgets a NaN
  case Power(a, b) if leaves.strict =>
    arith(a, b, leaves, env)((p, q) => if p.isNaN then Double.NaN else finiteOrNaN(pow(p, q)))
  case Power(a, b)   => arith(a, b, leaves, env)(pow)
  case Exp(a)        => unary(a, leaves, env)(exp)
  case Ln(a)         => unary(a, leaves, env)(log)
  case LogBase(a, b) => binary(a, b, leaves, env)((p, q) => log(p) / log(q))
  case Abs(a)        => unary(a, leaves, env)(math.abs)
  // F_0399: the unit step, as its eval reads it (1 at and above 0); a NaN argument stays NaN.
  case _Heaviside(a) => unary(a, leaves, env)(x => if x >= 0 then 1.0 else if x < 0 then 0.0 else Double.NaN)
  // F_0324: the integer parts; a point the remainder is undefined at is NaN, as for Ln.
  case Floor(a)      => unary(a, leaves, env)(Rounding.floorD)
  case Ceil(a)       => unary(a, leaves, env)(Rounding.ceilD)
  case Round(a)      => unary(a, leaves, env)(Rounding.roundD)
  // F_0448: the modes, and the decimals (a number of decimals that is not whole is NaN, as eval declines it)
  case RoundBy(a, m) => unary(a, leaves, env)(Rounding.roundD(_, m))
  case RoundTo(a, d, m) =>
    binary(a, d, leaves, env)((x, n) => if Whole.isWhole(n) then Rounding.roundToD(x, n, m).getOrElse(Double.NaN) else Double.NaN)
  case Mod(a, b)     => binary(a, b, leaves, env)((p, q) => Rounding.modD(p, q).getOrElse(Double.NaN))
  // F_0056: the scalar order functions; NaN stands for "undefined here", as for Ln.
  case _Join(k, args) =>
    val ks = args.map(kernel(_, leaves, env))
    Option.when(ks.forall(_.isDefined)) {
      val gs = ks.flatten
      val op: (Double, Double) => Double = if k == Extreme.Max then math.max else math.min
      (x, xs) => gs.tail.foldLeft(gs.head.at(x, xs))((acc, g) => op(acc, g.at(x, xs)))
    }
  case _Clamp(a, lo, hi) =>
    ternary(a, lo, hi, leaves, env)((p, l, h) => if l > h then Double.NaN else math.min(math.max(p, l), h))
  case _Softplus(a, k) =>
    binary(a, k, leaves, env)((p, kk) => if kk > 0 then softplusOf(p, kk) else Double.NaN)
  case Sin(a)        => unary(a, leaves, env)(sin)
  case Cos(a)        => unary(a, leaves, env)(cos)
  case Tg(a)         => unary(a, leaves, env)(tan)
  case Asin(a)       => unary(a, leaves, env)(asin)
  case Acos(a)       => unary(a, leaves, env)(acos)
  case Atan(a)       => unary(a, leaves, env)(atan)
  // F_0400: the hyperbolics the SOPDT fit is written in.
  case Sinh(a)       => unary(a, leaves, env)(math.sinh)
  case Cosh(a)       => unary(a, leaves, env)(math.cosh)
  case Tanh(a)       => unary(a, leaves, env)(math.tanh)
  // Special functions: an undefined point yields NaN, which `sample` and Simpson
  // already drop -- the same contract `Ln` has for a negative argument.
  case Factorial(a) => unary(a, leaves, env)(factorialOf(_).getOrElse(Double.NaN))
  case Gamma(a)     => unary(a, leaves, env)(gammaOf(_).getOrElse(Double.NaN))
  case LogGamma(a)  => unary(a, leaves, env)(lgammaOf(_).getOrElse(Double.NaN))
  case MultiFactorial(a, b) => binary(a, b, leaves, env)(multiFactorialOf(_, _).getOrElse(Double.NaN))
  case Beta(a, b)   => binary(a, b, leaves, env)(betaOf(_, _).getOrElse(Double.NaN))
  // The analytic special functions: same shape, so sample and Simpson get them on the fast path too.
  case Erf(a)       => unary(a, leaves, env)(erfOf(_).getOrElse(Double.NaN))
  case Erfc(a)      => unary(a, leaves, env)(erfcOf(_).getOrElse(Double.NaN))
  case Digamma(a)   => unary(a, leaves, env)(digammaOf(_).getOrElse(Double.NaN))
  case GammaP(a, b) => binary(a, b, leaves, env)(lowerGammaP(_, _).getOrElse(Double.NaN))
  case GammaQ(a, b) => binary(a, b, leaves, env)(upperGammaQ(_, _).getOrElse(Double.NaN))
  case BetaI(a, b, c) => ternary(a, b, c, leaves, env)(incompleteBetaOf(_, _, _).getOrElse(Double.NaN))
  case _             => None  // _Derivative, _Integral, _DefIntegral, unresolvable
