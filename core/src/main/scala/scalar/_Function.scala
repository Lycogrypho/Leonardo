package it.grypho.scala.leonardo
package scalar

import core.*
import spire.math.Real
import spire.algebra.Trig
import scala.math.{exp, log, log10, sin, cos, tan, asin, acos, atan, abs, hypot}


/** Base class for unary elementary functions (`exp`, `ln`, `sin`, `cos`, etc.).
 *
 *  Concrete subclasses share two helpers for distributing the function over a
 *  matrix argument without importing the `matrix` package: `_MatrixValue` is a
 *  `core` type, so these helpers stay within the `core -> scalar` layering.
 */
/** A function node of another package whose value may be a number whatever its operands are, so that its derivative is
 *  `0` in a variable it does not hold (F_0563).  The functions of this package need no mark: [[derive]] knows them. */
private[leonardo] trait NumberValued extends _Expression:
  /** Whether this call answers a number, rather than a matrix or a truth value. */
  private[leonardo] def isNumberValued: Boolean

/** The token a function node prints and parses as, plus the one rendering built from it.
 *
 *  **A separate trait rather than members on [[_Function]], and the reason is binary
 *  compatibility** (issue F_0016 step 0).  Putting an abstract `name` on the published
 *  `_Function` would oblige every *external* subclass to supply it, which MiMa correctly
 *  reports as a break — an abstract `val` is no better, since a Scala `val` compiles to an
 *  accessor method and the JVM has no abstract fields.  A **new trait** is additive, and
 *  mixing it into an existing class adds an interface rather than an obligation on anyone
 *  else's code, so nothing outside the library can be broken by it.
 *
 *  Mix it into a node whose printed form is exactly `name(child, child, …)`.
 */
trait NamedFunction extends _Expression:

  /** The token this function prints and parses as — `"exp"`, `"tan"`, `"Gamma"`.
   *
   *  **Stated per node rather than derived, and that is deliberate.**  A case class knows its
   *  own name through `productPrefix`, so this could have defaulted to it — but `Exp` prints
   *  `exp` while `Gamma` prints `Gamma` (capitalised by 4.K so the lower-case name stays free
   *  as a variable), and `Tg` prints `tan`.  Neither `productPrefix` nor its lower-cased form
   *  is right for all three, and a default that is right for most nodes and silently wrong for
   *  a few is the confidently-wrong failure this codebase declines everywhere — here it would
   *  mean a session saving under one spelling and reloading under another.
   */
  def name: String

  /** Renders as `name(arg, arg, …)` — the grammar's own call syntax, so it re-parses.
   *
   *  One definition replacing 41 identical hand-written overrides.
   *
   *  **`_Functional` is a separate hierarchy and deliberately does not mix this in.**  Its
   *  nine nodes — `_Derivative`, the integrals, `_Limit` and the transforms — print a *binder*
   *  that `children` excludes on purpose, so rendering from `children` alone would emit
   *  `derive(e)` for what is `derive(e, v)` and silently lose the variable.  They keep their
   *  own `toString`, and would gain nothing from a `name` either: their LaTeX is `\int`,
   *  `\frac{d}{dx}` and `\lim`, bespoke however the token is spelled.
   */
  override def toString: String = s"$name(${children.mkString(", ")})"


abstract class _Function extends _Expression:

  /** Applies a real scalar function element-wise over a dense matrix argument.
   *
   *  An out-of-domain element (e.g. `ln` of a negative entry yields NaN) leaves the
   *  whole node symbolic: the dense `_MatrixValue` carrier cannot hold the complex
   *  fallback value that a per-element scalar result would produce.
   *
   *  @param mv the dense matrix to map over
   *  @param f  the scalar function to apply to each element
   *  @return `Right(_MatrixValue)` when all elements are finite, `Left(this)` otherwise
   */
  protected def mapMatrix(mv: _MatrixValue, f: Double => Double): Either[_Expression, _Value] =
    _MatrixValue(mv.rows, mv.cols, mv.toVector.map(f).toArray).guarded(this)

  /** The exact non-negative integer an argument denotes, if it denotes one.
   *
   *  The gate on every exact path in the factorial family: those functions are only closed
   *  over the rationals at non-negative integers, and everywhere else (`Gamma(0.5)`,
   *  `fact(-1)`) the analytic kernels remain the right answer.
   *
   *  @param r the exact argument
   *  @return `Some(n)` when `r` is a non-negative integer, `None` otherwise
   */
  protected def exactIntArg(r: _Rational): Option[BigInt] =
    r.toBigIntExact.filter(_.signum >= 0)

  /** This function as an arbitrary-precision kernel, when it has one.
   *
   *  Returning `None` means "not defined here", and covers both cases: a function with no
   *  `Real` counterpart at all, and an argument outside the real domain — `ln` of a negative,
   *  `asin` beyond `±1`.  The domain is checked **explicitly** per function rather than by
   *  computing in `Double` first and seeing whether it came back finite, because that oracle
   *  gets `exp(1000)` exactly wrong: `Double` overflows to an infinity there while the true
   *  value is a perfectly finite 435-digit number, which is the acceptance case.
   *
   *  Out-of-domain arguments fall through to [[viaDouble]], which owns the complex fallback.
   */
  protected def exactKernel: Option[_Rational => Option[Real]] = None

  /** Evaluates this function on an exact argument, at the working precision.
   *
   *  Uses the `Double` kernel when the working precision is inside `Double`'s reliable range:
   *  there is nothing to gain there and roughly 110× to lose, since a `Real` transcendental
   *  costs about 0.6 ms against 0.006 ms.  The two agree to within the precision either
   *  claims, so which one ran is not observable — only how long it took.
   *
   *  @param r   the exact argument
   *  @param env supplies the working precision
   *  @return the result at the working precision, or the `Double` path's answer
   */
  protected def viaExact(r: _Rational, env: Environment): Either[_Expression, _Value] =
    def fallback = viaDouble(List(_Number(r.toDouble)), env)
    if env.workingPrecision <= _Rational.DoubleReliableDigits || exactBits(r) > env.limits(Limit.MaxExactExpBits) then
      fallback
    else
      exactKernel.flatMap(_(r)).flatMap(fromReal(_, env.workingPrecision)) match
        case Some(v) => Right(v)
        case None    => fallback

  /** The integer bits this function's exact value has at `r`, when they grow with the argument: `exp`, `sinh` and
   *  `cosh` are held to [[core.Limit.MaxExactExpBits]] (F_0551).  `0` by default, for a function whose value does not.
   *  @param r the exact argument
   *  @return about `log2 |f(r)|`, or `0` */
  protected def exactBits(r: _Rational): Double = 0.0

  /** Evaluates this function on exact arguments by way of the `Double` kernel, lifting the
   *  result back into the exact tier.
   *
   *  No transcendental function is closed over the rationals — `exp(1)` and `sin(1/3)` are
   *  irrational — so the exact tier's contract for them is "compute, then re-approximate to
   *  the working precision", and this is that step.
   *
   *  Implemented by rebuilding the node with `_Number` arguments and re-evaluating, rather
   *  than by taking a `Double => Double` kernel: that reuses each node's *own* logic,
   *  including its domain handling and its complex fallback, instead of duplicating a
   *  function reference at fourteen call sites and getting one of them wrong.  The
   *  rebuilt node hits its `_Number` case, so there is no recursion.
   *
   *  A complex or symbolic result passes through untouched — a complex value is inexact, so
   *  float contagion is already the right answer for it.
   *
   *  This is now the *fallback*: [[viaExact]] is what the transcendentals reach
   *  first, and it comes back here for an out-of-domain argument or a low working precision.
   *
   *  @param args the same children, with every exact argument replaced by its `Double`
   *  @param env  supplies the working precision
   *  @return the result lifted back to a `_Rational`, or whatever non-real result came out
   */
  protected def viaDouble(args: List[_Expression], env: Environment): Either[_Expression, _Value] =
    rebuild(args).eval(env) match
      case Right(_Number(d)) =>
        _Rational.fromApproximation(d, env.workingPrecision).toRight(this)
      case other => other

  /** The image of an interval argument (F_0008), for the functions [[core._Interval.function]]
   *  has a rule for; any other function, or an interval outside the domain, stays as written.
   *
   *  @param i   the interval argument
   *  @param env supplies the working precision for an exact interval
   *  @return the image interval, or `Left` of this node over `i`
   */
  protected def intervalImage(i: _Interval, env: Environment): Either[_Expression, _Value] =
    val image = this match
      case n: NamedFunction => _Interval.function(n.name, i, env)
      case _                => None
    image.toRight(rebuild(List(i)))

  /** Applies this single-argument function element-wise over a symbolic matrix argument.
   *
   *  Rebuilds the matrix with this function wrapped around each cell and re-evaluates.
   *  Unlike [[mapMatrix]], each cell degrades independently -- an out-of-domain cell
   *  becomes its own complex or symbolic result rather than dropping the whole matrix.
   *
   *  @param m   the symbolic matrix (`_MatrixShaped`) whose cells are not yet concrete
   *  @param env the evaluation environment
   *  @return the element-wise result, with numeric cells folded and symbolic cells kept
   */
  protected def mapMatrixExpr(m: _MatrixShaped, env: Environment): Either[_Expression, _Value] =
    m.rebuild(m.children.map(el => rebuild(List(el)))).eval(env)

  /** The one evaluation of a single-argument function (F_0149): every one-argument node is this
   *  call with its kernels.
   *
   *  **The arm order is the substance, and why it lives here rather than in 35 copies**: an
   *  exact argument first (the node's own `exact` arm, else [[viaExact]]) — before the real arm,
   *  because `_Number` is a widening extractor and would read a `_Rational` as a `Double` (the
   *  ordering trap `CLAUDE.md` names); then a real, a dense matrix element-wise through the same
   *  real kernel, a complex argument, a symbolic matrix cell by cell, an interval through
   *  [[intervalImage]]; anything else stays as written.  A node without a complex extension
   *  leaves `complex` at its default and stays unevaluated on one, the `Asin` convention.
   *
   *  @param arg     the argument
   *  @param env     the evaluation environment
   *  @param real    the value at a real point, `None` where it is undefined there
   *  @param complex the value at a complex point, `None` where it is not computed
   *  @param exact   the node's own exact arm, consulted before [[viaExact]]
   *  @return the value, or the node unevaluated
   */
  protected final def evalUnary(arg: _Expression, env: Environment)(
      real: Double => Option[_Value],
      complex: _Complex => Option[_Value] = _ => None,
      exact: PartialFunction[_Rational, Either[_Expression, _Value]] = PartialFunction.empty): Either[_Expression, _Value] =
    arg.eval(env).map(_Based.unwrapExact) match   // F_0323: an exact based literal takes the exact arm
      case Right(r: _Rational)     => exact.applyOrElse(r, (q: _Rational) => viaExact(q, env))
      // F_0231: a node closed over surds says so through [[surdKernel]]; any other reads the surd
      // as its working-precision rational, the value it stood for before -- never as a `Double`.
      case Right(s: _Surd)         =>
        surdKernel.applyOrElse(s, (x: _Surd) => _Surd.exactOf(x, env.workingPrecision)
          .fold(real(x.toDouble).toRight(this))(q => exact.applyOrElse(q, (r: _Rational) => viaExact(r, env))))
      case Right(_Number(x))       => real(x).toRight(this)
      case Right(mv: _MatrixValue) => mapMatrix(mv, d => real(d).collect { case _Number(v) => v }.getOrElse(Double.NaN))
      case Right(c: _Complex)      => complex(c).toRight(rebuild(List(c)))
      // F_0502: an exact complex takes the node's exact kernel, else its `Double` reading.
      case Right(c: _ExactComplex) =>
        exactComplexKernel.applyOrElse(c, (z: _ExactComplex) => _Complex.of(z.re.toDouble, z.im.toDouble) match
          case d: _Complex => complex(d).toRight(rebuild(List(z)))
          case other       => _Complex.parts(other).flatMap((x, _) => real(x)).toRight(rebuild(List(z))))
      case Left(m: _MatrixShaped)  => mapMatrixExpr(m, env)
      case Right(i: _Interval)     => intervalImage(i, env)
      // F_0289: a closed expression holding a named constant (`pi/6` in exact mode) -- the node's
      // exact value where it knows one, else the argument read at the working precision.
      case Left(c) if c.freeVars.isEmpty && containsConstant(c) =>
        constantValue(c).getOrElse(rebuild(List(foldConstants(c, env))).eval(env))
      case other                   => Left(rebuild(List(other.toExpression)))

  /** The exact value of this function at a closed expression holding a named constant (F_0289):
   *  `sin(pi/6)` is `1/2`, and `tan(pi/2)` is `Left`, undefined rather than a huge reading.  Empty by
   *  default, so the argument is read at the working precision.  A hook, like [[surdKernel]], so the
   *  published signature of [[evalUnary]] is unchanged.
   *  @param arg the argument, closed and holding a constant
   *  @return the exact answer, or `None` to read the argument at the working precision
   */
  protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] = None

  /** The value of this function at an exact surd, for a node closed over the surds (F_0231):
   *  `abs` is, since a surd's sign is decided exactly.  Empty by default, so every other node reads
   *  the surd as its working-precision rational.  **A hook rather than a parameter of
   *  [[evalUnary]]**: that method is part of a published non-sealed class, and a new parameter
   *  would remove its old signature, a binary break; a new concrete member is additive.
   *  @return the node's surd arm
   */
  protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] = PartialFunction.empty

  /** This function's exact value at an exact complex argument (F_0502), where it has one (`re`, `im`, `conj`,
   *  `abs`).  Empty by default: the argument is then read as a `Double` complex, the value it stood for before.
   *  A hook, like [[surdKernel]], so the published signature of [[evalUnary]] is unchanged. */
  protected def exactComplexKernel: PartialFunction[_ExactComplex, Either[_Expression, _Value]] = PartialFunction.empty

  /** The one evaluation of a two-argument function with a real kernel and no matrix or complex
   *  extension (F_0149): an exact argument goes through [[viaDouble]], two reals through `kernel`.
   *
   *  @param a      the first argument
   *  @param b      the second
   *  @param env    the evaluation environment
   *  @param kernel the value at a real pair, `None` where it is undefined
   *  @return the value, or the node unevaluated
   */
  protected final def evalBinary(a: _Expression, b: _Expression, env: Environment)(
      kernel: (Double, Double) => Option[Double]): Either[_Expression, _Value] =
    (a.eval(env).map(_Based.unwrapExact), b.eval(env).map(_Based.unwrapExact)) match   // F_0336, as evalUnary
      // Exact tier first -- `_Number` widens, so anything below it never sees a `_Rational`. Two
      // cases, not a guard: by the second, the first argument is known inexact.
      case (Right(ra: _Rational), Right(bv: _Value)) => viaDouble(List(_Number(ra.toDouble), bv), env)
      case (Right(av: _Value), Right(rb: _Rational)) => viaDouble(List(av, _Number(rb.toDouble)), env)
      // A surd is exact like a rational, so it takes the same route back into the exact tier.
      case (Right(sa: _Surd), Right(bv: _Value))     => viaDouble(List(_Number(sa.toDouble), bv), env)
      case (Right(av: _Value), Right(sb: _Surd))     => viaDouble(List(av, _Number(sb.toDouble)), env)
      case (Right(_Number(x)), Right(_Number(y)))    => kernel(x, y).map(v => _Number(v)).toRight(this)
      case (ra, rb)                                  => Left(rebuild(List(ra.toExpression, rb.toExpression)))


// The real-arm shapes the nodes share: a kernel defined everywhere it is finite or not, one
// undefined where it is NaN, and one undefined where it is not finite (a pole).
private def realAny(d: Double): Option[_Value]     = Some(_Number(d))
private def realNotNaN(d: Double): Option[_Value]  = Option.when(!d.isNaN)(_Number(d))
private def realFinite(d: Double): Option[_Value]  = Option.when(d.isFinite)(_Number(d))
private def realOf(d: Option[Double]): Option[_Value] = d.map(v => _Number(v))


/** The natural exponential function `exp(e)`.
 *
 *  Accepts `_Number`, `_MatrixValue` (element-wise), and `_Complex` arguments.
 *  Delegates to `_Complex.expc` for complex inputs.
 *
 *  @param e the exponent expression
 */
case class Exp(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "exp"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Exp(c.head)

  /** exp is defined on the whole real line. */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(expReal(toReal(r))))

  override protected def exactBits(r: _Rational): Double = expBits(r)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(exp(x)), _Complex.expc)


/** The natural logarithm `ln(e)`.
 *
 *  For a negative real argument returns the principal complex value `ln|x| + i*pi`
 *  via `_Complex.logc`; `ln(0)` stays symbolic.  Accepts `_MatrixValue` (element-wise)
 *  and `_Complex` arguments.
 *
 *  @param e the argument expression
 */
case class Ln(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "ln"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Ln(c.head)

  /** ln needs a strictly positive argument; a negative one is the complex case, which
   *  `viaDouble` already owns, and ln(0) is undefined either way.
   */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r == _Rational.One then Some(Real.zero) else if r.signum > 0 then Some(Real.log(toReal(r))) else None)

  override def eval(env: Environment): Either[_Expression, _Value] =
    // ln of a negative number is the principal complex value ln|x| + i*pi; ln(0) is undefined
    // (_Complex.logc answers None) and stays symbolic. A matrix entry reads only the real
    // value, so a negative one leaves the dense matrix unevaluated, as before.
    evalUnary(e, env)(x => realFinite(log(x)).orElse(_Complex.logc(_Number(x))), _Complex.logc)

  /** `ln(e) = 1` and `ln(e^q) = q` for a rational `q` (F_0289). */
  override protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] = arg match
    case _Constant(ConstantKind.E, _)                     => Some(Right(_Rational(1)))
    case Power(_Constant(ConstantKind.E, _), q: _Rational) => Some(Right(q))
    case _                                                => None


/** The general-base logarithm `log(e, base)`.
 *
 *  `log(x)` in the grammar is syntactic sugar for `LogBase(x, 10)`; `log(x, b)` for
 *  `LogBase(x, b)`.  Evaluated via the change-of-base formula `ln(x) / ln(base)`.
 *  Complex closure: `log(-1, 10) = i*pi / ln(10)` and similar are computed correctly.
 *  Undefined forms (`log(0, b)`, `log(x, 1)`, `log(x, 0)`) stay symbolic.
 *
 *  @param e    the argument expression
 *  @param base the logarithm base
 */
case class LogBase(e: _Expression, base: _Expression) extends _Function with NamedFunction:
  override def name: String = "log"
  override def children: List[_Expression] = List(e, base)
  override def rebuild(c: List[_Expression]): _Expression = LogBase(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (e.eval(env), base.eval(env)) match
      // Matrix argument with a real base: distribute log_b element-wise.
      case (Right(mv: _MatrixValue), Right(_Number(b))) =>
        val lb = log(b)
        if !lb.isFinite then Left(this) else mapMatrix(mv, x => LogBase.snapped(log(x) / lb, x, b))
      // Symbolic matrix argument (any base): distribute log_base element-wise.
      case (Left(m: _MatrixShaped), rb) =>
        m.rebuild(m.children.map(el => LogBase(el, rb.toExpression))).eval(env)
      // F_0008: an interval argument (or base), as ln(x) / ln(b) over rigorous bounds.
      case (Right(ev: _Value), Right(bv: _Value)) if ev.isInstanceOf[_Interval] || bv.isInstanceOf[_Interval] =>
        _Interval.logBase(ev, bv, env).toRight(LogBase(ev, bv))
      // F_0384: an exact argument under an exact base is read at the working precision.
      case (Right(xv: _Value), Right(bv: _Value)) if _Surd.isExact(xv) && _Surd.isExact(bv) =>
        LogBase.exactLog(xv, bv, env) match
          case Some(r) => Right(r)
          case None    => viaDouble(List(xv, bv).map { case _Number(d) => _Number(d); case v => v }, env)
      // Exact tier, one side inexact: two cases, not a guard -- the first catches an exact argument
      // under any base, so by the second the argument is known inexact and only the base is exact.
      case (Right(re: _Rational), Right(bv: _Value)) => viaDouble(List(_Number(re.toDouble), bv), env)
      case (Right(ev: _Value), Right(rb: _Rational)) => viaDouble(List(ev, _Number(rb.toDouble)), env)
      case (Right(se: _Surd), Right(bv: _Value))     => viaDouble(List(_Number(se.toDouble), bv), env)
      case (Right(ev: _Value), Right(sb: _Surd))     => viaDouble(List(ev, _Number(sb.toDouble)), env)
      case (Right(ev: _Value), Right(bv: _Value)) =>
        (_Complex.logc(ev), _Complex.logc(bv)) match
          case (Some(le), Some(lb)) =>
            _Complex.div(le, lb).toRight(this).map { q =>
              (q, ev, bv) match
                case (n: _Number, x: _Number, b: _Number) => _Number(LogBase.snapped(n.d, x.d, b.d))
                case _                                    => q
            }
          case _ => Left(this)
      case (re, rb) => Left(LogBase(re.toExpression, rb.toExpression))

/** The exact tier of [[LogBase]] (F_0384). */
object LogBase:
  /** The largest power, in bits, the rational-logarithm check forms: a cost bound on a check, not a
   *  budget on an answer -- past it the working-precision reading answers, still correct to it. */
  private val MaxLogCheckBits: Long = 1L << 14

  /** The largest denominator a rational logarithm is looked for with. */
  private val MaxLogDenominator: Int = 64

  /** How many ulps of an integer `k` a `Double` quotient `ln(x)/ln(b)` may lie from it and still be checked as the
   *  exponent of an exact power (F_0387): one division and two logarithms, each correctly rounded or nearly. */
  private val PowerUlps: Double = 4.0

  /** `ln(x)/ln(b)` read as the integer `k` it lies within [[PowerUlps]] of, when `b^k == x` **exactly** (F_0387):
   *  `log(1000)` was `2.9999999999999996`, so `floor(log(1000))` was `2.0` and a digit count one short.  The power is
   *  formed over the rationals from the two `Double`s' own bits, so the check is the same on both platforms and never
   *  asks `Math.log10` or `Math.pow`, whose accuracy JavaScript does not specify; a quotient that is not near an
   *  integer, or whose power is not exact (`0.001` is not `10⁻³` in binary), is returned as it is.
   *
   *  @param q the quotient as computed
   *  @param x the argument
   *  @param b the base
   *  @return `k`, or `q` */
  private[scalar] def snapped(q: Double, x: Double, b: Double): Double =
    val k = math.rint(q)
    if k == q || !(math.abs(q - k) <= PowerUlps * math.ulp(math.max(math.abs(k), 1.0))) || math.abs(k) > 2000.0 then q
    else
      val exact = for
        xr <- _Rational.fromDouble(x)
        br <- _Rational.fromDouble(b)
        p  <- br.pow(k.toInt, _Rational.DefaultPolicy, MaxLogCheckBits)
      yield p == xr
      if exact.contains(true) then k else q

  /** `log_b(x)` for an exact positive `x` and an exact positive base other than one, at the working
   *  precision: `ln(x)/ln(b)` in spire's `Real`.  It was read through `Double` until F_0384, so in
   *  exact mode `log(x)` kept 15 digits where `ln(x)/ln(10)` kept the working precision, and a
   *  reading such as `log(10^15)` could not be refined.  A **rational** logarithm -- `x^q = b^p` --
   *  is answered exactly, verified by forming both powers, so `log(100)` is `2` and `log(8, 4)` is
   *  `3/2`.  A surd is read at the working precision first.
   *
   *  @param x   the exact argument
   *  @param b   the exact base
   *  @param env supplies the working precision
   *  @return the logarithm, or `None` outside the real domain or at a working precision within
   *          `Double`'s reach (where the `Double` kernel answers, the `viaExact` rule)
   */
  private[scalar] def exactLog(x: _Value, b: _Value, env: Environment): Option[_Rational] =
    val wp = env.workingPrecision
    if wp <= _Rational.DoubleReliableDigits then None
    else
      for
        xr <- _Surd.exactOf(x, wp + GuardDigits)
        br <- _Surd.exactOf(b, wp + GuardDigits)
        if xr.signum > 0 && br.signum > 0 && br != _Rational.One
        reading <- if xr == _Rational.One then Some(_Rational.Zero)
                   else fromReal(Real.log(toReal(xr)) / Real.log(toReal(br)), wp)
      yield (x, b) match
        case (xq: _Rational, bq: _Rational) => rationalLog(xq, bq, reading).getOrElse(reading)
        case _                              => reading

  /** `p/q` when `x^q = b^p` exactly, for the fraction nearest `reading` with `q` at most 64. */
  private def rationalLog(x: _Rational, b: _Rational, reading: _Rational): Option[_Rational] =
    val c = reading.approximate(BigInt(MaxLogDenominator))
    for
      p  <- Option.when(c.num.isValidInt)(c.num.toInt)
      q  <- Option.when(c.den.isValidInt)(c.den.toInt)
      xq <- x.pow(q, _Rational.DefaultPolicy, MaxLogCheckBits)
      bp <- b.pow(p, _Rational.DefaultPolicy, MaxLogCheckBits)
      if xq == bp
    yield c


/** The absolute value `abs(e)` — on a complex argument, the modulus (issue F_0036).
 *
 *  On the `Sin` template with one distinction: **`abs` is closed over the rationals**, so the
 *  exact arm answers `r.abs` directly — negating a numerator loses nothing — rather than
 *  taking `viaExact`'s approximate-at-working-precision route, which exists for the
 *  transcendentals because *they* are not closed.  The complex case reduces to the real
 *  magnitude through `math.hypot`, which does not overflow where `re² + im²` would.
 *
 *  @param e the argument expression
 */
case class Abs(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "abs"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Abs(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    // The exact arm answers r.abs itself: abs is closed over the rationals, and over the surds
    // too (F_0231), whose sign is decided exactly.
    evalUnary(e, env)(x => realAny(abs(x)), c => realAny(hypot(c.re, c.im)), { case r => Right(r.abs) })

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s if _Surd.signum(s).exists(_ < 0) => _Surd.negate(s).toRight(this)
    case s                                  => Right(s)

  /** F_0502: the modulus `√(re² + im²)`, a rational or a surd. */
  override protected def exactComplexKernel: PartialFunction[_ExactComplex, Either[_Expression, _Value]] =
    case c => _Surd.sqrtOf(c.re.multiply(c.re).add(c.im.multiply(c.im))).toRight(this)


/** The real part `re(e)` (F_0501).
 *
 *  On a real argument it is the argument itself, **in its tier**: an exact rational or surd comes
 *  back exact, as `abs` does, since taking the real part of a real loses nothing.  On a complex one
 *  it is the real component.  A dense matrix maps through the real arm, a symbolic matrix (a row of
 *  poles) cell by cell.
 *
 *  @param e the argument expression
 */
case class Re(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "re"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Re(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(realAny, c => realAny(c.re), { case r => Right(r) })

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s => Right(s)

  override protected def exactComplexKernel: PartialFunction[_ExactComplex, Either[_Expression, _Value]] =
    case c => Right(c.re)   // F_0502


/** The imaginary part `im(e)` (F_0501): `0` on a real argument, in its tier (an exact `0` for an
 *  exact rational or surd), and the imaginary component of a complex one.
 *
 *  @param e the argument expression
 */
case class Im(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "im"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Im(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => Option.when(!x.isNaN)(_Number(0.0)), c => realAny(c.im), { case _ => Right(_Rational.Zero) })

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case _ => Right(_Rational.Zero)

  override protected def exactComplexKernel: PartialFunction[_ExactComplex, Either[_Expression, _Value]] =
    case c => Right(c.im)   // F_0502


/** The complex conjugate `conj(e)` (F_0501): a real argument is itself, in its tier, and a complex
 *  one has its imaginary part negated.
 *
 *  @param e the argument expression
 */
case class Conj(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "conj"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Conj(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(realAny, c => Some(_Complex.of(c.re, -c.im)), { case r => Right(r) })

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s => Right(s)

  override protected def exactComplexKernel: PartialFunction[_ExactComplex, Either[_Expression, _Value]] =
    case c => Right(_ExactComplex.of(c.re, c.im.negate))   // F_0502


/** The argument `arg(e)`, the principal angle in `(-π, π]` (F_0501).
 *
 *  A complex value gives `atan2(im, re)`.  A positive real gives `0` and a negative one `π`, both in
 *  the argument's tier: an exact `0`, and for an exact negative the named constant `pi` rather than
 *  its reading, as `pi` itself evaluates in exact mode.
 *
 *  **`arg(0)` stays unevaluated**: the angle of zero is undefined, and MATLAB's `angle(0) = 0` is
 *  a convention of `atan2`, not a value.  [[declined]] says so.
 *
 *  @param e the argument expression
 */
case class Arg(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "arg"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Arg(c.head)

  /** The exact argument of a real whose sign is `sign`: `0`, the named `pi`, or undefined at `0`. */
  private def ofSign(sign: Int): Either[_Expression, _Value] =
    if sign > 0 then Right(_Rational.Zero)
    else if sign < 0 then Left(_Constant(ConstantKind.Pi, exact = true))
    else Left(this)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(
      x => if x > 0 then Some(_Number(0.0)) else if x < 0 then Some(_Number(math.Pi)) else None,
      c => realAny(math.atan2(c.im, c.re)),
      { case r => ofSign(r.signum) })

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s if _Surd.signum(s).isDefined => ofSign(_Surd.signum(s).getOrElse(0))

  /** F_0502: on an axis or a diagonal the angle is a whole number of twelfths of `pi`, so it is exact
   *  (`arg(-1 + i)` is `3*pi/4`); elsewhere `atan(im/re)` is no such multiple, and the `Double` reading answers. */
  override protected def exactComplexKernel: PartialFunction[_ExactComplex, Either[_Expression, _Value]] =
    case c if axisTwelfths(c).isDefined => Left(piTimesTwelfths(axisTwelfths(c).getOrElse(0)))

  /** The angle of `c` in twelfths of `pi` on an axis or a diagonal, else `None`. */
  private def axisTwelfths(c: _ExactComplex): Option[Int] =
    val up = c.im.signum > 0
    if c.re.isZero then Some(if up then 6 else -6)
    else if c.re.abs == c.im.abs then Some((c.re.signum > 0, up) match
      case (true, true)   => 3
      case (true, false)  => -3
      case (false, true)  => 9
      case (false, false) => -9)
    else None

  /** Why this call stays unevaluated at a zero argument, or `None` otherwise.
   *  @param env the evaluation environment
   *  @return the reason */
  def declined(env: Environment): Option[String] =
    e.eval(env) match
      case Right(v) if _Complex.parts(v).contains((0.0, 0.0)) => Some("the argument of 0 is undefined")
      case _                                                    => None


/** The sine function `sin(e)`.
 *
 *  Accepts `_Number`, `_MatrixValue` (element-wise), and `_Complex` arguments.
 *
 *  @param e the argument expression
 */
case class Sin(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "sin"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Sin(c.head)

  /** sin is defined on the whole real line; its one rational zero is built exact (F_0271). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.zero else Real.sin(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(sin(x)), _Complex.sinc)

  override protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] =
    piTwelfths(arg).flatMap(sinAtTwelfths).map(Right(_))


/** The cosine function `cos(e)`.
 *
 *  Accepts `_Number`, `_MatrixValue` (element-wise), and `_Complex` arguments.
 *
 *  @param e the argument expression
 */
case class Cos(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "cos"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Cos(c.head)

  /** cos is defined on the whole real line. */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(Real.cos(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(cos(x)), _Complex.cosc)

  override protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] =
    piTwelfths(arg).flatMap(t => sinAtTwelfths(t + 6)).map(Right(_))


/** The tangent function `tan(e)` (also parsed as `tg(e)`).
 *
 *  A real result that is NaN or infinite (at multiples of `pi/2`) stays symbolic.
 *  Accepts `_MatrixValue` (element-wise) and `_Complex` arguments.
 *
 *  @param e the argument expression
 */
case class Tg(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "tan"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Tg(c.head)

  /** 	an has poles at odd multiples of pi/2, but those are irrational and the argument
   *  here is exactly rational, so it can never land on one.
   */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.zero else Real.tan(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realFinite(tan(x)), _Complex.tanc)

  /** At an odd multiple of `pi/2` tan is undefined, and stays so rather than reading a huge value. */
  override protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] =
    piTwelfths(arg).flatMap(t => if Math.floorMod(t, 12) == 6 then Some(Left(this)) else tanAtTwelfths(t).map(Right(_)))


/** The arcsine function `asin(e)`.
 *
 *  Out-of-domain real arguments (`|x| > 1`) stay symbolic.  Complex inputs stay symbolic
 *  (the "Asin convention" -- no complex extension is applied).
 *  Accepts `_MatrixValue` (element-wise).
 *
 *  @param e the argument expression
 */
case class Asin(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "asin"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Asin(c.head)

  /** `asin` is real only on `[-1, 1]`. */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r.isZero then Some(Real.zero) else if r.abs <= _Rational.One then Some(Real.asin(toReal(r))) else None)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realNotNaN(asin(x)), exact = Function.unlift((r: _Rational) => standardAngle(r)))

  /** `asin` at the standard values, exact (F_0425): the twelfths `-6 .. 6`, the principal branch. */
  private def standardAngle(x: _Value): Option[Either[_Expression, _Value]] =
    inverseAtTwelfths(x, -6 to 6, sinAtTwelfths)

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    Function.unlift((s: _Surd) => standardAngle(s))


/** The arccosine function `acos(e)`.
 *
 *  Out-of-domain real arguments (`|x| > 1`) stay symbolic.  Complex inputs stay symbolic.
 *  Accepts `_MatrixValue` (element-wise).
 *
 *  @param e the argument expression
 */
case class Acos(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "acos"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Acos(c.head)

  /** `acos` is real only on `[-1, 1]`. */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r == _Rational.One then Some(Real.zero) else if r.abs <= _Rational.One then Some(Real.acos(toReal(r))) else None)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realNotNaN(acos(x)), exact = Function.unlift((r: _Rational) => standardAngle(r)))

  /** `acos` at the standard values, exact (F_0425): the twelfths `0 .. 12`, the principal branch. */
  private def standardAngle(x: _Value): Option[Either[_Expression, _Value]] =
    inverseAtTwelfths(x, 0 to 12, t => sinAtTwelfths(t + 6))

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    Function.unlift((s: _Surd) => standardAngle(s))


/** The arctangent function `atan(e)`.
 *
 *  Defined on all real inputs; accepts `_MatrixValue` (element-wise).
 *  Complex inputs stay symbolic.
 *
 *  @param e the argument expression
 */
case class Atan(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "atan"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Atan(c.head)

  /** `atan` is defined on the whole real line. */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.zero else Real.atan(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(atan(x)), exact = Function.unlift((r: _Rational) => standardAngle(r)))

  /** `atan` at the standard values, exact (F_0425): the twelfths `-5 .. 5`, the open principal branch. */
  private def standardAngle(x: _Value): Option[Either[_Expression, _Value]] =
    inverseAtTwelfths(x, -5 to 5, tanAtTwelfths)

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    Function.unlift((s: _Surd) => standardAngle(s))


// ── hyperbolic and reciprocal-trigonometric functions ────────────
// The `Double` inverse-hyperbolic kernels, which `scala.math` does not provide, written
// through their logarithmic closed forms.  Each is real only on its own domain, so an
// out-of-domain argument returns NaN and the node stays symbolic.

/** `asinh(x) = ln(x + sqrt(x² + 1))`, defined on the whole real line. */
private def asinhD(x: Double): Double = math.log(x + math.sqrt(x * x + 1.0))

/** `acosh(x) = ln(x + sqrt(x² − 1))`, real only for `x ≥ 1` (NaN below). */
private def acoshD(x: Double): Double = math.log(x + math.sqrt(x * x - 1.0))

/** `atanh(x) = ½·ln((1 + x)/(1 − x))`, real only for `|x| < 1`. */
private def atanhD(x: Double): Double = 0.5 * math.log((1.0 + x) / (1.0 - x))

// The exact kernels of the twelve (F_0279): written from spire's `exp`, `log`, `sin`, `cos` and
// `sqrt`, so in exact mode they carry the working precision like `cos` and `ln` do.  Without them
// they fell back to the 15-digit `Double` path, and `sec(1)^2 == 1/cos(1)^2` compared a 15-digit
// reading with a 30-digit one and answered `false`.  A pole or an out-of-domain argument is `None`,
// which falls through to the `Double` path and its refusal; a rational zero is built exact.

/** `ln(x + √(x² + s))`, the logarithmic form of `asinh` (`s = 1`) and `acosh` (`s = −1`). */
private def logRootR(r: _Rational, s: Int): Real =
  val x = toReal(r)
  Real.log(x + (x * x + Real(s)).sqrt)


/** The hyperbolic sine `sinh(e)`.  Entire; accepts `_MatrixValue` and `_Complex` arguments. */
case class Sinh(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "sinh"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Sinh(c.head)

  /** Entire; its rational zero is built exact (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.zero else sinhReal(toReal(r))))

  override protected def exactBits(r: _Rational): Double = expBits(r.abs)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(math.sinh(x)), _Complex.sinhc)


/** The hyperbolic cosine `cosh(e)`.  Entire; accepts `_MatrixValue` and `_Complex` arguments. */
case class Cosh(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "cosh"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Cosh(c.head)

  /** Entire (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.one else coshReal(toReal(r))))

  override protected def exactBits(r: _Rational): Double = expBits(r.abs)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(math.cosh(x)), _Complex.coshc)


/** The hyperbolic tangent `tanh(e)`.  Entire; accepts `_MatrixValue` and `_Complex` arguments. */
case class Tanh(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "tanh"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Tanh(c.head)

  /** Entire (F_0279); from `e^(−2|x|)`, so a large argument costs nothing (F_0551). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.zero else tanhReal(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(math.tanh(x)), _Complex.tanhc)


/** The inverse hyperbolic sine `asinh(e)`.  Defined on all reals; complex inputs stay symbolic
 *  (the `Asin` convention).  Accepts `_MatrixValue` (element-wise). */
case class Asinh(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "asinh"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Asinh(c.head)

  /** Defined on the whole line (F_0279); for a negative argument as `−asinh(−x)`, which avoids
   *  the cancellation in `x + √(x² + 1)`. */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.zero
                   else if r.signum < 0 then -logRootR(r.negate, 1) else logRootR(r, 1)))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(asinhD(x)))


/** The inverse hyperbolic cosine `acosh(e)`.  Real only for `e ≥ 1`; out-of-domain and complex
 *  inputs stay symbolic.  Accepts `_MatrixValue` (element-wise). */
case class Acosh(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "acosh"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Acosh(c.head)

  /** Real only for `x ≥ 1` (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r == _Rational.One then Some(Real.zero) else if r > _Rational.One then Some(logRootR(r, -1)) else None)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realNotNaN(acoshD(x)))


/** The inverse hyperbolic tangent `atanh(e)`.  Real only for `|e| < 1`; out-of-domain and
 *  complex inputs stay symbolic.  Accepts `_MatrixValue` (element-wise). */
case class Atanh(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "atanh"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Atanh(c.head)

  /** Real only for `|x| < 1` (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r.isZero then Some(Real.zero)
              else if r.abs < _Rational.One then
                val x = toReal(r)
                Some(Real.log((Real.one + x) / (Real.one - x)) / Real(2))
              else None)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realFinite(atanhD(x)))


/** The secant `sec(e) = 1/cos(e)`.  Symbolic at the poles (`cos = 0`); accepts `_MatrixValue`
 *  and `_Complex` arguments. */
case class Sec(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "sec"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Sec(c.head)

  /** `1/cos`; a rational argument never lands on a pole (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.one else Real.cos(toReal(r)).reciprocal))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realFinite(1.0 / cos(x)), _Complex.secc)

  /** `1/cos` at a multiple of `pi/12`, exact (F_0433); undefined at an odd multiple of `pi/2`. */
  override protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] =
    piTwelfths(arg).flatMap(t => sinAtTwelfths(t + 6)).map(c => exactQuotient(_Rational.One, c).toRight(this))


/** The cosecant `csc(e) = 1/sin(e)`.  Symbolic at the poles (`sin = 0`); accepts `_MatrixValue`
 *  and `_Complex` arguments. */
case class Csc(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "csc"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Csc(c.head)

  /** `1/sin`; its one rational pole is `0` (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r.isZero then None else Some(Real.sin(toReal(r)).reciprocal))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realFinite(1.0 / sin(x)), _Complex.cscc)

  /** `1/sin` at a multiple of `pi/12`, exact (F_0433); undefined at a multiple of `pi`. */
  override protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] =
    piTwelfths(arg).flatMap(sinAtTwelfths).map(s => exactQuotient(_Rational.One, s).toRight(this))


/** The cotangent `cot(e) = cos(e)/sin(e)`.  Symbolic at the poles (`sin = 0`); accepts
 *  `_MatrixValue` and `_Complex` arguments. */
case class Cot(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "cot"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Cot(c.head)

  /** `cos/sin`; its one rational pole is `0` (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r.isZero then None else { val x = toReal(r); Some(Real.cos(x) / Real.sin(x)) })

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realFinite(cos(x) / sin(x)), _Complex.cotc)

  /** `cos/sin` at a multiple of `pi/12`, exact (F_0433); undefined at a multiple of `pi`. */
  override protected def constantValue(arg: _Expression): Option[Either[_Expression, _Value]] =
    piTwelfths(arg).flatMap(t => for s <- sinAtTwelfths(t); c <- sinAtTwelfths(t + 6) yield exactQuotient(c, s).toRight(this))


/** `n/d` for two exact values (rationals or surds of one radical), or `None` for a zero divisor (F_0433). */
private def exactQuotient(n: _Value, d: _Value): Option[_Value] =
  Ratio(n, d).eval(new Environment()).toOption


/** The hyperbolic secant `sech(e) = 1/cosh(e)`.  Entire (`cosh ≥ 1`); accepts `_MatrixValue`
 *  and `_Complex` arguments. */
case class Sech(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "sech"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Sech(c.head)

  /** `1/cosh`, entire (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.one else sechReal(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(1.0 / math.cosh(x)), _Complex.sechc)


/** The hyperbolic cosecant `csch(e) = 1/sinh(e)`.  Symbolic at `e = 0`; accepts `_MatrixValue`
 *  and `_Complex` arguments. */
case class Csch(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "csch"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Csch(c.head)

  /** `1/sinh`; its one pole is `0` (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r.isZero then None else Some(cschReal(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realFinite(1.0 / math.sinh(x)), _Complex.cschc)


/** The hyperbolic cotangent `coth(e) = cosh(e)/sinh(e)`.  Symbolic at `e = 0`; accepts
 *  `_MatrixValue` and `_Complex` arguments. */
case class Coth(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "coth"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Coth(c.head)

  /** `cosh/sinh`; its one pole is `0` (F_0279). */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => if r.isZero then None else Some(cothReal(toReal(r))))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realFinite(math.cosh(x) / math.sinh(x)), _Complex.cothc)


/** The factorial `fact(e)` = `e!`.
 *
 *  A non-negative integer argument uses the exact table; a non-integer argument is the
 *  analytic continuation `Gamma(e + 1)`, so `fact(0.5)` is `sqrt(pi)/2`.  Stays symbolic
 *  at the poles (negative integers), past the `170!` overflow bound, and on a complex
 *  argument (the `Asin` convention).  Distributes element-wise over a matrix argument
 *  like every other `_Function`.
 *
 *  Differentiating it needs the digamma function, which is not implemented, so
 *  `derive(fact(x), x)` stays symbolic.
 *
 *  @param e the argument expression
 */
case class Factorial(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "fact"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Factorial(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    // An exact non-negative integer argument is computed exactly and without the 170!
    // ceiling, which exists only because a Double overflows there.
    evalUnary(e, env)(x => realOf(factorialOf(x)), exact = {
      case r if exactIntArg(r).isDefined =>
        exactIntArg(r).flatMap(multiFactorialExactWithin(_, BigInt(1), env.limits(Limit.MaxExactFactorial)))
          .map(n => _Rational(n)).toRight(this)
    })


/** The multifactorial `mfact(e, k)` = `e * (e-k) * (e-2k) * ...`.
 *
 *  `mfact(n, 1)` is the ordinary factorial and `mfact(n, 2)` the double factorial, which
 *  the grammar spells `dfact(n)` and desugars to `mfact(n, 2)` -- the same sugar
 *  relationship `log(x)` has with `LogBase(x, 10)`.  Defined for a non-negative integer
 *  argument and a positive integer step; anything else stays symbolic.
 *
 *  @param e the argument expression
 *  @param k the step expression
 */
case class MultiFactorial(e: _Expression, k: _Expression) extends _Function with NamedFunction:
  override def name: String = "mfact"
  override def children: List[_Expression] = List(e, k)
  override def rebuild(c: List[_Expression]): _Expression = MultiFactorial(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (e.eval(env), k.eval(env)) match
      // Exact tier first -- `_Number` is a widening extractor, so anything below it never
      // sees a `_Rational`.  Two cases rather than a guard: by the second, the first
      // argument is known inexact and only the second is exact.
      // Both arguments exact integers: compute exactly, no 170! ceiling.
      case (Right(rx: _Rational), Right(rk: _Rational))
        if exactIntArg(rx).isDefined && exactIntArg(rk).isDefined =>
        (for
          n <- exactIntArg(rx)
          s <- exactIntArg(rk)
          v <- multiFactorialExactWithin(n, s, env.limits(Limit.MaxExactFactorial))
        yield Right(_Rational(v))).getOrElse(Left(this))
      case (Right(rx: _Rational), Right(sv: _Value)) => viaDouble(List(_Number(rx.toDouble), sv), env)
      case (Right(xv: _Value), Right(rs: _Rational)) => viaDouble(List(xv, _Number(rs.toDouble)), env)
      case (Right(_Number(x)), Right(_Number(s))) =>
        multiFactorialOf(x, s).map(r => _Number(r)).toRight(this)
      case (ra, rk) => Left(MultiFactorial(ra.toExpression, rk.toExpression))


/** The gamma function `Gamma(e)`, the analytic continuation of the factorial.
 *
 *  Spelled with a capital `G` in the grammar on purpose: it keeps the lowercase `gamma`
 *  free as an ordinary variable name, which it very commonly is (Lorentz factor,
 *  Euler-Mascheroni constant, regression coefficients).  `Beta` follows the same rule;
 *  `lgamma` does not need it, since it is not a name anyone binds.
 *
 *  Stays symbolic at the poles `0, -1, -2, ...`, on overflow, and on complex arguments.
 *
 *  @param e the argument expression
 */
case class Gamma(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "Gamma"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Gamma(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    // Gamma(n) = (n-1)! at a positive integer, so the exact factorial covers it; every other
    // argument is genuinely transcendental and goes through Lanczos. Lanczos generalises to the
    // complex plane, so Gamma does not give up on a complex argument the way Asin does.
    evalUnary(e, env)(
      x => realOf(gammaOf(x)),
      c => gammaComplex(c.re, c.im).map((r, i) => _Complex.of(r, i)),
      { case r if exactIntArg(r).exists(_.signum > 0) =>
          exactIntArg(r).flatMap(n => multiFactorialExactWithin(n - 1, BigInt(1), env.limits(Limit.MaxExactFactorial)))
            .map(n => _Rational(n)).toRight(this) })


/** The log-gamma function `lgamma(e)` = `ln|Gamma(e)|`.
 *
 *  Stays finite well past the point where `Gamma` itself overflows, which is what it is
 *  for.  Lowercase because, unlike `Gamma`/`Beta`, it collides with nothing.
 *
 *  @param e the argument expression
 */
case class LogGamma(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "lgamma"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = LogGamma(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(lgammaOf(x)))


/** The beta function `Beta(a, b)` = `Gamma(a)Gamma(b) / Gamma(a+b)`.
 *
 *  Capitalised for the same reason as [[Gamma]]: lowercase `beta` stays available as a
 *  variable.  Computed through `lgamma` for positive arguments so it survives large
 *  inputs; stays symbolic when any factor is undefined.
 *
 *  @param a the first argument
 *  @param b the second argument
 */
case class Beta(a: _Expression, b: _Expression) extends _Function with NamedFunction:
  override def name: String = "Beta"
  override def children: List[_Expression] = List(a, b)
  override def rebuild(c: List[_Expression]): _Expression = Beta(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalBinary(a, b, env)(betaOf)


/** The error function `erf(e)`.
 *
 *  Like the rest of the analytic family this has no [[_Function.exactKernel]] — spire supplies no
 *  special functions, so the kernel is `Double`-based and an exact argument falls back to
 *  `viaDouble`, capped at `_Rational.DoubleReliableDigits`.
 *
 *  @param e the argument expression
 */
case class Erf(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "erf"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Erf(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(erfOf(x)))


/** The complementary error function `erfc(e) = 1 − erf(e)`.
 *
 *  Its own node rather than sugar for `1 - erf(x)`, because the kernel computes it without
 *  that subtraction and so keeps its accuracy far out in the tail.
 *
 *  @param e the argument expression
 */
case class Erfc(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "erfc"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Erfc(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(erfcOf(x)))


/** The digamma function `digamma(e) = Γ'(e)/Γ(e)`.
 *
 *  Spelled lowercase, unlike `Gamma`/`Beta`: those are capitalised because `gamma` and
 *  `beta` are extremely common variable names, and `digamma` is not.
 *
 *  @param e the argument expression
 */
case class Digamma(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "digamma"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Digamma(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(digammaOf(x)))


// ── Combinatorial functions ─────────────────────────────────────
// On the Gamma/Factorial template: an exact BigInt path for integer arguments and a Double
// kernel otherwise, with an undefined point leaving the node symbolic.

/** The binomial coefficient `binom(n, k)`.
 *
 *  Generalised to a real upper index by the falling factorial `n(n-1)...(n-k+1)/k!`, so
 *  `binom(-1, 3)` is `-1`; `k` must be a non-negative integer, and the value is `0` for a
 *  negative `k` or for `k > n` at non-negative integer `n`.  Exact for integer arguments,
 *  which is what keeps `binom(30, 15)` an integer rather than a rounded `Double`.
 *
 *  @param n the upper index
 *  @param k the lower index
 */
case class Binom(n: _Expression, k: _Expression) extends _Function with NamedFunction:
  override def name: String = "binom"
  override def children: List[_Expression] = List(n, k)
  override def rebuild(c: List[_Expression]): _Expression = Binom(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (n.eval(env).map(_Based.unwrapExact), k.eval(env).map(_Based.unwrapExact)) match   // F_0336
      // the lower index must be whole: an integer or the reading of one (F_0394), never a true exact non-integer,
      // which a Double read as whole (`binom(4, 2 + 1/10^20)` was 6); the upper index may be real
      case (Right(a: _Rational), Right(b: _Rational)) =>
        def whole(e: _Expression, q: _Rational) = q.toBigIntExact.orElse(gridPointRead(e, q, _Rational.Zero, env).flatMap(_.toBigIntExact))
        whole(k, b) match
          case None     => Left(this)
          case Some(bn) =>
            whole(n, a).flatMap(an => binomExactWithin(an, bn, env.limits(Limit.MaxExactSequenceIndex))).map(v => Right(_Rational(v)))
              .getOrElse(viaDouble(List(_Number(a.toDouble), _Number(bn.toDouble)), env))
      case (Right(_Number(a)), Right(_Number(b))) =>
        binomOfWithin(a, b, env.limits(Limit.MaxExactSequenceIndex)).map(v => _Number(v)).toRight(this)
      case _ => Left(this)


/** The `n`-th Catalan number `catalan(n) = binom(2n, n)/(n+1)`.
 *
 *  @param e the index
 */
case class Catalan(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "catalan"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Catalan(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val cap = env.limits(Limit.MaxExactSequenceIndex)
    evalUnary(e, env)(x => realOf(catalanOfWithin(x, cap)), exact = {
      case r => exactIntArg(r).flatMap(catalanExactWithin(_, cap)).map(v => Right(_Rational(v)))
                  .getOrElse(viaDouble(List(_Number(r.toDouble)), env))
    })


/** The `n`-th harmonic number `harmonic(n) = 1 + 1/2 + ... + 1/n` (`harmonic(0) = 0`).
 *
 *  **Rational-valued, so the exact tier is the interesting one**: `harmonic(4)` is `25/12`
 *  exactly, not `2.0833...`.  Related to the existing [[Digamma]] by `H(n) = psi(n+1) + gamma`,
 *  which the test suite checks rather than assumes.
 *
 *  @param e the index
 */
case class Harmonic(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "harmonic"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Harmonic(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val cap = env.limits(Limit.MaxExactSequenceIndex)
    evalUnary(e, env)(x => realOf(harmonicOfWithin(x, cap)), exact = {
      case r => exactIntArg(r).flatMap(harmonicExactWithin(_, cap)).map(Right(_))
                  .getOrElse(viaDouble(List(_Number(r.toDouble)), env))
    })


// ── Special integral functions ──────────────────────────────────
// The named antiderivatives of the classic non-elementary integrals, on the Gamma/Erf
// template: a symbolic node with a numeric kernel returning Option[Double], so an
// undefined point stays symbolic. `Si`/`Ci`/`Ei` are capitalised and reserved (the
// Gamma/Beta collision reasoning — they are plausible variable names); `li` keeps the
// C spelling; Fresnel uses the spelled `fresnelS`/`fresnelC` (bare `S`/`C` would be
// homoglyph-prone variable collisions).

/** The sine integral `Si(e) = ∫₀ᵉ sin(t)/t dt` — the antiderivative of `sin(v)/v`.
 *
 *  @param e the argument expression
 */
case class Si(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "Si"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Si(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(siOf(x)))


/** The cosine integral `Ci(e)` — the antiderivative of `cos(v)/v`; real only for `e > 0`.
 *
 *  @param e the argument expression
 */
case class Ci(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "Ci"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Ci(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(ciOf(x)))


/** The exponential integral `Ei(e)` — the antiderivative of `e^v/v`; `e = 0` is the pole.
 *
 *  @param e the argument expression
 */
case class Ei(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "Ei"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Ei(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(eiOf(x)))


/** The logarithmic integral `li(e) = Ei(ln e)` — the antiderivative of `1/ln(v)`;
 *  real for `e > 0`, `e ≠ 1`.
 *
 *  @param e the argument expression
 */
case class Li(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "li"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Li(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(liOf(x)))


/** The Fresnel sine integral `fresnelS(e) = ∫₀ᵉ sin(π t²/2) dt`.
 *
 *  @param e the argument expression
 */
case class FresnelS(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "fresnelS"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = FresnelS(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(fresnelSOf(x)))


/** The Fresnel cosine integral `fresnelC(e) = ∫₀ᵉ cos(π t²/2) dt`.
 *
 *  @param e the argument expression
 */
case class FresnelC(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "fresnelC"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = FresnelC(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realOf(fresnelCOf(x)))


/** The regularised lower incomplete gamma `gammaP(a, x) = P(a, x)`.
 *
 *  Exposed directly because it is the chi-squared and gamma cdf, not only an internal step
 *  towards `erf`.
 *
 *  @param a the shape parameter
 *  @param x the argument
 */
case class GammaP(a: _Expression, x: _Expression) extends _Function with NamedFunction:
  override def name: String = "gammaP"
  override def children: List[_Expression] = List(a, x)
  override def rebuild(c: List[_Expression]): _Expression = GammaP(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalBinary(a, x, env)(lowerGammaP)


/** The regularised upper incomplete gamma `gammaQ(a, x) = Q(a, x) = 1 − P(a, x)`.
 *
 *  @param a the shape parameter
 *  @param x the argument
 */
case class GammaQ(a: _Expression, x: _Expression) extends _Function with NamedFunction:
  override def name: String = "gammaQ"
  override def children: List[_Expression] = List(a, x)
  override def rebuild(c: List[_Expression]): _Expression = GammaQ(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalBinary(a, x, env)(upperGammaQ)


/** The regularised incomplete beta `betaI(x, a, b) = I_x(a, b)`.
 *
 *  The Student-t and F cdfs.  Three arguments, which no other `_Function` has; `children`
 *  and `rebuild` carry all three, so the generic traversal handles it like any other node.
 *
 *  @param x the argument, in `[0, 1]`
 *  @param a the first shape parameter
 *  @param b the second shape parameter
 */
case class BetaI(x: _Expression, a: _Expression, b: _Expression) extends _Function with NamedFunction:
  override def name: String = "betaI"
  override def children: List[_Expression] = List(x, a, b)
  override def rebuild(c: List[_Expression]): _Expression = BetaI(c.head, c(1), c(2))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (x.eval(env), a.eval(env), b.eval(env)) match
      case (Right(_Number(xv)), Right(_Number(av)), Right(_Number(bv))) =>
        // `_Number` widens over `_Rational`, so exact arguments are read as Doubles here --
        // correct for this tier, which has no arbitrary-precision kernel to offer.
        incompleteBetaOf(xv, av, bv).map(v => _Number(v)).toRight(this)
      case (rx, ra, rb) => Left(BetaI(rx.toExpression, ra.toExpression, rb.toExpression))
