package it.grypho.scala.leonardo
package scalar

import core.*


/** The integer kernels behind `floor`, `ceil`, `round` and `mod` (F_0324, LT L_0080).
 *
 *  Every kernel is exact where its operands are: a `Double` rounds to the `Double` the hardware
 *  holds, a rational to the exact integer, a surd to the exact integer too -- decided by integer
 *  arithmetic on `a + b·√d`, never by reading the surd at the working precision, which for
 *  `√(10⁸⁰ − 1)` is `10⁴⁰` itself while the floor is one less.
 *
 *  **`round` goes half away from zero** (`round(2.5)` is `3`, `round(-2.5)` is `-3`), the convention
 *  of a mathematics course, of C's `round`, MATLAB and Excel; Python and numpy go half to even.  It
 *  is stated because it cannot be inferred and the two disagree on every tie.
 */
private[scalar] object Rounding:

  /** `⌊x⌋`; `+ 0.0` turns a negative zero (`ceil(-0.5)`) into the zero it should read as. */
  def floorD(x: Double): Double = math.floor(x) + 0.0

  /** `⌈x⌉`. */
  def ceilD(x: Double): Double = math.ceil(x) + 0.0

  /** The nearest integer to `x`, a tie going away from zero.  The fractional part is formed by
   *  subtracting the floor, which is exact, so the largest double below one half is not pushed to
   *  `1` by the rounding of `x + 0.5`. */
  def roundD(x: Double): Double =
    if !x.isFinite then x
    else
      val a = math.abs(x)
      val f = math.floor(a)
      val r = if a - f >= 0.5 then f + 1.0 else f
      (if x < 0.0 then -r else r) + 0.0

  /** `x - y·⌊x/y⌋`, the remainder with the sign of the divisor (Python's convention).
   *
   *  **Not computed from that formula**: once `x/y` passes `2⁵³` the quotient has no units digit and
   *  the difference is noise -- the conditioning rule's textbook form.  `x % y` is the exact
   *  remainder of the two doubles (representable by construction), and only its sign is adjusted.
   *  `None` for a zero divisor or a non-finite operand.
   */
  def modD(x: Double, y: Double): Option[Double] =
    if !x.isFinite || !y.isFinite || y == 0.0 then None
    else
      val r = x % y
      val m = if r != 0.0 && ((r < 0.0) != (y < 0.0)) then r + y else r
      Option.when(m.isFinite)(m + 0.0)

  /** A real kernel for [[Floor]] and its siblings: defined where `x` is finite. */
  def real(f: Double => Double)(x: Double): Option[_Value] =
    Option.when(x.isFinite)(_Number(f(x)))

  /** `⌊r⌋` of a rational.  `BigInt./%` truncates towards zero, so a negative remainder is corrected. */
  def floorOf(r: _Rational): BigInt =
    val (q, rem) = r.num /% r.den
    if rem.signum < 0 then q - 1 else q

  /** `⌈r⌉` of a rational. */
  def ceilOf(r: _Rational): BigInt = -floorOf(r.negate)

  /** The nearest integer to a rational, a tie going away from zero. */
  def roundOf(r: _Rational): BigInt =
    val (q, rem) = r.num.abs /% r.den
    val m = if rem * 2 >= r.den then q + 1 else q
    if r.num.signum < 0 then -m else m

  /** `⌊(n1 + n2·√d) / den⌋` for `n2 ≠ 0` and `d` not a perfect square, so that `n2·√d` is irrational.
   *
   *  With `t = ⌊|n2|·√d⌋ = isqrt(n2²·d)` the irrational term lies strictly between two integers, so
   *  the numerator lies strictly inside `(m, m + 1)` for the integer `m` below, and dividing by a
   *  positive `den` keeps it inside one integer's unit interval: the floor is `⌊m / den⌋`.
   */
  private def surdFloor(n1: BigInt, n2: BigInt, den: BigInt, d: BigInt): BigInt =
    val t = _Surd.isqrt(n2 * n2 * d)
    val m = if n2.signum >= 0 then n1 + t else n1 - t - 1
    val (q, rem) = m /% den
    if rem.signum < 0 then q - 1 else q

  /** `a + b·√d` as `(n1 + n2·√d) / den`, over the product of the two denominators. */
  private def split(s: _Surd): (BigInt, BigInt, BigInt) =
    (s.a.num * s.b.den, s.b.num * s.a.den, s.a.den * s.b.den)

  /** `⌊s⌋` of an exact surd. */
  def floorS(s: _Surd): BigInt =
    val (n1, n2, den) = split(s)
    surdFloor(n1, n2, den, s.d)

  /** `⌈s⌉`: a surd is never an integer, so one above the floor. */
  def ceilS(s: _Surd): BigInt = floorS(s) + 1

  /** The nearest integer to a surd.  There is no tie to break -- a surd is irrational -- so it is
   *  `⌊s + 1/2⌋`, read with the half folded into the numerator. */
  def roundS(s: _Surd): BigInt =
    val (n1, n2, den) = split(s)
    surdFloor(2 * n1 + den, 2 * n2, 2 * den, s.d)

  // ── F_0448: the rounding modes and the decimals ────────────────────────────────────────────

  /** `⌊a / b⌋` for `b > 0`. */
  private def floorDiv(a: BigInt, b: BigInt): BigInt =
    val (q, rem) = a /% b
    if rem.signum < 0 then q - 1 else q

  /** `x` rounded in `mode`.  `up` is `−down(−x)`'s mirror and is read from the fraction above the
   *  floor, exact for every `x` that can tie; `down` is that mirror, so the fraction it compares is
   *  always the exact one.  `even` is `rint`, which ties to even and is exact. */
  def roundD(x: Double, mode: RoundMode): Double =
    def up(y: Double): Double = { val f = math.floor(y); if y - f >= 0.5 then f + 1.0 else f }
    if !x.isFinite then x
    else
      val r = mode match
        case RoundMode.Away => roundD(x)
        case RoundMode.Even => math.rint(x)
        case RoundMode.Up   => up(x)
        case RoundMode.Down => -up(-x)
        case RoundMode.Zero => if x < 0.0 then math.ceil(x) else math.floor(x)
      r + 0.0

  /** A rational rounded in `mode`, exactly. */
  def roundOf(r: _Rational, mode: RoundMode): BigInt = mode match
    case RoundMode.Away => roundOf(r)
    case RoundMode.Up   => floorDiv(2 * r.num + r.den, 2 * r.den)
    case RoundMode.Down => -floorDiv(r.den - 2 * r.num, 2 * r.den)
    case RoundMode.Zero => r.num / r.den     // BigInt division truncates towards zero
    case RoundMode.Even =>
      val (q, rem) = r.num.abs /% r.den
      val twice    = rem * 2
      val m        = if twice > r.den || (twice == r.den && q.testBit(0)) then q + 1 else q
      if r.num.signum < 0 then -m else m

  /** A surd rounded in `mode`: a surd is irrational, so it never ties and every nearest mode is
   *  [[roundS]]; truncation is the floor of a positive surd and the ceiling of a negative one, the
   *  sign read off the exact floor. */
  def roundS(s: _Surd, mode: RoundMode): BigInt =
    if mode.nearest then roundS(s)
    else { val f = floorS(s); if f.signum >= 0 then f else f + 1 }

  /** `x` rounded to `n` decimals in `mode`, or `None` when the answer overflows a `Double`.
   *
   *  **Not `round(x·10ⁿ)/10ⁿ` in `Double`**: that product rounds before the rounding does, and it
   *  overflows for a large `x` (`round(1e300, 10)` would be infinite).  The `Double` is read as the
   *  exact binary rational it is, rounded exactly, and the decimal answer converted back once, so the
   *  answer is the nearest `Double` to the correctly rounded value: `round(2.675, 2)` is `2.67`,
   *  because the `Double` written `2.675` lies below it.  A finite `Double` has at most 1074 binary
   *  fraction digits, so at `n ≥ 1074` it is already whole at that scale and is its own answer; at
   *  `n ≤ −330` every finite `Double` is less than half a unit of `10⁻ⁿ`, and the answer is `0`.  Both
   *  bounds keep the exact work small whatever `n` is.
   *
   *  @param x    the value
   *  @param n    the number of decimals, a whole number
   *  @param mode how a tie is broken, or truncation
   *  @return the rounded value, or `None` past `Double`'s range
   */
  def roundToD(x: Double, n: Double, mode: RoundMode): Option[Double] =
    if !x.isFinite then None
    else if n >= 1074 then Some(x + 0.0)
    else if n <= -330 then Some(0.0)
    else
      val k = n.toInt
      val p = BigInt(10).pow(math.abs(k))
      _Rational.fromDouble(x).flatMap { q =>
        val scaled = if k >= 0 then _Rational.of(q.num * p, q.den) else _Rational.of(q.num, q.den * p)
        scaled.flatMap { s =>
          val m = roundOf(s, mode)
          (if k >= 0 then _Rational.of(m, p) else Some(_Rational(m * p))).map(_.toDouble + 0.0)
        }
      }.filter(_.isFinite)


/** The floor function `floor(e)` -- the greatest integer not above `e` (F_0324).
 *
 *  On the `Abs` template.  **Exact on exact input**: a rational or a surd answers the exact integer
 *  (a `_Rational`), the surd decided by integer arithmetic rather than by a reading at the working
 *  precision.  A real answers a `Double` that is a whole number; a dense matrix is mapped
 *  element-wise.  A complex or interval argument stays unevaluated, the `Asin` convention: neither
 *  has an order to round in.  `derive` is zero away from the integers, where the function jumps
 *  (`differentiable` excludes them).
 *
 *  @param e the argument expression
 */
case class Floor(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "floor"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Floor(c.head)

  // a value whole only as a reading is that integer's (F_0384, the owner's decision)
  override def eval(env: Environment): Either[_Expression, _Value] =
    gridPointOf(e, _Rational.Zero, env).fold(
      evalUnary(e, env)(Rounding.real(Rounding.floorD), exact = { case r => Right(_Rational(Rounding.floorOf(r))) }))(Right(_))

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s => Right(_Rational(Rounding.floorS(s)))


/** The ceiling function `ceil(e)` -- the least integer not below `e` (F_0324); see [[Floor]].
 *
 *  @param e the argument expression
 */
case class Ceil(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "ceil"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Ceil(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    gridPointOf(e, _Rational.Zero, env).fold(
      evalUnary(e, env)(Rounding.real(Rounding.ceilD), exact = { case r => Right(_Rational(Rounding.ceilOf(r))) }))(Right(_))

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s => Right(_Rational(Rounding.ceilS(s)))


/** The rounding function `round(e)` -- the nearest integer to `e`, **a tie going away from zero**
 *  (F_0324; see [[Rounding]] for why that convention); see [[Floor]] for the rest.
 *
 *  @param e the argument expression
 */
case class Round(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "round"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Round(c.head)

  // round jumps at the half-integers, so a reading of one of them is that half-integer, rounded away from zero
  override def eval(env: Environment): Either[_Expression, _Value] =
    val half = _Rational.of(BigInt(1), BigInt(2)).getOrElse(_Rational.Zero)
    gridPointOf(e, half, env).fold(
      evalUnary(e, env)(Rounding.real(Rounding.roundD), exact = { case r => Right(_Rational(Rounding.roundOf(r))) }))(
      g => Right(_Rational(Rounding.roundOf(g))))

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s => Right(_Rational(Rounding.roundS(s)))


/** How `round` breaks a tie, or whether it rounds to the nearest integer at all (F_0448).
 *
 *  The four nearest modes differ only at a tie, a value exactly halfway between two integers:
 *  `away` from zero (`round`'s default, F_0324), to the `even` neighbour (Python, numpy, IEEE 754's
 *  default, the banker's rounding), `up` towards `+∞` (`⌊x + 1/2⌋`) and `down` towards `−∞`
 *  (`⌈x − 1/2⌉`).  **`zero` is not a tie mode**: it truncates towards zero, `round(-2.7, zero)` is
 *  `-2`, the integer part C's `trunc` and MATLAB's `fix` answer.
 *
 *  @param word the slot word the grammar reads it as, and prints it as
 */
enum RoundMode(val word: String):
  /** Half away from zero: `round(2.5)` is `3` and `round(-2.5)` is `-3`. */
  case Away extends RoundMode("away")
  /** Half to the even neighbour: `round(2.5, even)` is `2` and `round(3.5, even)` is `4`. */
  case Even extends RoundMode("even")
  /** Half towards `+∞`: `round(-2.5, up)` is `-2`. */
  case Up extends RoundMode("up")
  /** Half towards `−∞`: `round(2.5, down)` is `2`. */
  case Down extends RoundMode("down")
  /** Truncation towards zero, not to the nearest integer: `round(2.7, zero)` is `2`. */
  case Zero extends RoundMode("zero")

  /** Whether this mode rounds to the nearest integer, so that it jumps at the half-integers;
   *  truncation jumps at the non-zero integers instead. */
  def nearest: Boolean = this != RoundMode.Zero


/** `round(e, mode)` -- the integer [[RoundMode]] `mode` rounds `e` to (F_0448); see [[Round]] for
 *  the default mode and [[Floor]] for the rest.
 *
 *  **A node of its own rather than a field on [[Round]]**: `Round` is a published case class, and a
 *  field would change its constructor, `copy` and `unapply`.  Exact on exact input (a surd decided by
 *  integer arithmetic), a `Double` answering a whole `Double`, a dense matrix element-wise; a complex
 *  or interval argument stays unevaluated.  A working-precision reading of a jump is that jump, as
 *  for `round` (F_0384): a half-integer for the nearest modes, an integer for truncation.
 *
 *  @param e    the argument expression
 *  @param mode how a tie is broken, or truncation
 */
final case class RoundBy(e: _Expression, mode: RoundMode) extends _Function:
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = RoundBy(c.head, mode)
  // the default mode prints as `round` itself, which is what `round(x, away)` reads back as (F_0460)
  override def toString: String = if mode == RoundMode.Away then s"round($e)" else s"round($e, ${mode.word})"

  override def eval(env: Environment): Either[_Expression, _Value] =
    val offset = if mode.nearest then _Rational.of(BigInt(1), BigInt(2)).getOrElse(_Rational.Zero) else _Rational.Zero
    gridPointOf(e, offset, env).fold(
      evalUnary(e, env)(Rounding.real(Rounding.roundD(_, mode)),
                        exact = { case r => Right(_Rational(Rounding.roundOf(r, mode))) }))(
      g => Right(_Rational(Rounding.roundOf(g, mode))))

  override protected def surdKernel: PartialFunction[_Surd, Either[_Expression, _Value]] =
    case s => Right(_Rational(Rounding.roundS(s, mode)))


/** `round(e, digits, mode)` -- `e` rounded to `digits` decimals (F_0448, the owner's decision):
 *  `round(e·10ᵈ, mode)/10ᵈ`, so a negative `digits` rounds to tens, hundreds, …  `round(x, n)` is
 *  the default mode, `away`.
 *
 *  **In the input's tier.**  An exact `e` is rounded exactly, through [[RoundBy]] (or [[Round]]) of
 *  `e·10ᵈ`, so a surd stays decided by integer arithmetic and a reading of a tie is the tie; `10ᵈ` is
 *  an exact power, held to [[core.Limit.MaxExactPowerBits]].  A `Double` answers the `Double` nearest
 *  the correctly rounded value of the binary number it holds ([[Rounding.roundToD]]): `round(2.675, 2)`
 *  is `2.67`, as in Python, because `2.675` is stored below the tie.  A dense matrix is mapped
 *  element-wise.  `digits` must be a whole number (a reading of one counts); anything else, a complex
 *  or interval argument, or an answer past `Double`'s range stays unevaluated.
 *
 *  @param e      the argument expression
 *  @param digits the number of decimals, a whole number
 *  @param mode   how a tie is broken, or truncation
 */
final case class RoundTo(e: _Expression, digits: _Expression, mode: RoundMode) extends _Function:
  override def children: List[_Expression] = List(e, digits)
  override def rebuild(c: List[_Expression]): _Expression = RoundTo(c.head, c(1), mode)
  override def toString: String =
    if mode == RoundMode.Away then s"round($e, $digits)" else s"round($e, $digits, ${mode.word})"

  /** The rounding to an integer this call scales: [[Round]] for the default mode. */
  private def unit(x: _Expression): _Expression = if mode == RoundMode.Away then Round(x) else RoundBy(x, mode)

  /** `10ᵈ`, its `10` in the tier of the call's operands (a bare `x` has none, the digits do). */
  private def tenToDigits: _Expression = Power(_Rational.literalLike(10, Product(e, digits)), digits)

  /** `e·10ᵈ`, the argument whose (half-)integers are where this call jumps. */
  private[leonardo] def scaled: _Expression = Product(e, tenToDigits)

  /** This call as `round(e·10ᵈ, mode)/10ᵈ`, the form the analyses read (its jumps, limits and pieces). */
  private[leonardo] def lowered: _Expression = Ratio(unit(scaled), tenToDigits)

  /** Whether `10ᵈ` is a `Double` that underflowed to zero (F_0460), so that [[lowered]] divides by it. */
  private[leonardo] def scaleUnderflows(env: Environment): Boolean = tenToDigits.eval(env) match
    case Right(v) if _Surd.isExact(v) => false
    case Right(_Number(t))            => t == 0.0
    case _                            => false

  /** The number of decimals, when it is a whole number (a working-precision reading of one counts). */
  private def wholeDigits(env: Environment): Option[BigInt] =
    digits.eval(env).map(_Based.unwrapExact).toOption.flatMap {
      // an exact whole number is read exactly, past Double's range too: 10^400 is no Double (F_0460)
      case r: _Rational if r.toBigIntExact.isDefined => r.toBigIntExact
      case v => wholeValue(digits, v, env).flatMap(d => _Rational.fromDouble(d)).flatMap(_.toBigIntExact)
    }

  override def eval(env: Environment): Either[_Expression, _Value] =
    def symbolic(x: Either[_Expression, _Value]): Either[_Expression, _Value] =
      Left(RoundTo(x.toExpression, digits.eval(env).toExpression, mode))
    // the exact path: 10ᵈ exactly, then the integer rounding of e·10ᵈ, read from `e` so a reading is a tie's
    def exactly(arg: _Expression, n: BigInt): Either[_Expression, _Value] =
      Power(_Rational(10), _Rational(n)).eval(env) match
        case Right(p: _Rational) => Ratio(unit(Product(arg, p)), p).eval(env) match
          case done @ Right(v) if _Surd.isExact(v) => done
          case _                                   => symbolic(arg.eval(env))
        case _ => symbolic(arg.eval(env))
    wholeDigits(env) match
      case None => symbolic(e.eval(env))
      case Some(n) =>
        val arg = e.eval(env).map(_Based.unwrapExact)
        arg match
          // an exact integer at a non-negative number of decimals is its own answer, at any `n`
          case Right(r: _Rational) if n.signum >= 0 && r.toBigIntExact.isDefined => Right(r)
          case Right(v) if _Surd.isExact(v)  => exactly(e, n)
          case Right(_Number(x))             => Rounding.roundToD(x, n.toDouble, mode).map(d => _Number(d)).toRight(this)
          case Right(mv: _MatrixValue)       =>
            mapMatrix(mv, x => Rounding.roundToD(x, n.toDouble, mode).getOrElse(Double.NaN))
          case Left(m: _MatrixShaped)        => m.rebuild(m.children.map(c => RoundTo(c, digits, mode))).eval(env)
          // F_0289: a closed expression holding a named constant is rounded from its exact value's readings
          case Left(c) if c.freeVars.isEmpty && containsConstant(c) => exactly(e, n)
          case other                         => symbolic(other)

  /** Why a call on a number stays unevaluated (F_0448), or `None` when it evaluated or is symbolic.
   *  @param env the bindings and the working precision
   *  @return the reason, as text */
  def declined(env: Environment): Option[String] =
    // only a call on a real number, or a dense matrix of them, has a reason to give
    def real(x: Either[_Expression, _Value]): Boolean = x match
      case Right(_Number(_)) | Right(_: _MatrixValue) => true
      case _                                          => false
    val arg = e.eval(env).map(_Based.unwrapExact)
    if !real(arg) || eval(env).isRight then None
    else
      val dv = digits.eval(env).map(_Based.unwrapExact)
      (wholeDigits(env), arg) match
        case (None, _) if real(dv)            => Some(s"the number of decimals must be a whole number, not ${dv.toExpression}")
        case (None, _)                        => None
        case (Some(n), Right(v)) if _Surd.isExact(v) =>
          Some(s"10^$n is past the exact tier's budget (Limit.MaxExactPowerBits)")
        case (Some(_), Right(_: _MatrixValue)) => Some("an element's answer is past the range of a Double")
        case (Some(_), _)                      => Some("the answer is past the range of a Double")


/** The remainder `mod(a, b) = a - b·⌊a/b⌋`, **with the sign of the divisor** (F_0324, Python's
 *  convention): `mod(-7, 3)` is `2` and `mod(7, -3)` is `-2`.
 *
 *  Exact on exact operands (evaluated from the definition, so a surd operand stays exact), and on
 *  `Double`s the exact remainder of the two values rather than the formula, which loses every digit
 *  once `a/b` passes `2⁵³`.  A zero divisor, a non-finite operand, a complex, interval or matrix
 *  operand stays unevaluated.  `derive` is `a' - b'·⌊a/b⌋`, away from the jumps.
 *
 *  @param a the dividend
 *  @param b the divisor
 */
case class Mod(a: _Expression, b: _Expression) extends _Function with NamedFunction:
  override def name: String = "mod"
  override def children: List[_Expression] = List(a, b)
  override def rebuild(c: List[_Expression]): _Expression = Mod(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    // a named constant is read at the working precision, as `floor(pi)` reads it (F_0289)
    def operand(x: _Expression): Either[_Expression, _Value] = x.eval(env).map(_Based.unwrapExact) match
      case Left(c) if c.freeVars.isEmpty && containsConstant(c) => foldConstants(c, env).eval(env).map(_Based.unwrapExact)
      case other                                                => other
    (operand(a), operand(b)) match
      case (Right(x: _Value), Right(y: _Value)) if _Surd.isExact(x) && _Surd.isExact(y) =>
        y match
          case r: _Rational if r.isZero => Left(Mod(x, y))
          // a dividend that is a reading of a multiple of the divisor leaves no remainder (F_0384)
          case _ if gridPointOf(Ratio(a, b), _Rational.Zero, env).isDefined => Right(_Rational.Zero)
          case _ =>
            Sum(x, Product(_Rational(-1), Product(y, Floor(Ratio(x, y))))).eval(env) match
              case done @ Right(_) => done
              case _               => Left(Mod(x, y))
      case (Right(_Number(x)), Right(_Number(y))) =>
        Rounding.modD(x, y).map(v => _Number(v)).toRight(this)
      case (ra, rb) => Left(Mod(ra.toExpression, rb.toExpression))
