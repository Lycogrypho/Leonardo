package it.grypho.scala.leonardo
package core


/** The working precision a structural rule decides at (F_0464, the owner's decision: at the working precision).
 *
 *  `simplify`, `derive`, `expand` and the algebraic pass have no [[Environment]], yet their rules ask whether an exact
 *  number is `0`, `1`, `-1` or whole, and the exact tier carries every irrational as a rational at the working
 *  precision (F_0177): `ln(8)/ln(2)` is `3` less about `10^-31`.  They read this thread-scoped value instead, the
 *  mechanism the parser uses for exact mode.  Every functional node (`derive(...)`, `integral(...)`, ...) installs its
 *  environment's working precision around its `eval`; a pass a library caller runs directly decides at
 *  [[Environment.DefaultWorkingPrecision]].
 */
private[leonardo] object WorkingPrecision:
  private val scoped: ThreadLocal[Int] = new ThreadLocal[Int] {
    override def initialValue(): Int = Environment.DefaultWorkingPrecision
  }

  /** The working precision of the evaluation running on this thread. */
  def current: Int = scoped.get()

  /** Runs `body` with `digits` as the working precision its structural rules decide at, then restores the previous one.
   *  @param digits the working precision
   *  @param body   the computation
   *  @return what `body` returns */
  def within[A](digits: Int)(body: => A): A =
    val previous = scoped.get()
    if previous == digits then body
    else
      scoped.set(digits)
      try body
      finally scoped.set(previous)


/** F_0177's equality at an explicit working precision: `|a - b|*10^wp <= max(|a|, |b|, 1)`, decided in integers,
 *  multiplied through by both (positive) denominators, so no rounding enters the decision.
 *  @param a  one exact value
 *  @param b  the other
 *  @param wp the working precision
 *  @return whether the two are equal at `wp` digits */
private[leonardo] def agreeAt(a: _Rational, b: _Rational, wp: Int): Boolean =
  val difference = (a.num * b.den - b.num * a.den).abs * BigInt(10).pow(wp)
  val scale      = (a.num.abs * b.den).max(b.num.abs * a.den).max(a.den * b.den)
  difference <= scale

/** The integer an exact value is at the working precision `wp` (F_0464): the integer nearest to it, when the two agree
 *  ([[agreeAt]]); a surd is read at `wp + GuardDigits` first.  **Zero is exact**: agreeing with `0` is the absolute
 *  test `|v|*10^wp <= 1`, which a quantity that scales with the input must never meet (the units rule: an exact
 *  coefficient `10^-35` is no zero, `OverdeterminedSystemTest`'s F_0260 case), so only `0` itself is `0`; agreeing
 *  with a non-zero integer is relative to it.
 *  @param v  the value
 *  @param wp the working precision
 *  @return the integer, or `None` when `v` is not exact or agrees with no integer */
private[leonardo] def integerAt(v: _Expression, wp: Int): Option[BigInt] =
  _Surd.exactOf(v, wp + GuardDigits).flatMap { q =>
    val (quot, rem) = (q.num * 2 + q.den) /% (q.den * 2)
    val k = if rem.signum < 0 then quot - 1 else quot
    Option.when(if k.signum == 0 then q.signum == 0 else agreeAt(q, _Rational(k), wp))(k)
  }

/** Whether `d` is close enough to an integer for its exact value to be one at `wp` digits: within `10^-wp`, or within
 *  the `Double`'s own rounding (`1e-15`, a few units in the last place) above 15 digits, relative.  The fast path of
 *  [[integerReading]]: a value farther off agrees with no integer, whatever its exact form. */
private def wpNearInteger(d: Double, wp: Int): Boolean =
  d.isFinite && math.abs(d - math.rint(d)) <= 2.0 * math.max(math.pow(10.0, -wp), 1e-15) * math.max(1.0, math.abs(d))

/** The integer a number is in a structural rule (F_0464): an exact value (a rational, a surd) is the integer it agrees
 *  with at the working precision ([[WorkingPrecision.current]], [[integerAt]]), so a carried `ln(8)/ln(2)` is `3` and
 *  `2 + 2/10^20` at 30 digits is no integer; a `Double` (or a based value) is the integer it is exactly.
 *  @param e the number
 *  @return the integer, or `None` when `e` is not one or no number */
private[leonardo] def integerReading(e: _Expression): Option[BigInt] = e match
  case r: _Rational if r.den == 1         => Some(r.num)
  case x @ _Number(d) if _Surd.isExact(x) =>
    val wp = WorkingPrecision.current
    if wpNearInteger(d, wp) then integerAt(x, wp) else None
  case _Number(d)                         => Option.when(Whole.isWhole(d))(BigDecimal(d).toBigInt)
  case _                                  => None

/** Whether `q*k` is whole in a structural rule (F_0464): an exact `k` at the working precision ([[integerReading]]),
 *  a `Double` exactly; a surd never.  The half-integer (`q = 2`) and `p/q` exponent tests.
 *  @param k the number
 *  @param q the multiplier
 *  @return whether `q*k` is an integer */
private[leonardo] def wholeTimes(k: _Expression, q: Int): Boolean = k match
  case r: _Rational => _Rational.of(r.num * q, r.den).exists(x => integerReading(x).isDefined)
  case _: _Surd     => false
  case _Number(d)   => Whole.isWhole(d * q)
  case _            => false

/** A number as a structural rule reads it (F_0464): the widening [[_Number]] extractor, except that an exact value
 *  reads as the integer it is at the working precision ([[integerReading]]), and an exact value that is no integer
 *  there never reads as one: where its `Double` rounds onto an integer, it reads as the adjacent `Double` on its own
 *  side.  So `d == 1.0`, `Whole.isWhole(d)` and the order tests a rule writes are decided on the exact value, and the
 *  `Double` tier reads exactly what `_Number` reads. */
private[leonardo] object RuleValue:
  /** @param e the expression
   *  @return its reading, or `None` when it is no real number */
  def unapply(e: _Expression): Option[Double] = e match
    case x @ _Number(d) if _Surd.isExact(x) => Some(exactReading(x, d))
    case _Number(d)                         => Some(d)
    case _                                  => None

  private def exactReading(x: _Expression, d: Double): Double =
    if !d.isFinite then d
    else integerReading(x) match
      case Some(k)                  => k.toDouble
      case None if Whole.isWhole(d) =>
        val digits = WorkingPrecision.current + GuardDigits
        val above  = _Surd.exactOf(x, digits).exists(q => q.compare(_Rational(BigDecimal(d).toBigInt)) > 0)
        if above then math.nextUp(d) else math.nextDown(d)
      case None                     => d
