package it.grypho.scala.leonardo
package core


/** Companion for the exact complex value [[_ExactComplex]] (F_0502): the factory and the exact arithmetic of the
 *  Gaussian rationals `Q(i)`.
 *
 *  Every operation reads its operands through [[exactParts]], so a rational is `r + 0i`, and answers through
 *  [[of]], so a result with a zero imaginary part is a plain [[_Rational]].  An operand that is not exact (a
 *  surd, a `Double`) answers `None`: the caller then takes the `Double` route through [[_Complex.parts]], which
 *  reads an exact complex as two `Double`s.
 */
object _ExactComplex:

  /** The imaginary unit, what `i` parses to under `exact on`. */
  val I: _ExactComplex = new _ExactComplex(_Rational.Zero, _Rational.One)

  /** Smart factory: a zero imaginary part collapses to the rational `re`.
   *  @param re the real part
   *  @param im the imaginary part
   *  @return `re + im·i`, or `re` itself when `im` is zero
   */
  def of(re: _Rational, im: _Rational): _Value =
    if im.isZero then re else new _ExactComplex(re, im)

  /** The rational parts of an exact value: a rational is `(r, 0)`; `None` for anything else.
   *  @param v the value
   *  @return `(re, im)`, or `None` */
  private[leonardo] def exactParts(v: _Value): Option[(_Rational, _Rational)] = v match
    case r: _Rational     => Some((r, _Rational.Zero))
    case c: _ExactComplex => Some((c.re, c.im))
    case _                => None

  /** Whether either operand is an exact complex: the operator arms' test. */
  private[leonardo] def involves(x: _Value, y: _Value): Boolean =
    x.isInstanceOf[_ExactComplex] || y.isInstanceOf[_ExactComplex]

  /** `x + y`, exact; `None` when an operand is not exact. */
  private[leonardo] def add(x: _Value, y: _Value, policy: GcdPolicy): Option[_Value] =
    for (a, b) <- exactParts(x); (c, d) <- exactParts(y) yield of(a.add(c, policy), b.add(d, policy))

  /** `x − y`, exact; `None` when an operand is not exact. */
  private[leonardo] def subtract(x: _Value, y: _Value, policy: GcdPolicy): Option[_Value] =
    for (a, b) <- exactParts(x); (c, d) <- exactParts(y) yield of(a.subtract(c, policy), b.subtract(d, policy))

  /** `x · y = (ac − bd) + (ad + bc)i`, exact; `None` when an operand is not exact. */
  private[leonardo] def multiply(x: _Value, y: _Value, policy: GcdPolicy): Option[_Value] =
    for (a, b) <- exactParts(x); (c, d) <- exactParts(y) yield
      of(a.multiply(c, policy).subtract(b.multiply(d, policy), policy),
         a.multiply(d, policy).add(b.multiply(c, policy), policy))

  /** `x / y`, by the conjugate: `(a + bi)(c − di) / (c² + d²)`.  `None` when an operand is not exact, or for a
   *  zero divisor, which stays symbolic as in the real path. */
  private[leonardo] def divide(x: _Value, y: _Value, policy: GcdPolicy): Option[_Value] =
    for
      (a, b) <- exactParts(x)
      (c, d) <- exactParts(y)
      den    = c.multiply(c, policy).add(d.multiply(d, policy), policy)
      if !den.isZero
      re     <- a.multiply(c, policy).add(b.multiply(d, policy), policy).divide(den, policy)
      im     <- b.multiply(c, policy).subtract(a.multiply(d, policy), policy).divide(den, policy)
    yield of(re, im)

  /** `x^k` for an integer `k`; a negative power is the reciprocal's.  `None` when `x` is not exact, for `0` to a
   *  negative power, or when the result's size passes `maxBits`.
   *
   *  **No gcd until the end** (F_0525), the `_Rational.pow` rule (F_0256): the base is written over one integer
   *  denominator, `(A + Bi)/D` from the parts in lowest terms, the Gaussian integer `A + Bi` is raised by binary exponentiation in `BigInt`, and
   *  each part of `(A + Bi)ᵏ/Dᵏ` is reduced once by `policy`.  Multiplying through `_Rational` ran about six gcds
   *  per step on parts of up to `maxBits`.  The size is bounded from the base actually raised, the reciprocal for
   *  `k < 0`: `|k|` times the larger of `bits(|A| + |B|)` and `bits(D)`, which bound the parts before reduction.
   *  @param x       the base
   *  @param k       the exponent
   *  @param policy  the reduction policy
   *  @param maxBits the size budget, [[Limit.MaxExactPowerBits]]
   *  @return the power, or `None` */
  private[leonardo] def pow(x: _Value, k: Int, policy: GcdPolicy, maxBits: Long): Option[_Value] =
    val base = if k >= 0 then exactParts(x) else divide(_Rational.One, x, policy).flatMap(exactParts)
    base.flatMap { (a0, b0) =>
      // each part reduced once (a parsed `3/7` may arrive as `21/49`), so `D` is the least common denominator
      val ((an, ad), (bn, bd)) = (_Rational.reduce(a0.num, a0.den), _Rational.reduce(b0.num, b0.den))
      val d      = lcm(ad, bd)
      val (p, q) = (an * (d / ad), bn * (d / bd))
      val e      = math.abs(k.toLong)
      val bits   = math.max((p.abs + q.abs).bitLength, d.bitLength).toLong
      // `|Int.MinValue|` passes `Int` only where `D = 1`, whose power is never taken
      Option.when(bits * e <= maxBits && (d == 1 || e <= Int.MaxValue)) {
        val (re, im) = gaussianPow(p, q, e)
        val dk       = if d == 1 then d else d.pow(e.toInt)
        // A part coprime to D is coprime to Dᵏ, and that test is one division by the small D: only a part that
        // shares a prime with D needs the reduction, a gcd on parts of up to maxBits.
        def part(n: BigInt): _Rational =
          _Rational.make(n, dk, if (n % d).gcd(d) == 1 then GcdPolicy.Lazy else policy)
        of(part(re), part(im))
      }
    }

  private def lcm(a: BigInt, b: BigInt): BigInt = if a == b then a else a / a.gcd(b) * b

  /** `(a + bi)ᵉ` over the Gaussian integers, by binary exponentiation. */
  private def gaussianPow(a: BigInt, b: BigInt, e: Long): (BigInt, BigInt) =
    @annotation.tailrec
    def loop(fa: BigInt, fb: BigInt, e: Long, ra: BigInt, rb: BigInt): (BigInt, BigInt) =
      if e == 0 then (ra, rb)
      else
        val (na, nb) = if (e & 1L) == 1L then (ra * fa - rb * fb, ra * fb + rb * fa) else (ra, rb)
        if e == 1 then (na, nb) else loop(fa * fa - fb * fb, 2 * fa * fb, e >> 1, na, nb)
    loop(a, b, e, BigInt(1), BigInt(0))


/** An exact complex number `re + im·i` with rational parts, a Gaussian rational (F_0502).
 *
 *  Built under `exact on`, where `i` parses to [[_ExactComplex.I]], and kept exact by `+ − × ÷` and integer powers.
 *  The imaginary part is never zero: [[_ExactComplex.of]] collapses that case to a [[_Rational]].  **It is not
 *  real**, so the widening `_Number` extractor does not match it; a kernel with no exact arm reads it through
 *  [[_Complex.parts]] as two `Double`s.
 *
 *  @param re the real part
 *  @param im the imaginary part, never zero
 */
final class _ExactComplex private (val re: _Rational, val im: _Rational) extends _Value:

  /** Returns `Right(this)`: a concrete value needs no further reduction. */
  override def eval(env: Environment): Either[_Expression, _Value] = Right(this)
  override def children: List[_Expression] = List.empty
  override def rebuild(c: List[_Expression]): _Expression = this

  /** Value equality on the exact parts. */
  override def equals(that: Any): Boolean = that match
    case c: _ExactComplex => re == c.re && im == c.im
    case _                => false

  override def hashCode: Int = (re, im).hashCode

  /** Renders at [[Environment.DefaultPrecision]], as [[display]] does; the text re-parses under `exact on`. */
  override def toString: String = display(Environment.DefaultPrecision)

  /** `(-1 + 2i)`, `2i`, `-i`, `(1/2 - (3/4)i)`: each part as [[_Rational.display]] shows it, a fraction or a
   *  decimal coefficient of `i` bracketed so the text reads, and re-parses, as one coefficient.
   *  @param precision decimal places for a part shown as a decimal
   *  @return the text
   */
  def display(precision: Int): String =
    val mag = im.abs
    val imText =
      if mag == _Rational.One then "i"
      else if mag.toBigIntExact.isDefined then s"${mag.display(precision)}i"
      else s"(${mag.display(precision)})i"
    if re.isZero then (if im.signum < 0 then s"-$imText" else imText)
    else s"(${re.display(precision)} ${if im.signum < 0 then "-" else "+"} $imText)"

  /** The grammar's ASCII form, always exact: `(a + b*i)`.  What `:save` writes, re-read under `exact on` as
   *  this same value. */
  def exact: String =
    val term = s"${im.abs.exact}*i"
    if re.isZero then (if im.signum < 0 then s"(-$term)" else s"($term)")
    else s"(${re.exact} ${if im.signum < 0 then "-" else "+"} $term)"
