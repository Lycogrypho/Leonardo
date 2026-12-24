package it.grypho.scala.leonardo
package probability

import core.*
import scalar.{Exp, Ln, Product, Ratio, Sum}


/** A distribution whose parameters are exact rationals (F_0534, Leonardo_Training/L_0144): what
 *  `binomial(10, 1/2)` evaluates to under `exact on`, where [[_Distribution]] holds `Double`s.
 *
 *  **Why a second value and not a symbolic node.**  A random variable is a *name bound to a value*:
 *  `prob(X < 3)` and `expect(2*X + 3, X)` find `X` in the environment, and an [[core.Environment]] binds
 *  only values.  An exact matrix stays the symbolic `_Matrix`, which the REPL stores as a definition and
 *  substitutes as text, so a random variable kept that way would vanish from those two forms.  This is the
 *  owner's option 1, the shape of F_0502's `core._ExactComplex`: a final class with a private constructor and a
 *  validating factory.
 *
 *  **What is exact.**  The binomial, geometric, hypergeometric and uniform answer `pdf`, `cdf`, `prob`,
 *  `quantile`, the mean and the variance as exact rationals.  The poisson and the exponential answer their
 *  closed forms (`λᵏ/k!·exp(−λ)`, `1 − exp(−λx)`), evaluated as the same expression typed at the prompt would
 *  be, so `exp` of a rational is read at the working precision; their moments are rational.  Anything else
 *  (the other families, a decimal argument, a work budget exceeded, a closed form that would cancel away
 *  most of its digits) answers through [[approximate]], the same distribution over `Double`s, exactly as before.
 *
 *  @param kind        the family, one with an exact kernel ([[_ExactDistribution.hasExactKernel]])
 *  @param params      the parameters, in the order the grammar takes them
 *  @param approximate the same distribution over `Double`s, read by every computation without an exact form
 */
final class _ExactDistribution private (val kind: DistKind, val params: Vector[_Rational],
                                        val approximate: _Distribution) extends _Value:
  import _ExactDistribution.{One, Zero, Work, parts, floorOf, ceilOf, keepsDigits}

  /** Returns `Right(this)`: a distribution is already fully reduced. */
  override def eval(env: Environment): Either[_Expression, _Value] = Right(this)
  override def children: List[_Expression] = List.empty
  override def rebuild(c: List[_Expression]): _Expression = this

  /** Whether this family is supported on the integers. */
  def isDiscrete: Boolean = approximate.isDiscrete

  /** The grammar call that rebuilds it under `exact on`: every parameter as its exact fraction. */
  override def toString: String = s"${DistKind.keyword(kind)}(${params.map(_.exact).mkString(", ")})"

  /** Renders as the grammar call, each parameter as a fraction when it is short enough to read.
   *  @param precision decimal places for a parameter shown as a decimal */
  def display(precision: Int): String =
    s"${DistKind.keyword(kind)}(${params.map(_.display(precision)).mkString(", ")})"

  override def equals(that: Any): Boolean = that match
    case d: _ExactDistribution => d.kind == kind && d.params == params
    case _                     => false
  override def hashCode: Int = (kind, params).##

  private def q(i: Int): _Rational = params(i)

  /** The mean `E[X]`, exactly.
   *  @return the mean */
  def mean: Option[_Rational] = kind match
    case DistKind.Binomial       => Some(q(0).multiply(q(1)))
    case DistKind.Geometric      => q(0).reciprocal()
    case DistKind.Hypergeometric => q(2).multiply(q(1)).divide(q(0))
    case DistKind.Uniform        => q(0).add(q(1)).divide(_Rational(2))
    case DistKind.Poisson        => Some(q(0))
    case DistKind.Exponential    => q(0).reciprocal()
    case _                       => None

  /** The variance `Var(X)`, exactly.
   *  @return the variance */
  def variance: Option[_Rational] = kind match
    case DistKind.Binomial       => Some(q(0).multiply(q(1)).multiply(One.subtract(q(1))))
    case DistKind.Geometric      => One.subtract(q(0)).divide(q(0).multiply(q(0)))
    case DistKind.Hypergeometric =>
      val (n, k, draws) = (q(0), q(1), q(2))
      if n <= One then Some(Zero)
      else
        for
          f <- k.divide(n)
          d <- n.subtract(draws).divide(n.subtract(One))
        yield draws.multiply(f).multiply(One.subtract(f)).multiply(d)
    case DistKind.Uniform        => val d = q(1).subtract(q(0)); d.multiply(d).divide(_Rational(12))
    case DistKind.Poisson        => Some(q(0))
    case DistKind.Exponential    => q(0).multiply(q(0)).reciprocal()
    case _                       => None

  /** The density (continuous) or mass (discrete) at `x`, as an expression to evaluate.
   *  @param x   the point
   *  @param env supplies the work budgets
   *  @return the answer, or `None` where there is no exact form within the budgets */
  def pdf(x: _Rational, env: Environment): Option[_Expression] = kind match
    case DistKind.Uniform     => if x < q(0) || x > q(1) then Some(Zero) else q(1).subtract(q(0)).reciprocal()
    case DistKind.Exponential => if x.signum < 0 then Some(Zero) else Some(Product(q(0), expOfMinus(q(0).multiply(x))))
    case _ =>
      // A discrete family has no mass off the integers.
      x.toBigIntExact.fold(Option[_Expression](Zero))(k => discreteMass(Some(k), Some(k), env, Work(env)))

  /** `P(X ≤ x)`, as an expression to evaluate.
   *  @param x   the point
   *  @param env supplies the work budgets
   *  @return the answer, or `None` where there is no exact form within the budgets */
  def cdf(x: _Rational, env: Environment): Option[_Expression] = mass(None, false, Some(x), true, env)

  /** `P(lo ≤ X ≤ hi)`, either end infinite when `None`: the interval form of `prob`.
   *  @param lo  the lower end, included
   *  @param hi  the upper end, included
   *  @param env supplies the work budgets
   *  @return the answer, or `None` where there is no exact form within the budgets */
  def probability(lo: Option[_Rational], hi: Option[_Rational], env: Environment): Option[_Expression] =
    if lo.exists(l => hi.exists(h => l > h)) then Some(Zero) else mass(lo, true, hi, true, env)

  /** The smallest `x` with `P(X ≤ x) ≥ p`, for `p` in `(0, 1)`.  The discrete families search near the
   *  `Double` estimate and confirm the answer exactly; the poisson has no exact cdf to confirm it with.
   *  @param p   the probability
   *  @param env supplies the work budgets and the working precision
   *  @return the answer, or `None` outside `(0, 1)` or where there is no exact form */
  def quantile(p: _Rational, env: Environment): Option[_Expression] =
    if p.signum <= 0 || p >= One then None
    else kind match
      case DistKind.Uniform => Some(q(0).add(p.multiply(q(1).subtract(q(0)))))
      // -ln(1 - p)/λ, written ln(1/(1 - p))/λ; a tiny p is left to the Double view, whose cdf is expm1-based.
      case DistKind.Exponential =>
        if !keepsDigits(p.toDouble, env) then None
        else One.subtract(p).reciprocal().map(r => Ratio(Ln(r), q(0)))
      case DistKind.Binomial | DistKind.Geometric | DistKind.Hypergeometric =>
        val lowest = supportLow
        val work   = Work(env)   // one budget for the whole search (F_0537)
        def atMost(k: BigInt): Option[_Rational] = rationalMass(lowest, Some(k), env, work)
        quantileOf(approximate, p.toDouble).flatMap { k0 =>
          @annotation.tailrec
          def up(k: BigInt): Option[BigInt] = atMost(k) match
            case Some(c) if c < p => up(k + 1)
            case Some(_)          => Some(k)
            case None             => None
          @annotation.tailrec
          def down(k: BigInt): Option[BigInt] =
            if k <= lowest then Some(k)
            else atMost(k - 1) match
              case Some(c) if c >= p => down(k - 1)
              case Some(_)           => Some(k)
              case None              => None
          up(BigInt(math.max(k0, lowest.toDouble).toLong)).flatMap(down).map(k => _Rational(k))
        }
      case _ => None

  /** The probability of the event `lo ⋚ X ⋚ hi`, an end infinite when `None`, each end included or not.
   *  What the predicate form `prob(X < 3)` reads.
   *  @return the answer, or `None` where there is no exact form within the budgets */
  private[probability] def mass(lo: Option[_Rational], loIncl: Boolean, hi: Option[_Rational], hiIncl: Boolean,
                                env: Environment): Option[_Expression] = kind match
    case DistKind.Uniform =>
      val (a, b) = (q(0), q(1))
      val l = lo.filter(_ > a).getOrElse(a)
      val h = hi.filter(_ < b).getOrElse(b)
      if h <= l then Some(Zero) else h.subtract(l).divide(b.subtract(a))
    case DistKind.Exponential =>
      val rate = q(0)
      val l    = lo.filter(_.signum > 0).getOrElse(Zero)
      hi match
        case None                => Some(expOfMinus(rate.multiply(l)))
        case Some(h) if h <= l   => Some(Zero)
        // e^(−λl) − e^(−λh) = e^(−λl)·(1 − e^(−λ(h−l))): it keeps half the working digits only while λ(h − l)
        // is not tiny, past which the Double view's expm1 answers instead.
        case Some(h) =>
          if !keepsDigits(-math.expm1(-rate.multiply(h.subtract(l)).toDouble), env) then None
          else Some(Sum(expOfMinus(rate.multiply(l)), Product(_Rational(-1), expOfMinus(rate.multiply(h)))))
    case _ =>
      val a = lo.map(l => if loIncl then ceilOf(l) else floorOf(l) + 1)
      val b = hi.map(h => if hiIncl then floorOf(h) else ceilOf(h) - 1)
      discreteMass(a, b, env, Work(env))

  /** The first point of a discrete support. */
  private def supportLow: BigInt = kind match
    case DistKind.Geometric      => BigInt(1)
    case DistKind.Hypergeometric => (q(2).subtract(q(0).subtract(q(1)))).toBigIntExact.getOrElse(BigInt(0)).max(BigInt(0))
    case _                       => BigInt(0)

  /** The last point of a discrete support, `None` when it is unbounded. */
  private def supportHigh: Option[BigInt] = kind match
    case DistKind.Binomial       => q(0).toBigIntExact
    case DistKind.Hypergeometric => for d <- q(2).toBigIntExact; k <- q(1).toBigIntExact yield d.min(k)
    case _                       => None

  /** `P(a ≤ X ≤ b)` over the integers for a discrete family, an end `None` when unbounded. */
  private def discreteMass(a: Option[BigInt], b: Option[BigInt], env: Environment, w: Work): Option[_Expression] =
    if kind == DistKind.Poisson then poissonMass(a.getOrElse(BigInt(0)).max(BigInt(0)), b, env, w)
    else rationalMass(a.getOrElse(supportLow), b, env, w)

  /** `P(a ≤ X ≤ b)` for the binomial, the geometric and the hypergeometric, an exact rational. */
  private def rationalMass(a: BigInt, b: Option[BigInt], env: Environment, w: Work): Option[_Rational] =
    val lo = a.max(supportLow)
    val hi = (b, supportHigh) match
      case (Some(x), Some(y)) => Some(x.min(y))
      case (x, y)             => x.orElse(y)
    if hi.exists(_ < lo) then Some(Zero)
    else kind match
      case DistKind.Binomial       => hi.flatMap(h => binomialSum(lo, h, env, w))
      case DistKind.Hypergeometric => hi.flatMap(h => hyperSum(lo, h, env, w))
      case DistKind.Geometric      => geometricMass(lo, hi, env, w)
      case _                       => None

  /** `Σ C(n,k)·aᵏ·cⁿ⁻ᵏ / bⁿ` for `p = a/b`, `c = b − a`, over `lo ≤ k ≤ hi`: integer terms, one division. */
  private def binomialSum(lo: BigInt, hi: BigInt, env: Environment, w: Work): Option[_Rational] =
    val (a, b) = parts(q(1))
    q(0).toBigIntExact
      .filter(n => n <= BigInt(env.limits(Limit.MaxExactFactorial)) &&
                   BigInt(b.bitLength) * n <= BigInt(env.limits(Limit.MaxExactPowerBits)))
      .flatMap { n =>
        if a.signum == 0 then Some(if lo.signum <= 0 && hi.signum >= 0 then One else Zero)
        else if a == b then Some(if lo <= n && n <= hi then One else Zero)
        else
          val c = b - a
          for
            coeff <- w.choose(n, lo)
            aPow  <- w.power(a, lo)
            cPow  <- w.power(c, n - lo)
            first <- w.times(coeff, aPow).flatMap(w.times(_, cPow))
            // C(n,k+1)·aᵏ⁺¹·cⁿ⁻ᵏ⁻¹ = C(n,k)·aᵏ·cⁿ⁻ᵏ · (n − k)·a / ((k + 1)·c), an exact division
            sum   <- w.series(first, lo, hi, k => ((n - k) * a, (k + 1) * c))
            den   <- w.power(b, n)
            r     <- w.reduced(sum, den)
          yield r
      }

  /** `Σ C(K,k)·C(N−K, n−k) / C(N, n)` over `lo ≤ k ≤ hi`, inside the support. */
  private def hyperSum(lo: BigInt, hi: BigInt, env: Environment, w: Work): Option[_Rational] =
    (q(0).toBigIntExact, q(1).toBigIntExact, q(2).toBigIntExact) match
      case (Some(bigN), Some(bigK), Some(draws)) if bigN <= BigInt(env.limits(Limit.MaxExactFactorial)) =>
        val m = bigN - bigK
        for
          c1    <- w.choose(bigK, lo)
          c2    <- w.choose(m, draws - lo)
          first <- w.times(c1, c2)
          // the term at k + 1 from the term at k: (K − k)·(n − k) / ((k + 1)·(N − K − n + k + 1)), an exact division
          sum   <- w.series(first, lo, hi, k => ((bigK - k) * (draws - k), (k + 1) * (m - draws + k + 1)))
          den   <- w.choose(bigN, draws)
          r     <- w.reduced(sum, den)
        yield r
      case _ => None

  /** `(1 − p)^(a−1) − (1 − p)^b`, the second term absent when `b` is unbounded; `a ≥ 1`.  With `1 − p = f/g` in
   *  lowest terms, the integer form `(f^(a−1)·g^(b−a+1) − fᵇ) / gᵇ`, each power charged before it is computed. */
  private def geometricMass(a: BigInt, b: Option[BigInt], env: Environment, w: Work): Option[_Rational] =
    val (f, g) = parts(One.subtract(q(0)))
    b match
      case None =>
        for
          num <- w.power(f, a - 1)
          den <- w.power(g, a - 1)
          r   <- w.reduced(num, den)
        yield r
      case Some(h) =>
        for
          fa   <- w.power(f, a - 1)
          gh   <- w.power(g, h - a + 1)
          lead <- w.times(fa, gh)
          fh   <- w.power(f, h)
          den  <- w.power(g, h)
          r    <- w.reduced(lead - fh, den)
        yield r

  /** `(Σ λᵏ/k!)·exp(−λ)` over `a ≤ k ≤ b`; `1 − (Σ_{k<a} λᵏ/k!)·exp(−λ)` when `b` is unbounded, as long as
   *  the tail keeps half the working digits. */
  private def poissonMass(a: BigInt, b: Option[BigInt], env: Environment, w: Work): Option[_Expression] =
    val rate = q(0)
    val cap  = BigInt(env.limits(Limit.MaxExactFactorial))
    b match
      case Some(h) if h < a   => Some(Zero)
      case Some(h) if h > cap => None
      case Some(h)            => poissonSeries(a, h, w).map(s => Product(s, expOfMinus(rate)))
      case None if a <= 0     => Some(One)
      case None if a > cap    => None
      case None =>
        val tail = approximate.survival((a - 1).toDouble).getOrElse(0.0)
        if !keepsDigits(tail, env) then None
        else poissonSeries(BigInt(0), a - 1, w).map(s => Sum(One, Product(s.negate, expOfMinus(rate))))

  /** `Σ λᵏ/k!` over `a ≤ k ≤ h` for `λ = p/d` (F_0537): the integer terms `uₖ = pᵏ·d^(h−k)·h!/k!` over the one
   *  denominator `dʰ·h!`, each from the last by `uₖ₊₁ = uₖ·p / (d·(k + 1))`, an exact division, and one lowest
   *  terms at the end.  Summed as fractions, each step reduced a denominator growing like `dᵏ·k!`. */
  private def poissonSeries(a: BigInt, h: BigInt, w: Work): Option[_Rational] =
    val (p, d) = parts(q(0))
    for
      fall  <- w.product(a + 1, h)   // h!/a!
      low   <- w.product(BigInt(1), a)
      pa    <- w.power(p, a)
      dh    <- w.power(d, h - a)
      first <- w.times(pa, dh).flatMap(w.times(_, fall))
      sum   <- w.series(first, a, h, k => (p, d * (k + 1)))
      dPow  <- w.power(d, h)
      den   <- w.times(dPow, low).flatMap(w.times(_, fall))
      r     <- w.reduced(sum, den)
    yield r

  /** `exp(−t)`, or an exact `1` at `t = 0`. */
  private def expOfMinus(t: _Rational): _Expression = if t.isZero then One else Exp(t.negate)


/** Companion for [[_ExactDistribution]]: the validating factory and the readers' helpers. */
object _ExactDistribution:

  private val Zero: _Rational = _Rational.Zero
  private val One: _Rational  = _Rational.One

  /** Whether a family has exact kernels: the binomial, geometric, hypergeometric, uniform, poisson and
   *  exponential.  The others have no closed form to keep exact, and stay [[_Distribution]]s.
   *  @param kind the family
   *  @return true when an exact distribution of it can be built */
  def hasExactKernel(kind: DistKind): Boolean = kind match
    case DistKind.Binomial | DistKind.Geometric | DistKind.Hypergeometric | DistKind.Uniform |
         DistKind.Poisson | DistKind.Exponential => true
    case _ => false

  /** Builds an exact distribution, or `None` when the family has no exact kernel or a parameter is outside its
   *  domain.  The domain is checked exactly, and again by [[_Distribution.of]] on the `Double` reading, so the
   *  two never disagree about which distributions exist.
   *
   *  @param kind   the family
   *  @param params the parameters, whose number must match the family's arity
   *  @return the distribution, or `None` */
  def of(kind: DistKind, params: Vector[_Rational]): Option[_ExactDistribution] =
    if !hasExactKernel(kind) || params.length != DistKind.arity(kind) then None
    else
      val whole = params.map(_.toBigIntExact)
      val ok = kind match
        case DistKind.Binomial       => whole(0).exists(_ >= 0) && params(1).signum >= 0 && params(1) <= One
        case DistKind.Geometric      => params(0).signum > 0 && params(0) <= One
        case DistKind.Hypergeometric =>
          whole.forall(_.isDefined) && {
            val (n, k, d) = (whole(0).get, whole(1).get, whole(2).get)
            n >= 1 && k >= 0 && k <= n && d >= 0 && d <= n
          }
        case DistKind.Uniform        => params(1) > params(0)
        case _                       => params(0).signum > 0   // the poisson and the exponential
      if !ok then None
      else _Distribution.of(kind, params.map(_.toDouble)).map(d => new _ExactDistribution(kind, params, d))

  /** The `Double` distribution a value is: itself, or an exact distribution's [[approximate]].  What every
   *  computation without an exact form reads, so an exact distribution answers wherever one over `Double`s did.
   *  @param v the value
   *  @return the distribution, or `None` when `v` is not one */
  private[leonardo] def doubleView(v: Any): Option[_Distribution] = v match
    case d: _Distribution      => Some(d)
    case d: _ExactDistribution => Some(d.approximate)
    case _                     => None

  /** Whether a value is a distribution, exact or not: what makes a bound name a random variable.
   *  @param v the value
   *  @return true for either kind */
  private[leonardo] def isDistribution(v: Any): Boolean = doubleView(v).isDefined

  /** The reduced numerator and the positive denominator. */
  private def parts(r: _Rational): (BigInt, BigInt) =
    val g      = r.num.gcd(r.den)
    val (n, d) = (r.num / g, r.den / g)
    if d.signum < 0 then (-n, -d) else (n, d)

  /** The largest integer at most `x`. */
  private def floorOf(x: _Rational): BigInt =
    val (n, d)   = parts(x)
    val (qt, rm) = n /% d
    if rm.signum < 0 then qt - 1 else qt

  /** The smallest integer at least `x`. */
  private def ceilOf(x: _Rational): BigInt = -floorOf(x.negate)

  /** The work one query has done against [[Limit.MaxExactDistributionWork]] (F_0537), in 64-bit-word operations:
   *  a step of a kernel's sum is charged the words of the integers it updates, a power its size times the
   *  squarings, and a lowest terms the product of the words of the two parts.  Every method answers `None`, or
   *  `false`, once the total passes the cap, so the query falls back to the `Double` view. */
  private final class Work(cap: Long):
    private var spent = 0L

    private def charge(words: Long): Boolean =
      spent = if words > cap - spent then cap + 1 else spent + words
      spent <= cap

    private def words(x: BigInt): Long = x.bitLength / 64 + 1

    /** One step over the given integers. */
    def steps(xs: BigInt*): Boolean = charge(xs.foldLeft(0L)(_ + words(_)))

    /** The lowest terms of `n/d`, a gcd quadratic in their size, weighted by [[Work.GcdWeight]]. */
    def lowestTerms(n: BigInt, d: BigInt): Boolean =
      val (a, b) = (words(n), words(d))
      charge(if a > cap / b / Work.GcdWeight then cap + 1 else a * b * Work.GcdWeight)

    /** `x·y`, charged the product of their words. */
    def times(x: BigInt, y: BigInt): Option[BigInt] =
      val (a, b) = (words(x), words(y))
      Option.when(charge(if a > cap / b then cap + 1 else a * b))(x * y)

    /** `Σ tₖ` over `lo ≤ k ≤ hi`, each term from the last by `tₖ₊₁ = tₖ·m / d`, `(m, d) = ratio(k)`, a division
     *  the caller knows is exact.  A step is charged the words of `tₖ` times those of `m` and `d`, and the sum's. */
    def series(first: BigInt, lo: BigInt, hi: BigInt, ratio: BigInt => (BigInt, BigInt)): Option[BigInt] =
      var t   = first
      var sum = BigInt(0)
      var k   = lo
      var ok  = true
      while ok && k <= hi do
        sum += t
        if k < hi then
          val (m, d) = ratio(k)
          ok = charge(words(t) * (words(m) + words(d)) + words(sum))
          if ok then t = t * m / d
        k += 1
      Option.when(ok)(sum)

    /** A power whose base has `baseBits` bits, raised to `k`, charged before it is computed. */
    def powerOf(baseBits: Long, k: BigInt): Boolean =
      k.signum <= 0 || {
        val size = BigInt(baseBits) * k / 64 + 1
        size <= BigInt(cap) && charge((size * (k.bitLength + 1)).min(BigInt(cap) + 1).toLong)
      }

    /** `xᵏ`, `1` for `k ≤ 0`. */
    def power(x: BigInt, k: BigInt): Option[BigInt] =
      if k.signum <= 0 then Some(BigInt(1))
      else Option.when(k.isValidInt && powerOf(x.bitLength.toLong, k))(x.pow(k.toInt))

    /** `∏ j` over `from ≤ j ≤ to`, `1` when empty. */
    def product(from: BigInt, to: BigInt): Option[BigInt] =
      var acc = BigInt(1)
      var j   = from
      var ok  = true
      while ok && j <= to do
        acc *= j
        ok = steps(acc)
        j += 1
      Option.when(ok)(acc)

    /** `C(n, k)`, `0` outside `0 ≤ k ≤ n`. */
    def choose(n: BigInt, k: BigInt): Option[BigInt] =
      if k < 0 || k > n then Some(BigInt(0))
      else
        val j   = k.min(n - k)
        var acc = BigInt(1)
        var i   = BigInt(1)
        var ok  = true
        while ok && i <= j do
          acc = acc * (n - j + i) / i
          ok = steps(acc)
          i += 1
        Option.when(ok)(acc)

    /** `n/d` in lowest terms, charged for them. */
    def reduced(n: BigInt, d: BigInt): Option[_Rational] =
      if lowestTerms(n, d) then _Rational.of(n, d, GcdPolicy.Eager) else None

  private object Work:
    /** What one word product of a gcd costs against a word of a series step: measured on Node, where `BigInteger`
     *  is emulated, a 200k-bit lowest terms took about 1.2 µs per word product and a series step 0.1 µs per word. */
    val GcdWeight: Long = 12

    /** A fresh budget for one query. */
    def apply(env: Environment): Work = new Work(env.limits(Limit.MaxExactDistributionWork))

  /** Whether a closed form whose value is `ratio` times the larger of the two terms it subtracts keeps at least
   *  half the working digits, the share F_0534 asks of a difference evaluated at the working precision.  A ratio
   *  is scale-free, so this is no units bug.  Past it the `Double` view, whose kernels never subtract (`expm1`,
   *  the survival functions), answers instead.
   *  @param ratio the result over its larger term, in `[0, 1]`
   *  @param env   supplies the working precision
   *  @return true when the closed form is kept */
  private def keepsDigits(ratio: Double, env: Environment): Boolean =
    ratio >= math.pow(10.0, -env.workingPrecision / 2.0)
