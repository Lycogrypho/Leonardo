package it.grypho.scala.leonardo
package control

import core.*
import scalar.*


// First-order-plus-dead-time models: identification from a step test and the discrete model
// (F_0399, AIACE L_0119; the fuzzy requirements' F2-05, first half).  Library-only.

/** How [[fopdtFit]] reads the model off a step response (F_0399, X-05: always named). */
enum FopdtMethod:
  /** The times the response crosses 35.3 % and 85.3 % of its change, with Sundaresan–Krishnaswamy's
   *  constants **unrounded** (Decision A): `τ = (t₂ − t₁)/ln(0.647/0.147)`, `θ = t₁ − τ·ln(1/0.647)`,
   *  exact for a true FOPDT.  The printed `0.67` and `1.3`/`0.29` are their rounded forms and put `θ`
   *  6 % high on `(2, 5, 1)`.  `K` is read off the final value, so it is the static gain exactly. */
  case TwoPoint
  /** Least squares on the whole response through `optimize.curveFit`, `θ` continuous, started from
   *  the two-point reading and certified by the fit itself.  `K` is fitted with the curve, so on a
   *  plant that is no FOPDT it trades a little gain for shape (`1.0029` on `1/(s + 1)³`). */
  case Lsq

/** A first-order-plus-dead-time model `K·e^(−θ·s)/(τ·s + 1)` (F_0399).
 *  @param k     the static gain, output change per input change
 *  @param tau   the time constant, positive
 *  @param theta the dead time, `≥ 0` */
final case class Fopdt(k: Double, tau: Double, theta: Double)

/** Why an FOPDT call declined (F_0399). */
enum FopdtFailure:
  /** The arguments are malformed; `detail` says how. */
  case InvalidInput(detail: String)
  /** The input record is not one step; `detail` says why. */
  case NotAStep(detail: String)
  /** The response does not change: no gain can be read. */
  case NoResponse
  /** The response has not settled: over the last tenth of the record it still moves by `spread`, a
   *  fraction of its whole change above 2 %, so its final value, and the gain, are not known. */
  case NotSettled(spread: Double)
  /** The response crosses `level` (a fraction of its change) more than once, so the time it
   *  reaches it is not defined: an oscillating or noisy response. */
  case NotMonotone(level: Double)
  /** The fitted dead time `theta` is negative: no FOPDT describes the response (F2-05). */
  case NegativeDeadTime(theta: Double)
  /** The least-squares fit declined, or gave a time constant that is not positive; `reason` says why. */
  case Fit(reason: String)

/** The zero-order-hold discretisation of an FOPDT (F_0399): `dlsim`'s four matrices and the transfer
 *  function in `z`, with the dead time split as `θ = (delay + fraction)·Ts`.
 *
 *  @param a        the state matrix: the plant's output and `delay + 1` past inputs
 *  @param b        the input matrix
 *  @param c        the output matrix, reading the plant's output
 *  @param d        the feedthrough, zero
 *  @param transfer `K·((1 − c)·z + (c − a))/(z^(delay+1)·(z − a))` with `a = e^(−Ts/τ)`, `c = a^(1−fraction)`
 *  @param delay    the whole samples of the dead time
 *  @param fraction the fractional part, in `[0, 1)` */
final case class FopdtDiscrete(a: _MatrixValue, b: _MatrixValue, c: _MatrixValue, d: _MatrixValue,
                               transfer: _Expression, delay: Int, fraction: Double)

/** The fraction of the change the two-point method reads at first (F_0399). */
private val FopdtLow  = 0.353
/** The fraction of the change the two-point method reads at second (F_0399). */
private val FopdtHigh = 0.853

/** Fits an FOPDT to a step test (F_0399, F2-05) at the default precision.  [[fopdtFit]] with a default
 *  environment.
 *
 *  @param t      the sample times, strictly increasing
 *  @param y      the response at those times
 *  @param u      the input at those times: one step
 *  @param method the method, named
 *  @return the model, or why not */
def fopdtFit(t: Vector[Double], y: Vector[Double], u: Vector[Double], method: FopdtMethod): Either[FopdtFailure, Fopdt] =
  fopdtFit(t, y, u, method, new Environment())

/** Fits an FOPDT to a step test (F_0399, F2-05).
 *
 *  `u` is the input record: it must hold two levels, the step at the first sample of the second, at
 *  `tⱼ`; the response before it is its baseline and its last sample its final value.  Declines a
 *  record that is not one step, a response with no change, one that has not settled (the last tenth
 *  of the record moving by more than 2 % of the change), a response crossing a reading level more
 *  than once, and a negative dead time.  **The two-point times are interpolated between samples**, so
 *  `TwoPoint` is exact to the sampling; a dead time within half a sample below zero reads as `0`, the
 *  sampling not resolving it.  `Lsq` minimises over the whole response, certified by `curveFit` at
 *  the environment's precision.
 *
 *  @param t      the sample times, strictly increasing
 *  @param y      the response at those times
 *  @param u      the input at those times: one step
 *  @param method the method, named
 *  @param env    the precision `Lsq`'s certificate reads
 *  @return the model, or why not */
def fopdtFit(t: Vector[Double], y: Vector[Double], u: Vector[Double], method: FopdtMethod,
             env: Environment): Either[FopdtFailure, Fopdt] =
  stepRecord(t, y, u).flatMap { s =>
    method match
      case FopdtMethod.TwoPoint => twoPoint(s)
      case FopdtMethod.Lsq      => fopdtLsq(s, twoPoint(s).toOption, env)
  }

/** A step response read off a record: the times since the step, the response per unit of input
 *  change from its baseline, and the gain. */
private[control] final case class StepRecord(times: Vector[Double], z: Vector[Double], gain: Double)

/** Reads the step out of a record (F_0399): its time, the baseline, the final value and the gain. */
private[control] def stepRecord(t: Vector[Double], y: Vector[Double], u: Vector[Double]): Either[FopdtFailure, StepRecord] =
  import FopdtFailure.*
  if t.size != y.size || t.size != u.size then Left(InvalidInput(s"t, y and u must have one sample each (${t.size}, ${y.size}, ${u.size})"))
  else if t.size < 4 then Left(InvalidInput("the record must hold at least four samples"))
  else if !(t ++ y ++ u).forall(_.isFinite) then Left(InvalidInput("every time and sample must be finite"))
  else if t.indices.drop(1).exists(k => !(t(k) > t(k - 1))) then Left(InvalidInput("the times must be strictly increasing"))
  else
    val tolU = 1e-9 * u.map(math.abs).max
    u.indexWhere(v => math.abs(v - u.head) > tolU) match
      case -1 => Left(NotAStep("the input does not change"))
      case j =>
        if u.drop(j).exists(v => math.abs(v - u(j)) > tolU) then Left(NotAStep("the input changes more than once"))
        else
          val du     = u(j) - u.head
          val y0     = y.take(j + 1).sum / (j + 1)
          val post   = (j until t.size).toVector
          val yEnd   = y.last
          val change = yEnd - y0
          if math.abs(change) <= 1e-9 * math.max(math.abs(y0), math.abs(yEnd)) || change == 0 then Left(NoResponse)
          else
            val tail   = post.filter(k => t(k) >= t.last - (t.last - t(j)) / 10)
            val window = if tail.size >= 2 then tail else post.takeRight(2)
            val spread = (window.map(y).max - window.map(y).min) / math.abs(change)
            if spread > 0.02 then Left(NotSettled(spread))
            else Right(StepRecord(post.map(k => t(k) - t(j)), post.map(k => (y(k) - y0) / du), change / du))

/** The first time the normalised response `f` reaches `level`, interpolated, or why not. */
private def crossing(times: Vector[Double], f: Vector[Double], level: Double): Either[FopdtFailure, Double] =
  f.indexWhere(_ >= level) match
    case -1 => Left(FopdtFailure.NotMonotone(level))
    case i if f.drop(i).exists(_ < level) => Left(FopdtFailure.NotMonotone(level))
    case 0  => Right(times(0))
    case i  => Right(times(i - 1) + (level - f(i - 1)) / (f(i) - f(i - 1)) * (times(i) - times(i - 1)))

/** The two-point reading (Decision A: the unrounded constants). */
private def twoPoint(s: StepRecord): Either[FopdtFailure, Fopdt] =
  val f = s.z.map(_ / s.gain)
  for
    t1 <- crossing(s.times, f, FopdtLow)
    t2 <- crossing(s.times, f, FopdtHigh)
    tau   = (t2 - t1) / math.log((1 - FopdtLow) / (1 - FopdtHigh))
    theta = t1 - tau * math.log(1 / (1 - FopdtLow))
    model <- deadTimeChecked(Fopdt(s.gain, tau, theta), halfSample(s.times, t1))
  yield model

/** Half the sampling interval around time `t1`: how far below zero a dead time is not resolved. */
private def halfSample(times: Vector[Double], at: Double): Double =
  val i = math.max(1, times.indexWhere(_ >= at))
  (times(math.min(i, times.size - 1)) - times(i - 1)) / 2

/** The model, a dead time within `slack` below zero read as `0`, or the decline (F2-05). */
private def deadTimeChecked(m: Fopdt, slack: Double): Either[FopdtFailure, Fopdt] =
  if !(m.tau > 0) || !m.tau.isFinite then Left(FopdtFailure.Fit(s"the time constant is not positive: ${_Number.render(m.tau)}"))
  else if m.theta >= 0 then Right(m)
  else if m.theta >= -slack then Right(m.copy(theta = 0.0))
  else Left(FopdtFailure.NegativeDeadTime(m.theta))

/** Least squares on the whole response, from the two-point reading or a rough start. */
private def fopdtLsq(s: StepRecord, start: Option[Fopdt], env: Environment): Either[FopdtFailure, Fopdt] =
  val (tv, kv, tauv, thv) = (_Variable("t"), _Variable("K"), _Variable("tau"), _Variable("theta"))
  val p0 = start.getOrElse(Fopdt(s.gain, math.max(s.times.last / 5, s.times(1)), 0.0))
  // From the first sample after the step: at the step's own sample `max(t - theta, 0)` has its kink at
  // theta = 0, so a plant with no dead time put the optimum on it and the certificate could not hold.
  optimize.curveFit(fopdtModel(kv, tauv, thv, tv), tv, s.times.tail, s.z.tail, Vector(kv, tauv, thv),
                    Vector(p0.k, p0.tau, p0.theta), None, env) match
    case Left(why) => Left(FopdtFailure.Fit(why.toString))
    case Right(fit) =>
      fit.p match
        case Vector(k, tau, theta) => deadTimeChecked(Fopdt(k, tau, theta), halfSample(s.times, 0.0))
        case other                 => Left(FopdtFailure.Fit(s"the fit returned ${other.size} parameters"))

/** `K·(1 − e^(−max(t − θ, 0)/τ))`: the FOPDT's unit step response as an expression. */
private[control] def fopdtModel(k: _Expression, tau: _Expression, theta: _Expression, t: _Expression): _Expression =
  val lag = _Join(Extreme.Max, List(Sum(t, Product(_Number(-1), theta)), _Number(0)))
  Product(k, Sum(_Number(1), Product(_Number(-1), Exp(Ratio(Product(_Number(-1), lag), tau)))))

/** A second-order-plus-dead-time model `K·e^(−θ·s)/((τ₁·s + 1)(τ₂·s + 1))` (F_0400), overdamped,
 *  `τ₁ ≥ τ₂`.
 *  @param k     the static gain
 *  @param tau1  the dominant time constant, positive
 *  @param tau2  the second time constant, positive and at most `tau1`
 *  @param theta the dead time, `≥ 0` */
final case class Sopdt(k: Double, tau1: Double, tau2: Double, theta: Double)

/** The least split `q` of the SOPDT fit's poles: `q = 0` is a critically damped plant, at which the
 *  form's `sinh(q·m·L)/q` is `0/0`; at `10⁻⁹` it is that plant to rounding. */
private val SopdtMinSplit = 1e-9
/** The largest split `q`: at `q = 1` the slow pole is at the origin and `τ₁` infinite. */
private val SopdtMaxSplit = 1 - 1e-6

/** Fits an overdamped SOPDT to a step test (F_0400, the owner's Decision A of 2026-12-04, option 3) at the
 *  default precision.  [[sopdtFit]] with a default environment.
 *
 *  @param t the sample times, strictly increasing
 *  @param y the response at those times
 *  @param u the input at those times: one step
 *  @return the model, or why not */
def sopdtFit(t: Vector[Double], y: Vector[Double], u: Vector[Double]): Either[FopdtFailure, Sopdt] =
  sopdtFit(t, y, u, new Environment())

/** Fits an overdamped SOPDT to a step test (F_0400).
 *
 *  The record is read as [[fopdtFit]] reads it, with the same declines.  Least squares by
 *  `optimize.curveFit` on `K·(1 − e^(−m·L)·(cosh(q·m·L) + sinh(q·m·L)/q))`, `L = max(t − θ, 0)`, where
 *  `m` is the mean of the poles `1/τ₁`, `1/τ₂` and `q` their half-difference over `m`, started from the
 *  two-point FOPDT and certified by the fit.  **That form, not the textbook
 *  `(τ₁·e^(−L/τ₁) − τ₂·e^(−L/τ₂))/(τ₁ − τ₂)`, because the textbook one cancels as the time constants
 *  meet** and is `0/0` at a critically damped plant, where the fit stalled; this one is even in `q` and
 *  loses nothing as `q → 0` (`q` held to `[10⁻⁹, 1 − 10⁻⁶]`).  **Being even in `q`, the cost has a zero
 *  derivative in `q` at critical damping**, so the critically damped model `K·(1 − e^(−m·L)·(1 + m·L))` is
 *  fitted too, and an optimum of it is a stationary point of the whole problem; the answer is the
 *  certified fit of the two with the smaller residual.  It matters: the best SOPDT of `1/(s+1)³` is
 *  critically damped, a flat valley the general fit stalls in.  An underdamped response is not this
 *  model and is not fitted by it.
 *
 *  @param t   the sample times, strictly increasing
 *  @param y   the response at those times
 *  @param u   the input at those times: one step
 *  @param env the precision the fit's certificate reads
 *  @return the model, or why not */
def sopdtFit(t: Vector[Double], y: Vector[Double], u: Vector[Double], env: Environment): Either[FopdtFailure, Sopdt] =
  stepRecord(t, y, u).flatMap { s =>
    val (tv, kv, mv, qv, thv) = (_Variable("t"), _Variable("K"), _Variable("m"), _Variable("q"), _Variable("theta"))
    val start = twoPoint(s).getOrElse(Fopdt(s.gain, math.max(s.times.last / 5, s.times(1)), 0.0))
    val inf   = Double.PositiveInfinity
    val mMin  = 1e-9 / s.times.last
    // From the first sample after the step, as in `fopdtLsq`: the step's own sample puts a kink at theta = 0.
    def fit(model: _Expression, params: Vector[_Variable], p0: Vector[Double], lo: Vector[Double], hi: Vector[Double]) =
      optimize.curveFit(model, tv, s.times.tail, s.z.tail, params, p0, Some((lo, hi)), env)
    // The general model, from poles at 1/(0.7 tau) and 1/(0.3 tau): their mean and relative half-difference 0.4.
    val general = fit(sopdtModel(kv, mv, qv, thv, tv), Vector(kv, mv, qv, thv),
                      Vector(start.k, (1 / (0.7 * start.tau) + 1 / (0.3 * start.tau)) / 2, 0.4, start.theta),
                      Vector(-inf, mMin, SopdtMinSplit, -inf), Vector(inf, inf, SopdtMaxSplit, inf))
      .map(r => (r.residualNorm, r.p match { case Vector(k, m, q, th) => (k, m, q, th); case _ => (0.0, 0.0, 0.0, 0.0) }))
    // The critically damped model, q = 0.  The cost is even in q, so its derivative in q vanishes there and
    // an optimum of this sub-model is a stationary point of the whole problem: a certified answer for it,
    // where the general fit stalls in the valley that a best fit at critical damping lies in.
    val critical = fit(criticalModel(kv, mv, thv, tv), Vector(kv, mv, thv),
                       Vector(start.k, 1 / (0.5 * start.tau), start.theta), Vector(-inf, mMin, -inf), Vector(inf, inf, inf))
      .map(r => (r.residualNorm, r.p match { case Vector(k, m, th) => (k, m, 0.0, th); case _ => (0.0, 0.0, 0.0, 0.0) }))
    val best = (general, critical) match
      case (Right(g), Right(c)) => Right(if c._1 <= g._1 then c else g)
      case (Right(g), Left(_))  => Right(g)
      case (Left(_), Right(c))  => Right(c)
      case (Left(why), Left(_)) => Left(FopdtFailure.Fit(why.toString))
    best.flatMap { case (_, (k, m, q, theta)) =>
      val (tau1, tau2) = (1 / (m * (1 - q)), 1 / (m * (1 + q)))
      deadTimeChecked(Fopdt(k, tau1, theta), halfSample(s.times, 0.0)).map(f => Sopdt(f.k, tau1, tau2, f.theta))
    }
  }

/** `K·(1 − e^(−m·L)·(1 + m·L))`, `L = max(t − θ, 0)`: the critically damped SOPDT's unit step response,
 *  [[sopdtModel]] at `q = 0`. */
private def criticalModel(k: _Expression, m: _Expression, theta: _Expression, t: _Expression): _Expression =
  val mL = Product(m, _Join(Extreme.Max, List(Sum(t, Product(_Number(-1), theta)), _Number(0))))
  Product(k, Sum(_Number(1), Product(_Number(-1), Product(Exp(Product(_Number(-1), mL)), Sum(_Number(1), mL)))))

/** `K·(1 − e^(−m·L)·(cosh(q·m·L) + sinh(q·m·L)/q))`, `L = max(t − θ, 0)`: the SOPDT's unit step
 *  response in the poles' mean `m` and relative half-difference `q`, free of cancellation as `q → 0`. */
private def sopdtModel(k: _Expression, m: _Expression, q: _Expression, theta: _Expression, t: _Expression): _Expression =
  val lag   = _Join(Extreme.Max, List(Sum(t, Product(_Number(-1), theta)), _Number(0)))
  val mL    = Product(m, lag)
  val split = Product(q, mL)
  val shape = Product(Exp(Product(_Number(-1), mL)), Sum(Cosh(split), Ratio(Sinh(split), q)))
  Product(k, Sum(_Number(1), Product(_Number(-1), shape)))

/** Whether `m` is an overdamped SOPDT: finite gain, `τ₁ ≥ τ₂ > 0`, non-negative dead time. */
private[control] def checkedSopdt(m: Sopdt): Either[FopdtFailure, Sopdt] =
  if !m.k.isFinite then Left(FopdtFailure.InvalidInput("the gain K must be finite"))
  else if !(m.tau2 > 0) || !(m.tau1 >= m.tau2) || !m.tau1.isFinite then
    Left(FopdtFailure.InvalidInput("the time constants must be finite with tau1 >= tau2 > 0"))
  else if !(m.theta >= 0) || !m.theta.isFinite then Left(FopdtFailure.InvalidInput("the dead time theta must be non-negative and finite"))
  else Right(m)

/** The FOPDT's response to a unit step at time 0 (F_0399): `K·(1 − e^(−(t − θ)/τ))` from `t = θ`, `0`
 *  before.
 *  @param m     the model
 *  @param times the times
 *  @return the response at each time, or why not */
def fopdtStep(m: Fopdt, times: Vector[Double]): Either[FopdtFailure, Vector[Double]] =
  checkedModel(m).map(_ => times.map(t => if t > m.theta then m.k * (1 - math.exp(-(t - m.theta) / m.tau)) else 0.0))

/** The zero-order-hold discretisation of an FOPDT with a fractional dead time, the modified
 *  z-transform (F_0399).
 *
 *  With `a = e^(−Ts/τ)`, `θ = (d + f)·Ts` and `c = a^(1−f)`, the sampled step response is `0` up to
 *  sample `d` and `K·(1 − c·a^(k−d−1))` after, so `G(z) = K·((1 − c)·z + (c − a))/(z^(d+1)·(z − a))`;
 *  at `θ = 0` it is `c2d(K/(τ·s + 1), s, z, Ts, zoh)`.  `c2d` cannot give it: a dead time is not a
 *  rational transfer function.  The state is the output and the `d + 1` past inputs, so the matrices go
 *  straight to `dlsim`; at `f = 0` the last past input carries a zero coefficient.
 *
 *  @param m  the model
 *  @param ts the sample period, positive
 *  @return the discrete model, or why not */
def fopdtDiscrete(m: Fopdt, ts: Double): Either[FopdtFailure, FopdtDiscrete] =
  checkedModel(m).flatMap { _ =>
    if !(ts > 0) || !ts.isFinite then Left(FopdtFailure.InvalidInput("the sample period Ts must be positive and finite"))
    else
      val steps = m.theta / ts
      val d0    = math.floor(steps)
      if d0 > 100000 then Left(FopdtFailure.InvalidInput(s"the dead time is ${_Number.render(d0)} samples, past 100000"))
      else
        val d  = d0.toInt
        val f  = steps - d0
        val a  = math.exp(-ts / m.tau)
        val c  = math.pow(a, 1 - f)
        val (b1, b2) = (m.k * (1 - c), m.k * (c - a))
        val n  = d + 2   // the output and the inputs u(k−1) … u(k−d−1)
        val am = Array.fill(n * n)(0.0)
        val bm = Array.fill(n)(0.0)
        am(0) = a
        // y(k+1) = a·y(k) + b1·u(k − d) + b2·u(k − d − 1); state i holds u(k − i).
        if d == 0 then bm(0) = b1 else am(d) = b1
        am(d + 1) = b2
        bm(1) = 1.0
        (2 until n).foreach(i => am(i * n + i - 1) = 1.0)
        val cm = Array.tabulate(n)(i => if i == 0 then 1.0 else 0.0)
        val z  = _Variable("z")
        val transfer = Ratio(Sum(Product(_Number(b1), z), _Number(b2)),
                             Product(Power(z, _Number(d + 1)), Sum(z, _Number(-a))))
        Right(FopdtDiscrete(_MatrixValue(n, n, am), _MatrixValue(n, 1, bm), _MatrixValue(1, n, cm),
                            _MatrixValue(1, 1, Array(0.0)), transfer, d, f))
  }

/** Whether `m` is an FOPDT: finite gain, positive time constant, non-negative dead time. */
private[control] def checkedModel(m: Fopdt): Either[FopdtFailure, Fopdt] =
  if !m.k.isFinite then Left(FopdtFailure.InvalidInput("the gain K must be finite"))
  else if !(m.tau > 0) || !m.tau.isFinite then Left(FopdtFailure.InvalidInput("the time constant tau must be positive and finite"))
  else if !(m.theta >= 0) || !m.theta.isFinite then Left(FopdtFailure.InvalidInput("the dead time theta must be non-negative and finite"))
  else Right(m)
