package it.grypho.scala.leonardo
package control


// Relay autotuning, Åström–Hägglund (F_0401, AIACE L_0121; the fuzzy requirements' F3-03).

/** Why [[relayStep]] or [[relayAnalyze]] declined (F_0401). */
enum RelayFailure:
  /** The arguments are malformed; `detail` says how. */
  case InvalidInput(detail: String)
  /** The record holds fewer than [[RelayCycles]] complete cycles about its level; `cycles` is how many
   *  it holds.  A record with no oscillation at all is this case with `cycles = 0`. */
  case NoOscillation(cycles: Int)
  /** The last [[RelayCycles]] cycles differ by more than the tolerance: the spread of their periods and
   *  of their amplitudes, each `(max − min)/mean`.  A growing or decaying oscillation is not a limit
   *  cycle, and its amplitude names no point of the plant's curve. */
  case NotStationary(periodSpread: Double, amplitudeSpread: Double)
  /** The hysteresis is not smaller than the oscillation's amplitude, so the describing function has
   *  no reading: `arcsin(ε/a)` is undefined. */
  case HysteresisTooWide(amplitude: Double)

/** The state of a relay (F_0401): the side it is on, `+d` when `high`. */
final case class RelayState(high: Boolean)

/** What a recorded relay cycle says about the plant (F_0401).
 *
 *  @param ku        the describing function's gain `4d/(π·a)`, which is `1/|G(iω)|` at the cycle's
 *                   frequency `ω = 2π/Pu`; the ultimate gain when there is no hysteresis
 *  @param pu        the period, the mean of the last [[RelayCycles]] cycles
 *  @param amplitude `a`, half the mean peak-to-peak of those cycles
 *  @param phase     the phase of `G(iω)` the cycle sits at, `−π + arcsin(ε/a)` radians: exactly `−π`
 *                   with no hysteresis, the crossover, and above it with one
 *  @param periods   how many cycles were averaged, [[RelayCycles]] */
final case class RelayAnalysis(ku: Double, pu: Double, amplitude: Double, phase: Double, periods: Int)

/** The complete cycles [[relayAnalyze]] reads, the last ones of the record: three, so that a cycle
 *  out of step with its neighbours is seen by the stationarity test, which two could not tell from a
 *  slow drift. */
val RelayCycles: Int = 3

/** The largest spread of the last cycles' periods and amplitudes that [[relayAnalyze]] reads as a
 *  limit cycle, relative to their mean.  Measured (F_0401, JVM): the closed loop of `1/(s+1)³` sampled
 *  at `Ts = 0.01` from rest, once settled, spreads by at most `2·10⁻¹⁵` in both, for `ε` of 0, 0.05 and
 *  0.1; a sinusoid of period 2 growing or decaying at `e^(±0.1t)` spreads by 40 % in amplitude, at
 *  `e^(±0.01t)` by 4 %.  **So a slow drift passes**: at 5 % the amplitude read is within about 2.5 % of
 *  the cycles', a quarter of the describing function's own 10 %. */
val RelayStationarityTolerance: Double = 0.05

/** One sample of a relay with hysteresis (F_0401, the fuzzy requirements' F3-03), state in, new state
 *  out (FX-04).  The relay goes high when `e > ε`, low when `e < −ε`, and inside the band keeps the
 *  side it was on: the hysteresis `ε` is the band's **half**-width, the convention of the describing
 *  function [[relayAnalyze]] reads.  With `ε = 0` it is the sign of `e`, `e = 0` holding.
 *
 *  `e` is the error `r − y`: for a plant whose gain is positive a high relay raises `y`; for a negative
 *  gain pass `y − r`.
 *
 *  @param e          the error at this sample
 *  @param state      the side the relay is on
 *  @param d          the relay's amplitude, `u = ±d`, positive
 *  @param hysteresis `ε ≥ 0`, the half-width of the band in which the relay holds
 *  @return the output `±d` and the new state, or why not
 */
def relayStep(e: Double, state: RelayState, d: Double, hysteresis: Double): Either[RelayFailure, (Double, RelayState)] =
  if !e.isFinite then Left(RelayFailure.InvalidInput("the error must be a finite number"))
  else if !(d > 0) || d.isInfinite then Left(RelayFailure.InvalidInput("the relay amplitude d must be positive and finite"))
  else if !(hysteresis >= 0) || hysteresis.isInfinite then
    Left(RelayFailure.InvalidInput("the hysteresis must be non-negative and finite"))
  else
    val next = if e > hysteresis then RelayState(high = true)
               else if e < -hysteresis then RelayState(high = false)
               else state
    Right((if next.high then d else -d, next))

/** Reads a relay's limit cycle (F_0401, Åström–Hägglund): the plant's gain and phase at the cycle's
 *  frequency, from the recorded output.  [[relayAnalyze]] at the stated [[RelayStationarityTolerance]].
 *
 *  @param t          the sample times, strictly increasing
 *  @param y          the plant's output at those times
 *  @param d          the relay's amplitude
 *  @param hysteresis the relay's `ε` (the half-width, as [[relayStep]] takes it)
 *  @return the reading, or why not
 */
def relayAnalyze(t: Vector[Double], y: Vector[Double], d: Double, hysteresis: Double): Either[RelayFailure, RelayAnalysis] =
  relayAnalyze(t, y, d, hysteresis, RelayStationarityTolerance)

/** Reads a relay's limit cycle (F_0401, Åström–Hägglund) with a stationarity tolerance of the caller's.
 *
 *  A cycle runs between two upward crossings of the oscillation's level, each crossing time
 *  interpolated between its samples; the level is the mid-range of the record's second half, then
 *  the mean mid-range of the last [[RelayCycles]] cycles found about it, and the cycles are found
 *  again about that.  The last [[RelayCycles]] complete cycles give the period `Pu` (their mean) and
 *  the amplitude `a` (half their mean peak-to-peak); an earlier transient is not read.
 *
 *  `Ku = 4d/(π·a)` is the describing function's gain.  **With hysteresis the cycle does not sit at
 *  the phase crossover**: the relay's describing function is `(4d/(π·a))·(√(1 − (ε/a)²) − i·ε/a)`,
 *  so the harmonic balance `G(iω)·N(a) = −1` puts the cycle where `G` has phase `−π + arcsin(ε/a)`,
 *  and `Ku` is `1/|G|` there.  The result reports that phase; it is `−π`, the ultimate point, only
 *  for `ε = 0`.  The describing function is itself an approximation (the plant must filter the
 *  relay's harmonics): on `1/(s+1)³` in closed loop at `Ts = 0.01` it reads `Ku = 7.71`, `Pu = 3.70`
 *  against the true `8` and `2π/√3 = 3.628`.
 *
 *  **The amplitude is read off the samples' extremes**, so measurement noise biases it upward and a
 *  chattering record crosses its level more than twice a cycle: filter a noisy record first.  Either
 *  shows as a spread the stationarity test declines rather than a wrong reading.
 *
 *  @param t          the sample times, strictly increasing
 *  @param y          the plant's output at those times
 *  @param d          the relay's amplitude
 *  @param hysteresis the relay's `ε` (the half-width, as [[relayStep]] takes it)
 *  @param tolerance  the largest relative spread of the last cycles' periods and amplitudes, in `(0, 1)`
 *  @return the reading, or why not
 */
def relayAnalyze(t: Vector[Double], y: Vector[Double], d: Double, hysteresis: Double,
                 tolerance: Double): Either[RelayFailure, RelayAnalysis] =
  import RelayFailure.*
  if t.length != y.length then Left(InvalidInput(s"t and y must have one sample each (${t.length} and ${y.length})"))
  else if !(t.forall(_.isFinite) && y.forall(_.isFinite)) then Left(InvalidInput("every time and sample must be finite"))
  else if t.indices.drop(1).exists(k => !(t(k) > t(k - 1))) then Left(InvalidInput("the times must be strictly increasing"))
  else if !(d > 0) || d.isInfinite then Left(InvalidInput("the relay amplitude d must be positive and finite"))
  else if !(hysteresis >= 0) || hysteresis.isInfinite then Left(InvalidInput("the hysteresis must be non-negative and finite"))
  else if !(tolerance > 0 && tolerance < 1) then Left(InvalidInput("the tolerance must lie in (0, 1)"))
  else
    val half  = y.drop(y.length / 2)
    val first = if half.isEmpty then Vector.empty else relayCycles(t, y, (half.max + half.min) / 2)
    if first.length < RelayCycles then Left(NoOscillation(first.length))
    else
      val level  = first.takeRight(RelayCycles).map(_.mid).sum / RelayCycles
      val cycles = relayCycles(t, y, level)
      if cycles.length < RelayCycles then Left(NoOscillation(cycles.length))
      else
        val last       = cycles.takeRight(RelayCycles)
        val periods    = last.map(_.period)
        val amplitudes = last.map(_.amplitude)
        def spread(xs: Vector[Double]) = (xs.max - xs.min) / (xs.sum / xs.length)
        val (pSpread, aSpread) = (spread(periods), spread(amplitudes))
        if !(pSpread <= tolerance && aSpread <= tolerance) then Left(NotStationary(pSpread, aSpread))
        else
          val pu = periods.sum / RelayCycles
          val a  = amplitudes.sum / RelayCycles
          if !(hysteresis < a) then Left(HysteresisTooWide(a))
          else Right(RelayAnalysis(4 * d / (math.Pi * a), pu, a, -math.Pi + math.asin(hysteresis / a), RelayCycles))

/** One complete cycle of a record: its period and the extremes of the samples inside it. */
private final case class RelayCycle(period: Double, max: Double, min: Double):
  def amplitude: Double = (max - min) / 2
  def mid: Double = (max + min) / 2

/** The complete cycles of `y` about `level`, between consecutive upward crossings (`y` below the
 *  level, then at or above it), each crossing time interpolated linearly between its two samples. */
private def relayCycles(t: Vector[Double], y: Vector[Double], level: Double): Vector[RelayCycle] =
  val ups = (1 until y.length).filter(k => y(k - 1) < level && y(k) >= level)
  val at  = ups.map(k => t(k - 1) + (level - y(k - 1)) / (y(k) - y(k - 1)) * (t(k) - t(k - 1)))
  ups.indices.drop(1).map { j =>
    val inside = y.slice(ups(j - 1), ups(j))
    RelayCycle(at(j) - at(j - 1), inside.max, inside.min)
  }.toVector
