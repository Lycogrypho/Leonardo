package it.grypho.scala.leonardo
package control

import core.*
import probability.{_Distribution, DistKind, drawSamples}
import org.scalatest.flatspec.AnyFlatSpec

/** F_0401 (AIACE L_0121): relay autotuning, Åström–Hägglund.  The relay is driven in closed loop
 *  around `1/(s+1)³`, simulated exactly at the samples (`c2dExact`, a zero-order hold), and the
 *  recorded cycle is read back; the true ultimate point is `Ku = 8`, `Pu = 2π/√3`. */
class RelayTest extends AnyFlatSpec:

  private def m(rows: Int, cols: Int, xs: Double*) = _MatrixValue(rows, cols, xs.toArray)

  private val Ts = 0.01

  /** `(s+1)³ = s³ + 3s² + 3s + 1` in controllable form, output the first state. */
  private val (ad, bd) =
    c2dExact(m(3, 3, 0, 1, 0, 0, 0, 1, -1, -3, -3), m(3, 1, 0, 0, 1), Ts) match
      case Some(p) => p
      case None    => fail("c2dExact declined the test plant")

  /** The relay in closed loop with the plant at `r = 0`; `noise(k)` is added to the measurement.
   *  Answers the times, the measurements and the relay's outputs. */
  private def loop(d: Double, eps: Double, steps: Int, noise: Int => Double = _ => 0.0)
      : (Vector[Double], Vector[Double], Vector[Double]) =
    var x     = Array(0.0, 0.0, 0.0)
    var state = RelayState(high = true)
    val (ts, ys, us) = (Vector.newBuilder[Double], Vector.newBuilder[Double], Vector.newBuilder[Double])
    for k <- 0 until steps do
      val y = x(0) + noise(k)
      relayStep(0.0 - y, state, d, eps) match
        case Left(f)        => fail(s"relayStep declined at step $k: $f")
        case Right((u, s1)) =>
          ts += k * Ts; ys += y; us += u
          state = s1
          x = Array.tabulate(3)(i => (0 until 3).map(j => ad(i, j) * x(j)).sum + bd(i, 0) * u)
    (ts.result(), ys.result(), us.result())

  private val TrueKu = 8.0
  private val TruePu = 2 * math.Pi / math.sqrt(3.0)

  private def ok(r: Either[RelayFailure, RelayAnalysis]): RelayAnalysis = r match
    case Left(f)  => fail(s"declined: $f")
    case Right(a) => a

  "relayStep" should "switch at ±hysteresis and hold inside the band" in {
    val lo = RelayState(high = false)
    assert(relayStep(0.05, lo, 2.0, 0.1) == Right((-2.0, lo)))
    assert(relayStep(0.15, lo, 2.0, 0.1) == Right((2.0, RelayState(high = true))))
    val hi = RelayState(high = true)
    assert(relayStep(-0.05, hi, 2.0, 0.1) == Right((2.0, hi)))
    assert(relayStep(-0.15, hi, 2.0, 0.1) == Right((-2.0, lo)))
    // with no hysteresis the relay is the sign of e, and e = 0 holds
    assert(relayStep(0.0, lo, 1.0, 0.0) == Right((-1.0, lo)))
    assert(relayStep(1e-300, lo, 1.0, 0.0) == Right((1.0, RelayState(high = true))))
  }

  it should "decline an amplitude or a hysteresis it cannot use" in {
    val s = RelayState(high = true)
    for (e, d, h) <- Seq((0.0, 0.0, 0.0), (0.0, -1.0, 0.0), (0.0, 1.0, -0.1), (Double.NaN, 1.0, 0.0),
                         (0.0, Double.PositiveInfinity, 0.0), (0.0, 1.0, Double.NaN)) do
      assert(relayStep(e, s, d, h).isLeft, s"($e, $d, $h)")
  }

  "relayAnalyze" should "find the ultimate gain and period of 1/(s+1)^3 within 10 %" in {
    val (t, y, _) = loop(d = 1.0, eps = 0.0, steps = 6000)
    val a = ok(relayAnalyze(t, y, 1.0, 0.0))
    assert(math.abs(a.ku - TrueKu) <= 0.1 * TrueKu, s"Ku = ${a.ku}")
    assert(math.abs(a.pu - TruePu) <= 0.1 * TruePu, s"Pu = ${a.pu}")
    assert(a.phase == -math.Pi)
    assert(a.periods == RelayCycles)
  }

  it should "read a sinusoid exactly, about any level" in {
    val (amp, period, level) = (0.37, 2.5, 4.0)
    val t = Vector.tabulate(4001)(k => k * 0.005)
    val y = t.map(s => level + amp * math.sin(2 * math.Pi * s / period))
    val a = ok(relayAnalyze(t, y, 3.0, 0.0))
    assert(math.abs(a.pu - period) <= 1e-6 * period, s"Pu = ${a.pu}")
    assert(math.abs(a.amplitude - amp) <= 1e-4 * amp, s"a = ${a.amplitude}")
    assert(math.abs(a.ku - 4 * 3.0 / (math.Pi * amp)) <= 1e-4 * a.ku)
  }

  it should "not depend on the units of y or t" in {
    val (t, y, _) = loop(d = 1.0, eps = 0.0, steps = 6000)
    val base   = ok(relayAnalyze(t, y, 1.0, 0.0))
    val scaled = ok(relayAnalyze(t.map(_ * 1e3), y.map(_ * 1e-6), 1.0, 0.0))
    assert(math.abs(scaled.pu / base.pu - 1e3) <= 1e-9 * 1e3)
    assert(math.abs(scaled.ku / base.ku - 1e6) <= 1e-9 * 1e6)
  }

  it should "report where on the plant's curve the hysteresis puts the cycle" in {
    val eps = 0.05
    val (t, y, _) = loop(d = 1.0, eps = eps, steps = 6000)
    val a = ok(relayAnalyze(t, y, 1.0, eps))
    assert(math.abs(a.phase - (-math.Pi + math.asin(eps / a.amplitude))) <= 1e-15)
    // the describing function's prediction: |G(iω)| = 1/Ku and arg G(iω) = phase at ω = 2π/Pu
    val w = 2 * math.Pi / a.pu
    val (gain, arg) = (math.pow(1 + w * w, -1.5), -3 * math.atan(w))
    assert(math.abs(gain * a.ku - 1) <= 0.1, s"|G|·Ku = ${gain * a.ku}")
    assert(math.abs(arg - a.phase) <= 0.1, s"arg G = $arg, phase = ${a.phase}")
  }

  it should "keep a noisy loop from chattering when it has hysteresis" in {
    val dist  = _Distribution.of(DistKind.Normal, Vector(0.0, 0.02)) match
      case Some(dd) => dd
      case None     => fail("normal(0, 0.02)")
    val noise = drawSamples(dist, 6000, 7L) match
      case Right(v) => v
      case Left(f)  => fail(s"draw: $f")
    /** The times between consecutive switches of the relay, once the loop has settled. */
    def gaps(eps: Double) =
      val (t, _, us) = loop(d = 1.0, eps = eps, steps = 6000, noise = noise)
      val at = (3001 until us.length).filter(k => us(k) != us(k - 1)).map(t(_))
      at.indices.drop(1).map(j => at(j) - at(j - 1))
    // a half period is about 1.8 s: with hysteresis every switch is a half period from the last
    val clean = gaps(0.1)
    assert(clean.length >= 10 && clean.min > 1.0, s"with hysteresis: ${clean.length} gaps, shortest ${clean.min}")
    val noisy = gaps(0.0)
    assert(noisy.min < 0.05, s"without hysteresis the noise should make the relay chatter: shortest gap ${noisy.min}")
  }

  it should "decline a record with too few periods" in {
    val t = Vector.tabulate(501)(k => k * 0.01)
    val y = t.map(s => math.sin(2 * math.Pi * s / 2.0))      // two and a half periods
    assert(relayAnalyze(t, y, 1.0, 0.0).left.exists(_.isInstanceOf[RelayFailure.NoOscillation]))
    assert(relayAnalyze(t, t.map(_ => 1.0), 1.0, 0.0).left.exists(_.isInstanceOf[RelayFailure.NoOscillation]))
  }

  it should "decline a growing or a decaying oscillation" in {
    val t = Vector.tabulate(3001)(k => k * 0.01)
    for rate <- Seq(0.1, -0.1) do
      val y = t.map(s => math.exp(rate * s) * math.sin(2 * math.Pi * s / 2.0))
      assert(relayAnalyze(t, y, 1.0, 0.0).left.exists(_.isInstanceOf[RelayFailure.NotStationary]), s"rate $rate")
  }

  it should "accept a settling transient once the last cycles are stationary" in {
    val (t, y, _) = loop(d = 1.0, eps = 0.0, steps = 6000)
    // the loop starts from rest: its first cycles differ, the analysis reads the last ones
    assert(relayAnalyze(t, y, 1.0, 0.0).isRight)
  }

  it should "decline a hysteresis as wide as the oscillation" in {
    val t = Vector.tabulate(2001)(k => k * 0.01)
    val y = t.map(s => 0.2 * math.sin(2 * math.Pi * s / 2.0))
    for eps <- Seq(0.25, 1.0) do
      assert(relayAnalyze(t, y, 1.0, eps).left.exists(_.isInstanceOf[RelayFailure.HysteresisTooWide]), s"ε = $eps")
  }

  it should "decline malformed records" in {
    val t = Vector.tabulate(2001)(k => k * 0.01)
    val y = t.map(s => math.sin(2 * math.Pi * s / 2.0))
    def invalid(r: Either[RelayFailure, RelayAnalysis]) = r.left.exists(_.isInstanceOf[RelayFailure.InvalidInput])
    assert(invalid(relayAnalyze(t, y.dropRight(1), 1.0, 0.0)))
    assert(invalid(relayAnalyze(t.updated(5, t(4)), y, 1.0, 0.0)))
    assert(invalid(relayAnalyze(t, y.updated(7, Double.NaN), 1.0, 0.0)))
    assert(invalid(relayAnalyze(t, y, 0.0, 0.0)))
    assert(invalid(relayAnalyze(t, y, 1.0, -1.0)))
    assert(invalid(relayAnalyze(t, y, 1.0, 0.0, 0.0)))
    assert(invalid(relayAnalyze(t, y, 1.0, 0.0, 1.0)))
  }
