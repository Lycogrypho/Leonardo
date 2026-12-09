package it.grypho.scala.leonardo
package optimize

import org.scalatest.flatspec.AnyFlatSpec
import core.*

/** F_0413: with no integer coordinate and a deterministic objective, the run is bit for bit the one before
 *  F_0413: hashes of every value's and every point's bits, captured on Node before the change.  The JVM
 *  agrees with Node on the first and third runs; the LCB run differs between the platforms (after the
 *  initial design each platform's `exp` and `log` may steer a run, `bayesianMinimize`'s documented
 *  caveat), and its JVM hash was not captured, so it is checked on Node only. */
class BayesianPinTest extends AnyFlatSpec:
  private val env    = new Environment()
  private val onNode = 1.0.toString == "1"     // Scala.js renders an integral Double the JavaScript way
  private def quadratic(x: Array[Double]): Double = (x(0) - 0.3) * (x(0) - 0.3) + (x(1) + 0.5) * (x(1) + 0.5)
  private def branin(x: Array[Double]): Double =
    val (a, b, c) = (1.0, 5.1 / (4 * math.Pi * math.Pi), 5 / math.Pi)
    val (r, s, t) = (6.0, 10.0, 1 / (8 * math.Pi))
    a * math.pow(x(1) - b * x(0) * x(0) + c * x(0) - r, 2) + s * (1 - t) * math.cos(x(0)) + s
  private def bits(r: Either[BayesianFailure, BayesianMinimum]): (Int, Int, Double) = r match
    case Right(m) => (m.values.map(java.lang.Double.doubleToLongBits).hashCode,
                      m.points.flatten.map(java.lang.Double.doubleToLongBits).hashCode, m.value)
    case Left(f)  => fail(f.toString)

  "bayesianMinimize" should "run exactly as before F_0413 on a deterministic continuous problem" in {
    val (lo, hi) = (Vector(-2.0, -2.0), Vector(2.0, 2.0))
    assert(bits(bayesianMinimize(quadratic, lo, hi, 12, 5, Acquisition.ExpectedImprovement, 11L, env)) ==
      (-1435487580, 1153222572, 0.017007871062992525))
    assert(bits(bayesianMinimize(branin, Vector(-5.0, 0.0), Vector(10.0, 15.0), 40, 8, Acquisition.ExpectedImprovement,
                                 11L, env)) == (1226357260, 2042724202, 0.3979950016339835))
    if onNode then
      assert(bits(bayesianMinimize(quadratic, lo, hi, 25, 6, Acquisition.LowerConfidenceBound(2.0), 11L, env)) ==
        (1137273499, -1637680762, 3.0297309994646966e-8))
  }
