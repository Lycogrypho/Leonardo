package it.grypho.scala.leonardo
package control

import core.*
import parser.Parser
import DiscretisationMethod.Zoh
import org.scalatest.flatspec.AnyFlatSpec

/** F_0493 -- `c2d` by zero-order hold for a plant with a complex pole pair, through the state-space route: checked by
 *  the property that defines the method, the discrete step response equal to the continuous one at every sample. */
class ZohComplexTest extends AnyFlatSpec:

  private val env = new Environment()
  private val (s, z) = (_Variable("s"), _Variable("z"))

  private def parse(src: String): _Expression =
    val r = Parser.parse(src)
    assert(r.successful, s"parse failed for \"$src\": $r")
    r.get

  /** The unit-step response of `num(z)/den(z)` at samples `0 … n − 1`, from its difference equation. */
  private def discreteStep(gz: _Expression, n: Int): Vector[Double] =
    val (num, den) = coeffsOf(gz, z).getOrElse(fail(s"not a rational function of z: $gz"))
    val order      = den.size - 1
    val numerator  = num.padTo(den.size, 0.0)
    (0 until n).foldLeft(Vector.empty[Double]) { (y, k) =>
      // Σ dᵢ·y[k − n + i] = Σ nᵢ·u[k − n + i], with u = 1 from 0 on and y = 0 before 0.
      val input  = (0 to order).map(i => if k - order + i >= 0 then numerator(i) else 0.0).sum
      val past   = (0 until order).map(i => if k - order + i >= 0 then den(i) * y(k - order + i) else 0.0).sum
      y :+ (input - past) / den(order)
    }

  /** The continuous step response of `g` at `t`. */
  private def continuousStep(g: String, t: Double): Double =
    parse(s"step($g, s, t)").eval(env.withBinding("t", _Number(t))) match
      case Right(_Number(d)) => d
      case other             => fail(s"step($g) at $t: $other")

  private def zohHolds(g: String, ts: Double): Unit =
    val gz = c2d(parse(g), s, z, ts, Zoh).getOrElse(fail(s"c2d($g, $ts, zoh) declined"))
    val discrete = discreteStep(gz, 40)
    for k <- 0 until 40 do
      val want = continuousStep(g, k * ts)
      assert(math.abs(discrete(k) - want) <= 1e-9 * math.max(1.0, math.abs(want)), s"$g, Ts = $ts, sample $k: ${discrete(k)} against $want ($gz)")

  "c2d by zoh" should "discretise a complex pole pair" in
  {
    for ts <- Seq(0.1, 1.0) do zohHolds("1/(s^2 + 2*s + 5)", ts)
  }

  it should "discretise a complex pair beside a real pole, with a zero" in
  {
    for ts <- Seq(0.1, 1.0) do zohHolds("(s + 3)/((s + 1)*(s^2 + 2*s + 5))", ts)
  }

  it should "keep the direct term of a biproper plant" in
  {
    val gz = c2d(parse("(s^2 + 1)/(s^2 + 2*s + 5)"), s, z, 0.1, Zoh).getOrElse(fail("declined"))
    // The first sample of the step response is the direct term, 1.
    assert(math.abs(discreteStep(gz, 1).head - 1.0) < 1e-12, gz)
    zohHolds("(s^2 + 1)/(s^2 + 2*s + 5)", 0.1)
  }

  it should "answer at the prompt, with no note" in
  {
    assert(parse("c2d(1/(s^2 + 2*s + 5), s, z, 0.1, zoh)").eval(env).isLeft)
    val n = parse("c2d(1/(s^2 + 2*s + 5), s, z, 0.1, zoh)").asInstanceOf[_C2d]
    assert(n.declineReason(env).isEmpty, n.declineReason(env))
  }

  it should "leave a real-pole plant's answer as it was" in
  {
    zohHolds("1/((s + 1)*(s + 2))", 0.1)
  }

  it should "still decline an improper or non-rational plant" in
  {
    assert(c2d(parse("s^2/(s + 1)"), s, z, 0.1, Zoh).isEmpty)
    assert(c2d(parse("exp(-s)/(s^2 + 2*s + 5)"), s, z, 0.1, Zoh).isEmpty)
  }
