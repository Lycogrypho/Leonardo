package it.grypho.scala.leonardo
package control

import core.*
import matrix._Matrix
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0491 -- the gain and phase margins, in Scala (`margin`) and at the prompt (`margin(G, s)` as the row
 *  `[[Gm, wpc, Pm, wgc]]`): the gain margin as a ratio, the phase margin in degrees, MATLAB's order.  A margin
 *  that does not exist is `inf` in both of its cells, with a note. */
class MarginTest extends AnyFlatSpec:

  private val env = new Environment()
  private val s   = _Variable("s")

  private def parse(src: String): _Expression =
    val r = Parser.parse(src)
    assert(r.successful, s"parse failed for \"$src\": $r")
    r.get

  private def close(a: Double, b: Double, tol: Double = 1e-9) = math.abs(a - b) <= tol * math.max(1.0, math.abs(b))

  private def margins(src: String): Margins = margin(parse(src), s).getOrElse(fail(s"no margins for $src"))

  /** The phase margin of `1/(s(s+1)(s+2))` from its closed form: `|G| = 1` where `x = w²` solves
   *  `x³ + 5x² + 4x − 1 = 0`, and the phase there is `−(90° + atan w + atan(w/2))`. */
  private val (wgc3, pm3) =
    def f(x: Double) = x * x * x + 5 * x * x + 4 * x - 1
    var (lo, hi) = (0.0, 1.0)
    for _ <- 1 to 200 do { val mid = (lo + hi) / 2; if f(mid) > 0 then hi = mid else lo = mid }
    val w = math.sqrt((lo + hi) / 2)
    (w, 180 - (90 + math.toDegrees(math.atan(w) + math.atan(w / 2))))

  "margin" should "give the classic third-order plant's margins" in
  {
    // 1/(s(s+1)(s+2)): the phase crosses -180° at w = √2, where |G| = 1/6.
    val m = margins("1/(s*(s + 1)*(s + 2))")
    assert(close(m.gain, 6) && close(m.phaseCrossover, math.sqrt(2)), m)
    assert(close(m.phase, pm3, 1e-7) && close(m.gainCrossover, wgc3, 1e-7), m)
  }

  it should "scale its frequencies with the frequency variable and leave the margins alone" in
  {
    // G(s/10): every crossover ten times higher, the margins unchanged -- no absolute threshold inside.
    for k <- Seq(1e-3, 10.0, 1e4) do
      val m = margins(s"1/((s/$k)*(s/$k + 1)*(s/$k + 2))")
      assert(close(m.gain, 6, 1e-7) && close(m.phaseCrossover, k * math.sqrt(2), 1e-7), s"k = $k: $m")
      assert(close(m.phase, pm3, 1e-6) && close(m.gainCrossover, k * wgc3, 1e-6), s"k = $k: $m")
  }

  it should "give an infinite margin where there is no crossover" in
  {
    // 2/(s+1): |G| = 1 at w = √3, phase -60°, so Pm = 120°; the phase never reaches -180°.
    val m = margins("2/(s + 1)")
    assert(m.gain.isPosInfinity && m.phaseCrossover.isPosInfinity, m)
    assert(close(m.phase, 120) && close(m.gainCrossover, math.sqrt(3)), m)
    // 1/(s+1): |G| < 1 at every w > 0 as well.
    val n = margins("1/(s + 1)")
    assert(n.gain.isPosInfinity && n.phase.isPosInfinity && n.gainCrossover.isPosInfinity, n)
  }

  it should "read a negative phase margin past -180°" in
  {
    // 10/(s(s+1)(s+2)): unstable in closed loop, so the phase margin is negative.
    val m = margins("10/(s*(s + 1)*(s + 2))")
    assert(m.phase < 0 && m.phase > -90, m)
    assert(close(m.gain, 0.6) && close(m.phaseCrossover, math.sqrt(2)), m)
  }

  it should "decline a non-rational G and a G whose crossovers are not isolated" in
  {
    assert(margin(parse("exp(-s)/(s + 1)"), s).isEmpty)
    assert(margin(parse("1"), s).isEmpty, "|G| = 1 at every frequency")
    assert(margin(parse("1/(s^2 + 1)"), s).isEmpty, "G(iw) is real at every frequency")
  }

  it should "decline, never answer inf, when the root finder fails on a crossover polynomial (F_0524)" in
  {
    // 2e160/(s + 1e20)^8: |G(0)| = 2, so |G| crosses 1, and eight poles take the phase past -180 degrees; both
    // margins are finite.  An answer must say so, or decline -- never read a failed root finder as "no crossover".
    val m = margin(parse("2e160/(s + 1e20)^8"), s)
    assert(m.forall(x => x.gain.isFinite && x.phase.isFinite), m)
    // |D(iw)|² reaches 1e320: the reason names the Double range.
    val n = parse("margin(2e160/(s + 1e20)^8, s)").asInstanceOf[_Margin]
    assert(n.eval(env) == Left(n))
    assert(n.declineReason(env).exists(_.contains("Double range")), n.declineReason(env))
  }

  "margin(G, s)" should "answer the row [[Gm, wpc, Pm, wgc]] at the prompt" in
  {
    parse("margin(1/(s*(s + 1)*(s + 2)), s)").eval(env) match
      case Left(m: _Matrix) if m.rows == 1 && m.cols == 4 =>
        val c = m.elems.map { case _Number(d) => d; case o => fail(s"not a number: $o") }
        assert(close(c(0), 6) && close(c(1), math.sqrt(2)) && close(c(2), pm3, 1e-7) && close(c(3), wgc3, 1e-7), c)
      case other => fail(s"expected the row, got $other")
    val bound = parse("margin(K/(s*(s + 1)*(s + 2)), s)").eval(env.withBinding("K", _Number(10)))
    assert(bound.isLeft && bound.left.toOption.exists(_.isInstanceOf[_Matrix]), bound)
  }

  it should "write inf in both cells of a margin that does not exist, and say so" in
  {
    val n = parse("margin(2/(s + 1), s)").asInstanceOf[_Margin]
    n.eval(env) match
      case Left(m: _Matrix) =>
        assert(m.elems.take(2) == Vector(_Number(Double.PositiveInfinity), _Number(Double.PositiveInfinity)), m)
      case other => fail(s"expected the row, got $other")
    assert(n.note(env).exists(_.contains("gain margin is infinite")))
    assert(parse("margin(1/(s*(s + 1)*(s + 2)), s)").asInstanceOf[_Margin].note(env).isEmpty)
  }

  it should "decline with a reason, round-trip and reserve its name" in
  {
    val d = parse("margin(exp(-s)/(s + 1), s)").asInstanceOf[_Margin]
    assert(d.eval(env) == Left(d))
    assert(d.declineReason(env).exists(_.contains("rational")))
    val e = parse("margin(G, s)")
    assert(parse(e.toString) == e && e.eval(env) == Left(e))
    assert(Parser.ReservedWords.contains("margin"))
  }
