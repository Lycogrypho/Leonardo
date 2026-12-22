package it.grypho.scala.leonardo
package control

import core.*
import matrix._Matrix
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0094 -- the rest of the control analysis at the prompt: `dcgain`, `d2c`, `bode`, `nyquist` and
 *  `c2d` of a state-space model row, each a thin node over the library function of the same meaning. */
class ControlAnalysisPromptTest extends AnyFlatSpec:

  private val env = new Environment()

  private def parse(src: String, exact: Option[Int] = None): _Expression =
    val r = Parser.parse(src, exact)
    assert(r.successful, s"parse failed for \"$src\": $r")
    r.get

  private def run(src: String, e: Environment = env) = parse(src).eval(e)

  private def close(a: Double, b: Double, tol: Double = 1e-9) = math.abs(a - b) <= tol * math.max(1.0, math.abs(b))

  /** The cells of a real row or matrix answer. */
  private def cells(r: Either[_Expression, _Value]): Vector[Double] = r match
    case Right(m: _MatrixValue) => m.toVector
    case Left(m: _Matrix)       => m.elems.map { case _Number(d) => d; case o => fail(s"not a real cell: $o") }
    case other                  => fail(s"expected a matrix, got $other")

  private def number(r: Either[_Expression, _Value]): Double = r match
    case Right(_Number(d)) => d
    case other             => fail(s"expected a number, got $other")

  /** The reason a node declines, through the one `declineReason` every F_0094 node has. */
  private def reason(src: String, e: Environment = env): Option[String] = parse(src) match
    case n: _DcGain   => n.declineReason(e)
    case n: _D2c      => n.declineReason(e)
    case n: _Bode     => n.declineReason(e)
    case n: _Nyquist  => n.declineReason(e)
    case n: _C2dModel => n.declineReason(e)
    case other        => fail(s"not an F_0094 node: $other")

  "dcgain" should "be G(0), after cancelling a common factor" in
  {
    assert(close(number(run("dcgain(5/(s + 2), s)")), 2.5))
    assert(close(number(run("dcgain(s/(s*(s + 1)), s)")), 1.0), "s/(s(s+1)) is 1/(s+1), whose gain is 1, not 0/0")
    assert(close(number(run("dcgain(3*s + 4, s)")), 4.0))
    assert(reason("dcgain(5/(s + 2), s)").isEmpty)
  }

  it should "be exact for an exact plant" in
  {
    parse("dcgain(5/(s + 2), s)", exact = Some(30)).eval(env) match
      case Right(r: _Rational) => assert(r.exact == "5/2", r.exact)
      case other               => fail(s"the exact tier was lost: $other")
  }

  it should "decline a pole at the origin and a non-rational G, saying why" in
  {
    assert(run("dcgain(1/(s*(s + 1)), s)").isLeft)
    assert(reason("dcgain(1/(s*(s + 1)), s)").exists(_.contains("infinite")))
    assert(run("dcgain(exp(-s)/(s + 1), s)").isLeft)
    assert(reason("dcgain(exp(-s)/(s + 1), s)").exists(_.contains("rational")))
  }

  "bode" should "give the magnitude and the phase in radians at one frequency" in
  {
    val r = cells(run("bode(1/(s + 1), s, 1)"))
    assert(r.size == 2 && close(r(0), 1 / math.sqrt(2)) && close(r(1), -math.Pi / 4), r)
    val bound = cells(run("bode(K/(s + 1), s, 0)", env.withBinding("K", _Number(10))))
    assert(bound.size == 2 && close(bound(0), 10) && close(bound(1), 0), bound)
  }

  it should "decline where the response is not finite, and a frequency that is not a number" in
  {
    assert(run("bode(1/s, s, 0)").isLeft)
    assert(reason("bode(1/s, s, 0)").exists(_.contains("finite")))
    assert(run("bode(1/(s + 1), s, w)").isLeft)
    assert(reason("bode(1/(s + 1), s, w)").exists(_.contains("frequency")))
  }

  "nyquist" should "give the real and imaginary parts at one frequency" in
  {
    val r = cells(run("nyquist(1/(s + 1), s, 1)"))
    assert(r.size == 2 && close(r(0), 0.5) && close(r(1), -0.5), r)
    assert(reason("nyquist(1/(s + 1), s, 1)").isEmpty)
    assert(run("nyquist(1/s, s, 0)").isLeft)
  }

  it should "give an exactly real point where G(i*w) is real, not a polar round trip (F_0529)" in
  {
    // -2 read as (2, pi) gave im = 2*sin(pi) = 2.4e-16
    assert(cells(run("nyquist(-2/(s + 1), s, 0)")) == Vector(-2.0, 0.0))
    assert(nyquist(parse("-2/(s + 1)"), _Variable("s"), 0) == Some((-2.0, 0.0)))
  }

  "d2c" should "invert c2d by tustin, forward and backward" in
  {
    for m <- Seq("tustin", "forward", "backward") do
      val back = run(s"d2c(c2d(2/(s + 3), s, z, 0.05, $m), z, s, 0.05, $m)").toExpression
      val at1  = back.eval(env.withBinding("s", _Number(1)))
      assert(close(number(at1), 0.5, 1e-6), s"$m: $back")
  }

  it should "decline the methods with no closed-form inverse, and a bad period" in
  {
    assert(run("d2c(1/(z - 0.5), z, s, 0.1, zoh)").isLeft)
    assert(reason("d2c(1/(z - 0.5), z, s, 0.1, zoh)").exists(_.contains("tustin")))
    assert(reason("d2c(1/(z - 0.5), z, s, 0, tustin)").exists(_.contains("positive")))
  }

  "c2d of a model row" should "give the discrete row by zero-order hold, which dlsim reads" in
  {
    val sys = "stateSpace([[0, 1], [0, 0]], [[0], [1]], [[1, 0]], [[0]])"
    run(s"c2d($sys, 0.1, zoh)") match
      case Left(m: _Matrix) if m.rows == 1 && m.cols == 4 =>
        val ad = cells(m.elems(0).eval(env))
        val bd = cells(m.elems(1).eval(env))
        assert(ad.zip(Seq(1.0, 0.1, 0.0, 1.0)).forall(close(_, _)), ad)
        assert(bd.zip(Seq(0.005, 0.1)).forall(close(_, _)), bd)
        assert(cells(m.elems(2).eval(env)) == Vector(1.0, 0.0))
      case other => fail(s"expected the row [[Ad, Bd, C, D]], got $other")
    // The double integrator driven by a unit step: y = t²/2 at the samples 0, 0.1, 0.2.
    val y = cells(run(s"dlsim(c2d($sys, 0.1, zoh), [[1, 1, 1]], 0)"))
    assert(y.zip(Seq(0.0, 0.005, 0.02)).forall(close(_, _)), y)
  }

  it should "decline any method but zoh, a bad period and an operand that is not a model row" in
  {
    val sys = "stateSpace([[0, 1], [0, 0]], [[0], [1]], [[1, 0]], [[0]])"
    assert(run(s"c2d($sys, 0.1, tustin)").isLeft)
    assert(reason(s"c2d($sys, 0.1, tustin)").exists(_.contains("zoh")))
    assert(reason(s"c2d($sys, -1, zoh)").exists(_.contains("positive")))
    assert(reason("c2d(5, 0.1, zoh)").exists(_.contains("stateSpace")))
    assert(reason(s"c2d($sys, 0.1, zoh)").isEmpty)
  }

  it should "decline a C or D whose shape does not fit A and B (F_0529)" in
  {
    for (sys, words) <- Seq(
           "stateSpace([[0, 1], [0, 0]], [[0], [1]], [[1, 0, 0]], [[0]])" -> "C must",
           "stateSpace([[0, 1], [0, 0]], [[0], [1]], [[1, 0]], [[0, 0]])" -> "D must") do
      assert(run(s"c2d($sys, 0.1, zoh)").isLeft, sys)
      assert(reason(s"c2d($sys, 0.1, zoh)").exists(_.contains(words)), reason(s"c2d($sys, 0.1, zoh)"))
  }

  "the F_0094 productions" should "round-trip and reserve their names" in
  {
    for src <- Seq("dcgain(G, s)", "d2c(G, z, s, 0.1, tustin)", "bode(G, s, 1.0)", "nyquist(G, s, 1.0)",
                   "c2d(sys, 0.1, zoh)") do
      val e = parse(src)
      assert(parse(e.toString) == e, s"$src -> $e")
      // d2c is a substitution, as c2d is: a free G holds no z, so it comes back as the static gain G.
      if !src.startsWith("d2c") then assert(e.eval(env) == Left(e), s"$src stays as written on a free name")
    for w <- Seq("dcgain", "d2c", "bode", "nyquist") do assert(Parser.ReservedWords.contains(w), w)
    // The five-argument c2d is still the transfer-function form.
    assert(parse("c2d(G, s, z, 0.1, zoh)").isInstanceOf[_C2d])
  }
