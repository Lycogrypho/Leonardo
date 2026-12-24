package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0536 (Leonardo_Training/L_0146): `exp` of a quadratic with a negative `x²` coefficient integrates through `erf`,
 *  so the Gaussian integral closes over the whole line and a half-line for any positive coefficient. */
class GaussianIntegralTest extends AnyFlatSpec:

  private def eval(s: String, exact: Boolean): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(new Environment(exactMode = exact))

  private def reading(s: String, exact: Boolean = false): Double = eval(s, exact) match
    case Right(_Number(d)) => d
    case other             => fail(s"$s gave $other")

  private def close(a: Double, b: Double): Boolean = math.abs(a - b) <= 1e-9 * math.max(1.0, math.abs(b))

  private val Phi1 = 0.8413447460685429   // the standard normal cdf at 1

  for exact <- List(false, true) do
    val mode = if exact then "exact on" else "exact off"

    s"the Gaussian integral ($mode)" should "close over the whole line for any positive coefficient" in {
      val cases = List(
        "integral(exp(-x^2), x, -inf, inf)"                  -> math.sqrt(math.Pi),
        "integral(exp(-x^2/2), x, -inf, inf)"                -> math.sqrt(2 * math.Pi),
        "integral(exp(-x^2/2)/√(2*pi), x, -inf, inf)"        -> 1.0,
        "integral(3*exp(-2*x^2), x, -inf, inf)"              -> 3 * math.sqrt(math.Pi / 2),
        "integral(exp(-(x - 1)^2/2), x, -inf, inf)"          -> math.sqrt(2 * math.Pi),
        "integral(exp(-x^2/8)/(2*√(2*pi)), x, -inf, inf)"    -> 1.0)
      for (line, want) <- cases do
        val got = reading(line, exact)
        assert(close(got, want), s"$line gave $got, not $want")
    }

    it should "close over a half-line through erf" in {
      assert(close(reading("integral(exp(-x^2/2)/√(2*pi), x, -inf, 1)", exact), Phi1))
      assert(close(reading("integral(exp(-x^2/2)/√(2*pi), x, 1, inf)", exact), 1.0 - Phi1))
      // e·∫₀^∞ e^(−(x−1)²) = e·(√π/2)(1 + erf(1)), a linear term completed into the square
      val want = math.E * math.sqrt(math.Pi) / 2 * (1 + 0.8427007929497149)
      assert(close(reading("integral(exp(-x^2 + 2*x), x, 0, inf)", exact), want))
    }

  "the antiderivative" should "differentiate back to the integrand" in {
    val v = _Variable("x")
    for s <- List("exp(-x^2/2)", "exp(-3*x^2 + x - 1)", "exp(-(2*x + 1)^2/5)") do
      val f  = Parser.parse(s).get
      val df = derive(integrate(f, v), v)
      for x <- List(-1.3, 0.0, 0.4, 2.1) do
        val env = new Environment(variables = Map("x" -> _Number(x)))
        (df.eval(env), f.eval(env)) match
          case (Right(_Number(a)), Right(_Number(b))) => assert(close(a, b), s"$s at $x: $a vs $b")
          case other                                  => fail(s"$s at $x gave $other")
  }

  "an exp of a quadratic that does not decay" should "stay as written" in {
    assert(eval("integral(exp(x^2), x, -inf, inf)", exact = false).isLeft)
    assert(eval("integral(exp(-a*x^2), x, -inf, inf)", exact = false).isLeft)
    assert(gaussianDeclineReason(Parser.parse("exp(x^2/2)").get, _Variable("x"), _Number(0), _Number(Double.PositiveInfinity))
             .exists(_.contains("not negative")))
    assert(gaussianDeclineReason(Parser.parse("exp(-a*x^2)").get, _Variable("x"), _Number(Double.NegativeInfinity),
                                 _Number(Double.PositiveInfinity)).exists(_.contains("not a number")))
    assert(gaussianDeclineReason(Parser.parse("exp(-x^2)").get, _Variable("x"), _Number(0), _Number(1)).isEmpty)
  }
