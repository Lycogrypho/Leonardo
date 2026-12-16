package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0474 (Leonardo_Training/L_0128): a definite integral far from zero, where `F(b) − F(a)` subtracts two
 *  nearly equal `Double`s, answers the digits the integral has, not the ones the subtraction left. */
class CancellingIntegralTest extends AnyFlatSpec:

  private def value(s: String, env: Environment = new Environment()): Double =
    val r = Parser.parse(s, None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(env) match
      case Right(_Number(d)) => d
      case other             => fail(s"$s did not evaluate to a number: $other")

  private def relative(actual: Double, expected: Double): Double = math.abs(actual - expected) / math.abs(expected)

  "a polynomial integral far from zero" should "answer F(b) − F(a) without cancellation" in {
    // the request's three rows: 1.2000000064E10, 1.000000008E9 and 1.0000000143715205E18 before
    assert(value("integral(u, u, 1e9, 1e9 + 12)") == 12000000072.0)
    assert(value("integral(u/12, u, 1e9, 1e9 + 12)") == 1000000006.0)
    assert(relative(value("integral(u^2/12, u, 1e9, 1e9 + 12)"), 1000000012000000048.0) <= 4e-16)
  }

  it should "be unchanged near zero, and in either direction" in {
    assert(value("integral(u, u, 1000, 1012)") == 12072.0)
    assert(value("integral(u, u, 1e9 + 12, 1e9)") == -12000000072.0)
    assert(value("integral(u, u, -1e9 - 12, -1e9)") == -12000000072.0)
  }

  "a transcendental integral far from zero" should "fall to the certified quadrature when F(b) − F(a) cancels" in {
    // F = 1e9·exp(u/1e9) is about 2.7e9 at both ends, the integral 32.6: the subtraction kept eight digits
    val expected = 1e9 * math.E * math.expm1(1.2e-8)
    assert(relative(value("integral(exp(u/1e9), u, 1e9, 1e9 + 12)"), expected) <= 1e-9)
  }

  it should "not take a function's 15-digit rational reading for an exact difference (F_0476)" in {
    // F = (√π/2)·erf(u): erf has no exact kernel and answers a rational reading of its Double, which the
    // exact recovery took for exact; the midpoint rule is exact to O(h²) relative on an interval this narrow
    val b = 1.000000001
    val h = b - 1
    val expected = h * math.exp(-math.pow((1 + b) / 2, 2))
    val at15 = new Environment(precision = 15)
    assert(relative(value("integral(exp(-u^2), u, 1, 1.000000001)", at15), expected) <= 1e-9)
  }
