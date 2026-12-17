package it.grypho.scala.leonardo
package control

import core.*
import parser.Parser
import scalar.Ratio
import org.scalatest.flatspec.AnyFlatSpec

/** F_0488 (Leonardo_Training/L_0131): a control call inside another operator, or with bound gains, is read as the
 *  rational it is. */
class ControlCallReductionTest extends AnyFlatSpec:

  private def eval(s: String, env: Environment = new Environment()): Either[_Expression, _Value] =
    val r = Parser.parse(s, None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(env)

  private def number(s: String, env: Environment = new Environment()): Double = eval(s, env) match
    case Right(_Number(d)) => d
    case other             => fail(s"$s gave $other")

  private def ratios(e: _Expression): Int =
    (if e.isInstanceOf[Ratio] then 1 else 0) + e.children.map(ratios).sum

  "limit" should "read a feedback call as its rational, as the rational written out answers" in {
    assert(math.abs(number("limit((1 - feedback(1/(s*(s+2)), 1, s))/s, s, 0)") - 2.0) < 1e-12)
    assert(math.abs(number("limit(s*(1 - feedback(1/(s*(s+2)), 1, s))/s^2, s, 0)") - 2.0) < 1e-12)
    assert(math.abs(number("limit((1 - 1/(s^2 + 2*s + 1))/s, s, 0)") - 2.0) < 1e-12)
  }

  it should "read series, parallel and a step response inside it too" in {
    assert(math.abs(number("limit(s*series(1/(s+1), 2/(s+3), s), s, 0)")) < 1e-12)
    assert(math.abs(number("limit(parallel(1/(s+1), 1/(s+2), s), s, 0)") - 1.5) < 1e-12)
    assert(math.abs(number("limit(step(1/(s+1), s, t), t, inf)") - 1.0) < 1e-9)
  }

  "feedback with bound gains" should "be one rational, as with the literal gains" in {
    val env = new Environment(variables = Map("Kp" -> _Number(4.0), "Ki" -> _Number(2.0)))
    val bound   = eval("feedback((Kp + Ki/s)*(1/(s*(s+2))), 1, s)", env).swap.getOrElse(fail("a value"))
    val literal = eval("feedback((4 + 2/s)*(1/(s*(s+2))), 1, s)").swap.getOrElse(fail("a value"))
    assert(ratios(bound) == 1, bound)
    for x <- List(0.5, 1.5, -3.0) do
      def at(e: _Expression) = e.eval(new Environment(variables = Map("s" -> _Number(x)))) match
        case Right(_Number(d)) => d
        case other             => fail(s"$e at $x gave $other")
      assert(math.abs(at(bound) - at(literal)) < 1e-12 * math.max(1.0, math.abs(at(literal))))
  }
