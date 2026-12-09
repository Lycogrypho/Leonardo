package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0426 (Leonardo_Training/L_0092) and F_0429 (Leonardo_Training/L_0099): under `exact on` a named constant as
 *  a factor of the integrand, or in a limit, keeps the definite integral exact; `stationary` answers with it. */
class ConstantIntegralReplTest extends AnyFlatSpec:

  private def session(lines: String*): Session =
    val s = new Session()
    lines.foreach(s.execute)
    s

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "a definite integral with pi as a factor" should "answer exactly in pi" in {
    val s = session("exact on", "pretty on")
    assert(first(s, "integral(pi*(16 - y^4), y, 0, 2)") == "128/5*pi")
    assert(first(s, "integral(6*pi*z^2, z, 1, 2)") == "14*pi")
    assert(first(s, "integral(pi*(16 - y^4), y, 0, 2) == 128*pi/5") == "true")
  }

  "a definite integral up to pi" should "answer pi, not its reading" in {
    val s = session("exact on", "pretty on")
    assert(first(s, "integral(1, t, 0, pi)") == "pi")
    assert(first(s, "integral(t, t, 0, pi)") == "pi^2/2")
    assert(first(s, "integral(1/4, t, 0, 2*pi)") == "1/2*pi")
    assert(first(s, "integral(sin(t), t, 0, pi)") == "2")              // unchanged
    assert(first(s, "integral(1/t, t, 1, pi)") == first(s, "ln(pi)"))  // F differentiable between the readings
  }

  it should "still decline a pole between the limits, and leave the decimal tier alone" in {
    val s = session("exact on")
    assert(!first(s, "integral(1/(t - 3), t, 0, pi)").startsWith("ln"))
    assert(first(session(), "integral(1, t, 0, pi)") == "3.14159")
  }

  "stationary with pi as a coefficient" should "answer its point" in {
    val s = session("exact on")
    val out = first(s, "stationary(2*pi*r^2 + 710/r, r)")
    assert(out.startsWith("[[r = 3.83"), out)                           // (710/(4 pi))^(1/3) = 3.8372
  }
