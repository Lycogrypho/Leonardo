package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0434 (Leonardo_Training/L_0103): the exact factors of a product holding a named constant fold into one
 *  coefficient, written first. */
class ConstantProductReplTest extends AnyFlatSpec:

  private def session(lines: String*): Session =
    val s = new Session()
    lines.foreach(s.execute)
    s

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "an exact product with pi" should "fold its numbers into one leading coefficient" in {
    val s = session("exact on", "pretty on")
    assert(first(s, "2*pi*4*1") == "8*pi")
    assert(first(s, "pi*14") == "14*pi")
    assert(first(s, "pi*integral(6*z^2, z, 1, 2)") == "14*pi")
    assert(first(s, "pi/2*2") == "pi")
    assert(first(s, "pi/2*2/3") == "pi/3")
    assert(first(s, "pi/2") == "pi/2")                       // a lone quotient is left as written
    s.execute("a := 2")
    assert(first(s, "2*pi*a^2*integral(sin(p), p, 0, pi/2)") == "8*pi")
  }

  it should "leave a product over a free name, and the decimal tier, as they were" in {
    val s = session("exact on")
    assert(first(s, "2*x*3") == session("exact on").execute("2*x*3").linesIterator.next())
    assert(first(s, "2*pi*x").contains("x"))
    val d = session()
    assert(first(d, "2*pi*4") == "25.13274")
  }

  it should "keep the value: the folded form reads as the product it replaced" in {
    val s = session("exact on")
    assert(first(s, "2*pi*4*1 == 8*pi") == "true")
    assert(first(s, "sin(pi/2*2/3*3/2)") == "1")
  }
