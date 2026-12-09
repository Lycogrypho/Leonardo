package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0423 (Leonardo_Training/L_0088): a reading beside a named constant reads the constant too, so the answer is
 *  one number; a short exact rational beside it keeps the symbol. */
class ReadingBesideConstantReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()
  private def exact(): Session = { val s = new Session(); s.execute("exact on"); s }

  "a reading beside pi" should "answer one number" in {
    val s = exact()
    assert(first(s, "sin(1)*pi") == "2.64356")
    assert(first(s, "pi*ln(2)") == "2.17759")
    assert(first(s, "pi/ln(2)") == "4.53236")
    assert(first(s, "acos(1/3)*180/pi") == "70.52878")
    assert(first(s, "sin(1) + pi") == "3.98306")
    assert(first(s, "ode(x*y, y, x, 0, 1, 1)*pi") == "5.17961")
  }

  it should "leave a short exact rational and a free name beside pi as they were" in {
    val s = exact()
    assert(first(s, "pi/2") == "(pi / 2)")
    assert(first(s, "pi + 1/3").contains("pi"))
    assert(first(s, "sin(1)*pi*x").contains("x"))
    assert(first(s, "acos(1/2)*180/pi") == "60")
  }
