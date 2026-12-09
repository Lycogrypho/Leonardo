package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0425 (Leonardo_Training/L_0090): `asin`, `acos`, `atan` answer a multiple of `pi` at the standard values. */
class InverseTrigExactReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()
  private def exact(): Session = { val s = new Session(); s.execute("exact on"); s }

  "the inverse functions at the standard values" should "be exact multiples of pi" in {
    val s = exact()
    assert(first(s, "acos(1/2)") == "(pi / 3)")
    assert(first(s, "acos(-1/2)") == "((2 * pi) / 3)")
    assert(first(s, "asin(1)") == "(pi / 2)")
    assert(first(s, "asin(-1/2)") == "((-1 * pi) / 6)")
    assert(first(s, "asin(0)") == "0")
    assert(first(s, "acos(1)") == "0")
    assert(first(s, "acos(-1)") == "pi")
    assert(first(s, "atan(1)") == "(pi / 4)")
    assert(first(s, "asin(2^(1/2)/2)") == "(pi / 4)")
    assert(first(s, "acos(3^(1/2)/2)") == "(pi / 6)")
    assert(first(s, "atan(3^(1/2))") == "(pi / 3)")
    assert(first(s, "atan(-3^(1/2)/3)") == "((-1 * pi) / 6)")
  }

  it should "round-trip with the forward functions and leave other arguments as they were" in {
    val s = exact()
    assert(first(s, "cos(acos(-1/2))") == "-1/2")
    assert(first(s, "acos(1/2) * 180/pi") == "60")
    assert(first(s, "asin(1/3)") == first(exact(), "asin(1/3)"))
    assert(!first(s, "asin(1/3)").contains("pi"))
    val d = new Session()
    assert(first(d, "acos(0.5)") == "1.0472")
  }
