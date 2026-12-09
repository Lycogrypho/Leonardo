package it.grypho.scala.leonardo
package equation

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0435 (Leonardo_Training/L_0104): `==` answers `true` for two forms of one expression, and `simplify` finds the
 *  zeros `expand` finds and the Pythagorean identity after a common factor. */
class IdentityCheckReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "== between two forms of one expression" should "answer true, and stay undecided otherwise" in {
    for mode <- List("exact on", "exact off") do
      val s = new Session(); s.execute(mode)
      assert(first(s, "x^2 + 2*x == x*(x + 2)") == "true", mode)
      assert(first(s, "sin(p)^3 + cos(p)^2*sin(p) == sin(p)") == "true", mode)
      assert(first(s, "(a + b)^2 == a^2 + 2*a*b + b^2") == "true", mode)
      assert(first(s, "x^2 + 2*x == x*(x + 3)").contains("=="), mode)      // not equal: undecided, never false
      assert(first(s, "(x^2)^(1/2) == x").contains("=="), mode)          // |x|, not x
      assert(first(s, "abs(x) == x").contains("=="), mode)
  }

  it should "check an antiderivative by differentiating it back" in {
    val s = new Session(); s.execute("exact on")
    assert(first(s, "derive(x^3/3 + x^2, x) == x^2 + 2*x") == "true")
  }

  "simplify" should "find a zero only expansion reveals, and the Pythagorean pair after a common factor" in {
    val s = new Session(); s.execute("exact on")
    assert(first(s, "simplify (r^2*cos(t) + 5*r - (r*cos(t) + 5)*r)") == "0")
    assert(first(s, "simplify sin(p)^3 + cos(p)^2*sin(p)") == "sin(p)")
    assert(first(s, "simplify cos(u)^4*x + sin(u)^2*cos(u)^2*x") == first(s, "simplify cos(u)^2*x"))
    assert(first(s, "simplify (x + 1)^2") == "((x + 1) ^ 2)")             // not expanded: not a number
  }

  "The audit of 2026-12-09" should "not read a division by zero as a zero term (F_0437)" in {
    for mode <- List("exact on", "exact off") do
      val s = new Session(); s.execute(mode)
      assert(first(s, "1/0 == 2/0") != "true", mode)
      assert(first(s, "x/0 == y/0") != "true", mode)
      assert(first(s, "1/0 + x == x") != "true", mode)
      assert(first(s, "simplify x/0 - y/0") != "0", mode)
  }

  it should "not divide a closed zero by itself to one (F_0438)" in {
    val s = new Session(); s.execute("exact on")
    assert(first(s, "(pi - pi)/(pi - pi)") != "1")
    assert(first(s, "(60*pi)/pi") == "60")                                // F_0425's case still folds
  }

  it should "leave == undecided beside a matrix, where a product does not commute (F_0439)" in {
    val s = new Session()
    s.execute("A := [[1, 2], [3, 4]]")
    assert(first(s, "A*B == B*A") != "true")
  }
