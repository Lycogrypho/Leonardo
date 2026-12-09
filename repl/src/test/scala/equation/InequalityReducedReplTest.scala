package it.grypho.scala.leonardo
package equation

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0422 (Leonardo_Training/L_0084): an inequality over a node that evaluates to a polynomial of the
 *  unknown is solved, as F_0165 does for an equation. */
class InequalityReducedReplTest extends AnyFlatSpec:

  private def session(lines: String*): Session =
    val s = new Session()
    lines.foreach(s.execute)
    s

  "solve on a comparison over a stored derivative" should "answer as the written polynomial does" in {
    val s = session("pos := t^3 - 3*t + 2", "vel := derive(pos, t)")
    val written = s.execute("solve(3*t^2 - 3 > 0, t)")
    assert(s.execute("solve(vel > 0, t)") == written, written)
    assert(s.execute("solve(vel < 0 and t > 0, t)") == s.execute("solve(3*t^2 - 3 < 0 and t > 0, t)"))
  }

  it should "read a matrix node that evaluates to a polynomial, in exact mode too" in {
    val s = session("exact on")
    assert(s.execute("solve(dot([[t], [1]], [[t], [1]]) < 5, t)") == s.execute("solve(t^2 + 1 < 5, t)"))
  }

  it should "leave a bound unknown alone" in {
    val s = session("t := 2")
    assert(!s.execute("solve(derive(t^2, t) > 0, t)").contains("t >"))
  }
