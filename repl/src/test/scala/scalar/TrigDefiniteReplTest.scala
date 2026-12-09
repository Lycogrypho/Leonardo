package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0433 (Leonardo_Training/L_0102): trigonometric definite integrals answer exactly where their antiderivatives
 *  do; `sec`, `csc` and `cot` are exact at the standard angles. */
class TrigDefiniteReplTest extends AnyFlatSpec:

  private def session(lines: String*): Session =
    val s = new Session()
    lines.foreach(s.execute)
    s

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "L_0102's trigonometric integrals" should "answer exactly" in {
    val s = session("exact on")
    assert(first(s, "integral(sin(t)*cos(t)/3, t, 0, pi/2)") == "1/6")
    assert(first(s, "integral(cos(v)^2*sin(v)^2, v, 0, 2*pi) == pi/4") == "true")
    assert(!first(s, "integral(cos(v)^2*sin(v)^2, v, 0, 2*pi)").contains("."))
    assert(first(s, "integral(sin(t)/(4*cos(t)^4), t, 0, pi/4) == (2*2^(1/2) - 1)/12") == "true")
    assert(!first(s, "integral(sin(t)/(4*cos(t)^4), t, 0, pi/4)").contains("."))
  }

  "sec, csc and cot at the standard angles" should "be exact, and undefined at their poles" in {
    val s = session("exact on")
    assert(first(s, "sec(pi/3)") == "2")
    assert(first(s, "csc(pi/6)") == "2")
    assert(first(s, "cot(pi/4)") == "1")
    assert(first(s, "sec(pi/4) == 2^(1/2)") == "true")
    assert(!first(s, "sec(pi/4)").contains("."))
    assert(first(s, "csc(pi)").startsWith("csc("))
    assert(first(s, "cot(pi)").startsWith("cot("))
    assert(first(s, "integral(sec(t)^2, t, 0, 3*pi/4)").startsWith("integral("))   // a pole at pi/2 inside
    assert(first(s, "sec(pi/2)").startsWith("sec("))
  }
