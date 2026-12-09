package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0436: the reciprocal trigonometric and hyperbolic functions carry their poles in the domain analysis, so no
 *  definite integral crosses one. */
class ReciprocalDomainReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "domain" should "not answer true for a function with poles" in {
    val s = new Session()
    for f <- List("sec(x)", "csc(x)", "cot(x)") do
      assert(first(s, s"domain($f, x)") != "true", f)                 // an infinite exclusion set: unrendered
    assert(first(s, "domain(coth(x), x)") == "((x < 0.0) or (x > 0.0))")
    assert(first(s, "domain(csch(x), x)") == "((x < 0.0) or (x > 0.0))")
    assert(first(s, "domain(sech(x), x)") == "true")
  }

  "a definite integral across a pole" should "decline, not answer F(b) - F(a)" in {
    val s = new Session()
    assert(first(s, "integral(csc(x)^2, x, -1, 1)").startsWith("integral("))
    assert(first(s, "integral(cot(x), x, -1, 1)").startsWith("integral("))
    assert(first(s, "integral(1/sinh(x)^2, x, -1, 1)").startsWith("integral("))
    assert(first(s, "integral(sec(x)^2, x, 1, 2)").startsWith("integral("))
  }

  it should "answer between the poles" in {
    val s = new Session()
    assert(math.abs(first(s, "integral(csc(x)^2, x, 1, 2)").toDouble - (1 / math.tan(1) - 1 / math.tan(2))) < 1e-5)
    assert(math.abs(first(s, "integral(sec(x)^2, x, 0, 1)").toDouble - math.tan(1)) < 1e-5)
    val e = new Session(); e.execute("exact on")
    assert(first(e, "integral(csc(x)^2, x, pi/4, pi/2)") == "1")      // -cot(pi/2) + cot(pi/4), exact
  }
