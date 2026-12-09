package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0427 (Leonardo_Training/L_0093) and F_0430 (Leonardo_Training/L_0100): a power of a quotient is read as its
 *  factors' powers, and a quotient by a power of the index closes as a geometric sum. */
class QuotientPowerReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()
  private def exact(): Session = { val s = new Session(); s.execute("exact on"); s }

  "integral of a power of a quotient" should "close as the quotient of powers does" in {
    val s = exact()
    val written = first(s, "integral(4/(1 + x)^2, x)")
    val out     = first(s, "integral((2/(1 + x))^2, x)")
    assert(!out.contains("integral"), out)
    assert(!written.contains("integral"), written)
    assert(first(s, "integral((2/(1 + x))^2, x, 0, 1)") == "2")              // 4(1 - 1/2)
    assert(first(s, "integral((x/(1 + x))^2, x, 0, 1)") == first(s, "integral(x^2/(1 + x)^2, x, 0, 1)"))
  }

  "sum of a quotient by a power of the index" should "close, and so should its limit" in {
    val s = exact()
    assert(!first(s, "sum(1/2^k, k, 1, n)").startsWith("sum("))
    s.execute("n := 10")
    assert(first(s, "sum(1/2^k, k, 1, 10)") == "1023/1024")
    s.execute("unset n")
    assert(first(s, "limit(sum(1/2^k, k, 1, n), n, inf)") == first(s, "limit(sum((1/2)^k, k, 1, n), n, inf)"))
    assert(first(s, "limit(sum(3/2^k, k, 1, n), n, inf)").toDouble == 3.0)
    assert(first(s, "limit(sum(1/exp(k), k, 0, n), n, inf)").toDouble - math.E / (math.E - 1) < 1e-5)
  }
