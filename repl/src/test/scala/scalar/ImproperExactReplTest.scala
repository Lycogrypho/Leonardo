package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0455: an improper integral with one infinite limit is exact under `exact on`, the limit of `F` at the infinite
 *  end taken by the limit engine and the finite limit kept as written. */
class ImproperExactReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  /** The answer under `exact on`, checked to be exact (no decimal point) and read back under `exact off`. */
  private def exactValue(line: String): Double =
    val s = new Session(); s.execute("exact on")
    val answer = first(s, line)
    assert(!answer.contains("."), line + " = " + answer)
    val t = new Session(); t.execute("exact off")
    first(t, answer).toDouble

  "An improper integral from a finite limit" should "be exact under exact on" in {
    assert(math.abs(exactValue("integral(exp(x), x, -inf, 0)") - 1.0) < 1e-4)
    assert(math.abs(exactValue("integral(1/x^2, x, 2, inf)") - 0.5) < 1e-4)
  }

  "An improper integral from a closed constant" should "keep the constant as written" in {
    assert(math.abs(exactValue("integral(1/x^2, x, pi, inf)") - 1 / math.Pi) < 1e-4)
    assert(math.abs(exactValue("integral(1/x^3, x, -inf, -pi)") + 1 / (2 * math.Pi * math.Pi)) < 1e-4)
  }

  it should "answer as the prompt reads F at the limit, where that is a decimal" in {
    // `exp(-1)` itself reads as a decimal under exact on, so the integral answers that reading
    val s = new Session(); s.execute("exact on")
    assert(first(s, "integral(exp(-x), x, 1, inf)") == first(s, "exp(-1)"))
    assert(first(s, "integral(exp(-x), x, pi, inf)") == first(s, "exp(-pi)"))
  }

  it should "leave exact off, a divergent integral and a missing limit as they were" in {
    val off = new Session(); off.execute("exact off")
    assert(math.abs(first(off, "integral(exp(-x), x, 1, inf)").toDouble - math.exp(-1)) < 1e-4)
    val on = new Session(); on.execute("exact on")
    assert(first(on, "integral(sin(x), x, pi, inf)").contains("integral"))   // F_0454
    val divergent = first(on, "integral(1/x, x, 1, inf)")
    assert(divergent == first(off, "integral(1/x, x, 1, inf)"), divergent)
  }
