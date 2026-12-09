package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0421 (Leonardo_Training/L_0094): iterated definite integrals at any depth, exact where they close. */
class IteratedIntegralReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()
  private def session(exact: Boolean): Session =
    val s = new Session()
    if exact then s.execute("exact on")
    s

  private val triple1 = "integral(integral(integral(2*x*y + 2*z + x^2*3*z^2, x, -1, 1), y, 0, 1), z, 0, 2)"
  private val triple2 =
    "integral(integral(integral(p^5*sin(f)^3*cos(f)*sin(t)*cos(t), p, 0, 1), f, 0, pi/2), t, 0, pi/2)"

  "a definite integral keeping another free name" should "be F(b) - F(a) in that name" in {
    val s = session(exact = true)
    s.execute("g := integral(x*y, x, 0, 1)")
    s.execute("y := 3")
    assert(first(s, "g") == "3/2")
    s.execute("unset y")
    assert(!first(s, "integral(x*y, x, 0, 1)").startsWith("integral"))
    // a domain that depends on the free name is not certified: the node waits for a binding
    assert(first(s, "integral(1/(x - y), x, 0, 1)").startsWith("integral"))
  }

  "a triple integral" should "answer exactly under exact on, and in decimals under exact off" in {
    assert(first(session(exact = true), triple1) == "40/3")      // 3.8.3: 13.33333
    // 1/6 · 1/4 · 1/2; 3.8.3: 0.02083.  The pi/2 bounds give a reading of 1/48 (exact pi there is F_0429)
    assert(math.abs(first(session(exact = true), triple2).toDouble - 1.0 / 48) < 1e-5)
    assert(math.abs(first(session(exact = false), triple1).toDouble - 40.0 / 3) < 1e-4)
    assert(math.abs(first(session(exact = false), triple2).toDouble - 1.0 / 48) < 1e-5)
  }

  it should "answer by nested quadrature two levels deep where no antiderivative is certified" in {
    // e^(xy)/y has a domain that depends on y, so the inner integral is sampled per outer point
    val v = first(session(exact = false), "integral(integral(exp(x*y), x, 0, 1), y, 0, 1)")
    assert(math.abs(v.toDouble - 1.3179021515) < 1e-4, v)
  }
