package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec

/** F_0432 (Leonardo_Training/L_0101): a function whose body is a stored name reaches the parameter inside the
 *  name's own body. */
class StoredNameBodyTest extends AnyFlatSpec:

  private def session(lines: String*): Session =
    val s = new Session()
    lines.foreach(s.execute)
    s

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "a function whose body is a stored name" should "substitute its argument inside that name's body" in {
    val s = session("exact on", "G := consolidate(integral(2*x*y + 2*z + x^2*3*z^2, x))", "Gx(x) := G")
    // G = y x^2 + 2 z x + z^2 x^3: at 1 minus at -1 is 4 z + 2 z^2, never 0
    val d = session("exact on", "G := consolidate(integral(2*x*y + 2*z + x^2*3*z^2, x))", "Gx(x) := G",
                    "z := 3", "y := 5")
    assert(first(d, "Gx(1) - Gx(-1)") == "30")
    assert(first(d, "Gx(2)") == "104")                    // 20 + 12 + 72
    assert(!first(s, "Gx(2)").contains("x"), first(s, "Gx(2)"))
  }

  it should "stay late-bound, follow a chain of names, and let a parameter shadow a definition" in {
    val s = session("a := x^2", "b := a + 1", "f(x) := b", "x := 10")
    assert(first(s, "f(3)").toDouble == 10.0)              // 3^2 + 1, the parameter wins over x := 10
    s.execute("a := x^3")
    assert(first(s, "f(2)").toDouble == 9.0)               // the redefined a is read at the call
    val t = session("x := t + 1", "g(x) := x^2")
    assert(first(t, "g(4)").toDouble == 16.0)              // a definition named like the parameter does not enter
  }
