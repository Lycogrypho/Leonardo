package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec

/** F_0470 (Leonardo_Training/L_0124) at the prompt: a non-zero `Double` below the display precision echoes in
 *  significant digits, alone, in a matrix and in an expression, while `:save` still writes the full value. */
class SmallDoubleDisplayReplTest extends AnyFlatSpec:

  "a small Double" should "echo in significant digits at precision 5" in {
    val s = new Session()
    s.execute("precision 5")
    assert(s.execute("h := 1e-8") == "h := 1.0E-8")
    assert(s.execute("h") == "1.0E-8")
    assert(s.execute("h * 1e8") == "1.0")
    assert(s.execute("[[h, 1]]") == "[[1.0E-8, 1.0]]")
    assert(s.execute("h + x").contains("1.0E-8"))
  }

  it should "show the rounding error of 0.1 + 0.2 - 0.3 at precision 15" in {
    val s = new Session()
    s.execute("precision 15")
    assert(s.execute("0.1 + 0.2 - 0.3") == "5.55111512312578E-17")
    assert(s.execute("1e-17") == "1.0E-17")
    assert(s.execute("0.5 - 0.5") == "0.0")
  }

  it should "save and reload the value, not its display" in {
    val s = new Session()
    s.execute("h := 1e-8")
    val t = new Session()
    t.load(s.script)
    assert(t.execute("h * 1e8") == "1.0")
  }
