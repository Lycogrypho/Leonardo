package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec

/** F_0502 (Leonardo_Training/L_0139): under `exact on` a complex number with rational parts is exact at the
 *  prompt: its echo, its parts and modulus, its comparison, its `:save` line and its LaTeX. */
class ExactComplexReplTest extends AnyFlatSpec:

  private def exact: Session =
    val s = Session()
    s.execute("exact on")
    s

  "LT's pole" should "echo exactly, with no decimal note" in {
    val s = exact
    assert(s.execute("p := -1 + 2i") == "p := (-1 + 2i)")
    assert(s.execute("(1 + i)^2") == "2i")
    assert(s.execute("1/(1 + i)") == "(1/2 - (1/2)i)")
    assert(s.execute("(-4)^(1/2)") == "2i")
  }

  "the parts" should "be exact" in {
    val s = exact
    s.execute("p := -1 + 2i")
    assert(s.execute("abs(p)") == "√5")
    assert(s.execute("abs(3 + 4i)") == "5")
    assert(s.execute("re(p)") == "-1")
    assert(s.execute("im(p)") == "2")
    assert(s.execute("conj(p)") == "(-1 - 2i)")
    assert(s.execute("p * conj(p)") == "5")
  }

  "arg" should "be exact on an axis or a diagonal, and a decimal elsewhere" in {
    val s = exact
    assert(s.execute("arg(-1 + i) = 3*pi/4") == "true")
    assert(s.execute("arg(-2i) = -pi/2") == "true")
    val off = s.execute("arg(-1 + 2i)")
    assert(off.takeWhile(_ != '\n') == "2.03444", off)
    assert(off.contains("note"), off)
  }

  "a comparison" should "be exact" in {
    val s = exact
    assert(s.execute("(1 + i)^2 = 2i") == "true")
    assert(s.execute("1 + i = 1 - i") == "false")
  }

  "a saved session" should "reload the same exact value" in {
    val s = exact
    s.execute("p := 1/2 - 3i/4")
    val script = s.script
    assert(script.contains("p := (1/2 - 3/4*i)"), script)
    val t = Session()
    t.load(script)
    assert(t.execute("p") == "(1/2 - (3/4)i)")
  }

  "the LaTeX channel" should "typeset the exact parts" in {
    val s = exact
    s.execute("latex on")
    s.execute("1/2 - 3i/4")
    assert(s.lastLatex.contains("\\left(\\frac{1}{2} - \\frac{3}{4}i\\right)"), s.lastLatex)
  }

  "rationalize" should "make a decimal complex number exact" in {
    val s = Session()
    assert(s.execute("rationalize(0.5 + 2*i)") == "(1/2 + 2i)")
  }

  "exact off" should "keep the decimal complex number" in {
    val s = Session()
    assert(s.execute("-1 + 2i") == "(-1.0 + 2.0i)")
    assert(s.execute("abs(-1 + 2*i)") == "2.23607")
  }
