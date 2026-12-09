package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec

/** F_0420 (Leonardo_Training/L_0091): a function whose body holds an operator over its parameter is
 *  computed before the argument replaces the parameter. */
class OperatorFirstTest extends AnyFlatSpec:

  private def session(lines: String*): Session =
    val s = new Session()
    lines.foreach(s.execute)
    s

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "a function over derive, integral or taylor" should "answer the operator's value at the argument" in {
    val s = session("exact on", "f(x) := x^3 - 2*x", "df(x) := derive(f(x), x)",
                    "F(x) := integral(2*x^3 + 7*x - 2, x)", "T1(x) := taylor(exp(x), x, 0, 1)")
    assert(first(s, "df(4)") == "46")                      // 3x² - 2 at 4, not d/d4 of a constant
    assert(first(s, "F(3)") == "66")                       // 81/2 + 63/2 - 6, not integral(73, x)
    assert(first(s, "T1(1/10)") == "11/10")                // 1 + x, not e^(1/10)
    assert(first(s, "df(1) + df(2)") == "11")
    assert(first(s, "df(df(1))") == "1")                   // df(1) = 1, nested innermost first
  }

  it should "do the same in decimals and with a definite integral up to the parameter" in {
    val s = session("g(x) := derive(sin(x), x)", "k(x) := integral(x^2, x, 0, x)", "h(u) := integral(t^2, t, 0, u)")
    assert(first(s, "g(0)") == "1.0")
    assert(first(s, "k(3)").toDouble == 9.0)               // x³/3 at 3, not ∫₀³ 9 dx = 27
    assert(first(s, "h(3)").toDouble == 9.0)               // no parameter is bound: unchanged
  }

  it should "refuse, by name, an operator that does not compute before its variable is replaced" in {
    // derive of digamma needs trigamma, which does not exist: the node stays, so no argument may enter it
    val s = session("q(x) := derive(digamma(x), x)")
    val out = s.execute("q(2)")
    assert(out.contains("'q' cannot be applied") && out.contains("'x'"), out)
  }

  "a definition over taylor, with its variable bound later" should "answer the series at the binding" in {
    // L_0091's fourth case answered 0 at the default precision: the true value is about -6.2e-7
    val s = session("precision 10", "U := taylor(sin(x), x, pi/4, 2)", "x := 46*pi/180")
    val v = first(s, "sin(x) - U").toDouble
    assert(v < -6.0e-7 && v > -6.4e-7, v.toString)
  }

  "bindsAny" should "tell a binder from a use" in {
    import parser.Parser
    def e(s: String) = Parser.parse(s).get
    assert(Session.bindsAny(e("derive(x^2, x)"), List("x")))
    assert(!Session.bindsAny(e("derive(x^2, x)"), List("y")))
    assert(!Session.bindsAny(e("x^2 + exp(x)"), List("x")))
    assert(Session.bindsAny(e("sum(k*x, k, 1, 3)"), List("k")))
    assert(!Session.bindsAny(e("sum(k*x, k, 1, 3)"), List("x")))
    assert(Session.bindsAny(e("integral(x*y, x, 0, y)"), List("x")))
    assert(!Session.bindsAny(e("integral(x*y, x, 0, y)"), List("y")))
  }
