package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec

/** The audit of 2026-12-10 (F_0449 - F_0454): wrong answers in the release's new paths, pinned at the prompt. */
class ReviewFixesReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  "A function whose parameter shares a definition's name" should "apply its argument (F_0449)" in {
    for mode <- List("exact on", "exact off") do
      val s = new Session(); s.execute(mode)
      s.execute("x := 2*t")
      s.execute("g(x) := integral(x^2, x, 0, 1) + x")
      assert(first(s, "g(5) == 16/3") == "true", mode + ": g(5) = " + first(s, "g(5)"))
      s.execute("df(x) := derive(x^3 - 2*x, x)")
      assert(first(s, "df(4) == 46") == "true", mode + ": df(4) = " + first(s, "df(4)"))
  }

  "A reading beside a pole" should "leave the pole unevaluated (F_0450)" in {
    val s = new Session(); s.execute("exact on")
    assert(first(s, "sin(1)*tan(pi/2)").contains("tan"))
    assert(first(s, "sin(1) + csc(pi)").contains("csc"))
    assert(first(s, "tan(pi/2)/tan(pi/2)") != "1")
    assert(first(s, "(2*csc(pi))/csc(pi)") != "2")
    assert(!first(s, "sin(1)*pi").contains("pi"))      // F_0423 unchanged
    assert(first(s, "(60*pi)/pi") == "60")             // F_0425 unchanged
  }

  "A long exact fraction beside pi" should "stay exact (F_0451)" in {
    val s = new Session(); s.execute("exact on")
    assert(first(s, "cos((2*10^13 + 1)/2*pi)") == "0")
    assert(first(s, "cos((2*10^13 + 1)/2*pi) == 0") == "true")
  }

  "A divisor that simplifies to zero" should "not be cancelled (F_0452)" in {
    for mode <- List("exact on", "exact off") do
      val s = new Session(); s.execute(mode)
      assert(first(s, "(x+1)^2/(y - y) == (x^2 + 2*x + 1)/(y - y)") != "true", mode)
      assert(first(s, "simplify (x+1)^2/0 - (x^2 + 2*x + 1)/0") != "0", mode)
      assert(first(s, "x^2 + 2*x == x*(x + 2)") == "true", mode)       // F_0435 unchanged
  }

  "A definite integral to an infinite limit of a function with no limit there" should "not answer NaN (F_0454)" in {
    for mode <- List("exact on", "exact off") do
      val s = new Session(); s.execute(mode)
      val answer = first(s, "integral(sin(x), x, pi, inf)")
      assert(!answer.contains("NaN"), mode + ": " + answer)
      assert(answer.contains("integral"), mode + ": " + answer)
  }
