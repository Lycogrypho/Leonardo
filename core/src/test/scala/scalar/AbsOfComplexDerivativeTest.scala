package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0552: the slope of `|u(x)|` where `u` is complex on part of the real line, a fractional power or a logarithm of a
 *  negative number, checked against a central difference of `abs(u)` itself. */
class AbsOfComplexDerivativeTest extends AnyFlatSpec:

  private val x = _Variable("x")

  private def parse(s: String): _Expression =
    val r = Parser.parse(s)
    assert(r.successful, s"parse failed: $s")
    r.get

  private def real(e: _Expression, at: Double): Double =
    e.eval(new Environment().withBinding("x", _Number(at))) match
      case Right(_Number(d)) => d
      case other             => fail(s"$e at $at gave $other")

  private def slope(s: String, at: Double): Double = real(derive(parse(s), x), at)

  private def difference(s: String, at: Double): Double =
    val h = 1e-5
    (real(parse(s), at + h) - real(parse(s), at - h)) / (2 * h)

  "derive(abs(x^(1/3)), x)" should "be -1/3 at -1" in
  {
    assert(math.abs(slope("abs(x^(1/3))", -1) + 1.0 / 3) < 1e-12)
    assert(math.abs(slope("abs(x^(1/3))", 1) - 1.0 / 3) < 1e-12)
  }

  "derive(abs(u), x)" should "match the difference quotient where u is complex" in
  {
    val wrong = for
      s <- List("abs(x^(1/3))", "abs((x - 1)^(1/2))", "abs(ln(x))", "abs(log(x, 10))", "abs((x^3)^(5/2))",
                "abs(x^(1/2) + x)", "abs(ln(x)*x + 1)", "abs(x*(1+2*i))", "abs(exp(i*x) + 2)", "abs(x^(-1/2))",
                "abs(1/(ln(x) + 3))", "abs(x^x)", "abs(ln(ln(x)))")
      at <- List(-2.5, -0.7, 0.6, 1.9)
      got  = scala.util.Try(slope(s, at)).getOrElse(Double.NaN)   // a complex answer is no slope
      want = difference(s, at)
      if !(math.abs(got - want) <= 1e-6 * (1 + math.abs(want)))
    yield s"$s at $at: $got, not $want"
    assert(wrong.isEmpty, wrong.mkString("\n", "\n", ""))
  }

  it should "keep the plain form of a real u" in
  {
    for s <- List("x", "x^2 - 4", "sin(x)", "exp(x)*x", "x^(-3)", "(x^2 + 1)^(1/2)", "abs(x^(1/3)) - 1", "ln(x^2 + 1)") do
      val u = parse(s)
      assert(derive(Abs(u), x) == Ratio(Product(u, derive(u, x)), Abs(u)) || s == "x", s)
    assert(derive(Abs(x), x) == Ratio(x, Abs(x)))
  }
