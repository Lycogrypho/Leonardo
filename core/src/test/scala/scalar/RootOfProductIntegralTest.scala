package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0549: `(a·b)^r = a^r·b^r` fails for two negative factors when `r` is not whole, so `(x*x)^(1/2)` is `|x|`, never
 *  `x`.  The substitution tier split it, and `integral(1/(x*x)^(1/2), x, -2, -1)` answered `-ln(2)`. */
class RootOfProductIntegralTest extends AnyFlatSpec:

  private def value(s: String, exact: Boolean): _Expression =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(new Environment().withExactMode(exact)).toExpression

  private def number(e: _Expression): Option[Double] = e.eval(new Environment()) match
    case Right(_Number(d)) => Some(d)
    case _                 => None

  /** The slope of the antiderivative of `f` at `x`, by a central difference; `None` when it stayed unevaluated. */
  private def slope(f: String, x: Double, exact: Boolean): Option[Double] =
    val anti = value(s"integral($f, x)", exact)
    def at(p: Double) = number(anti.eval(new Environment().withBinding("x", _Number(p))).toExpression)
    val h = 1e-5
    for a <- at(x - h); b <- at(x + h) yield (b - a) / (2 * h)

  for exact <- List(false, true) do
    val mode = if exact then "exact" else "decimal"

    "The integral of a root of a product" should s"have the sign of its integrand in $mode mode" in
    {
      assert(math.abs(number(value("integral(1/(x*x)^(1/2), x, -2, -1)", exact)).get - math.log(2)) < 1e-9)
      assert(math.abs(number(value("integral(1/(x*x)^(1/2), x, 1, 2)", exact)).get - math.log(2)) < 1e-9)
      assert(math.abs(number(value("integral((x*x)^(1/2)*((x/x)*(x*x)), x, -2, -1)", exact)).get - 3.75) < 1e-9)
    }

    "An antiderivative over a root of a product" should s"differentiate back on both sides of zero in $mode mode" in
    {
      val cases = List[(String, Double => Double)](
        "1/(x*x)^(1/2)"   -> (x => 1 / math.abs(x)),
        "x/(x*x)^(1/2)"   -> (x => math.signum(x)),
        "(x*x)^(3/2)/x"   -> (x => x * math.abs(x)),
        "1/(4*x*x)^(1/2)" -> (x => 0.5 / math.abs(x)))
      for (f, want) <- cases; x <- List(-1.5, 1.5); got <- slope(f, x, exact) do
        assert(math.abs(got - want(x)) < 1e-6, s"$f at $x")
    }

    "A root with a positive factor" should s"still split, and close, in $mode mode" in
    {
      assert(math.abs(slope("x*(4*(x^2 + 1))^(1/2)", -1.5, exact).get + 1.5 * math.sqrt(13)) < 1e-6)
      assert(math.abs(slope("(4 - x^2)^(1/2)", -1.5, exact).get - math.sqrt(1.75)) < 1e-6)
    }
