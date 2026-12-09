package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0433: a product of powers of `sin` and `cos` is integrated by its own substitutions, before Weierstrass, so its
 *  antiderivative is defined on the whole line. */
class TrigPowerProductTest extends AnyFlatSpec:

  private def parse(s: String): _Expression = Parser.parse(s).get
  private val v = _Variable("v")
  private def at(e: _Expression, x: Double): Double =
    e.eval(new Environment().withBinding("v", _Number(x))) match
      case Right(_Number(y)) => y
      case other             => fail(s"$e at $x: $other")

  "sin^m cos^n" should "integrate free of tan(v/2) and differentiate back" in {
    for f <- List("cos(v)^2*sin(v)^2", "sin(v)^4*cos(v)^2", "sin(2*v)^2*cos(2*v)^4", "sin(v)*cos(v)",
                  "sin(v)^3*cos(v)^2", "3*sin(v)^2*cos(v)^2") do
      val e = parse(f)
      val F = integrate(e, v)
      assert(!F.toString.contains("tan") && !F.toString.contains("integral"), s"$f: $F")
      val dF = derive(F, v)
      for x <- List(0.3, 1.7, -2.4, 3.9) do
        assert(math.abs(at(dF, x) - at(e, x)) <= 1e-12 * math.max(1.0, math.abs(at(e, x))), s"$f at $x")
  }

  it should "leave Weierstrass its own cases" in {
    val F = integrate(parse("1/(2 + cos(v))"), v)
    assert(F.toString.contains("tan"), F.toString)
  }
