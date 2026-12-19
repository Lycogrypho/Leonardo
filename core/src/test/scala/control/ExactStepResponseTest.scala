package it.grypho.scala.leonardo
package control

import core.*
import parser.Parser
import scalar.Exp
import org.scalatest.flatspec.AnyFlatSpec

/** F_0489 (Leonardo_Training/L_0133): an exact step response through a complex pole pair, and no `exp(0*t)` on any
 *  route. */
class ExactStepResponseTest extends AnyFlatSpec:

  private def expr(s: String, exact: Boolean): _Expression =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(if exact then new Environment(exactMode = true) else new Environment()).toExpression

  /** Every leaf an exact rational or a variable. */
  private def allExact(e: _Expression): Boolean = e match
    case _: _Rational => true
    case _: _Number   => false
    case _            => e.children.forall(allExact)

  private def at(e: _Expression, t: Double): Double =
    e.eval(new Environment(variables = Map("t" -> _Number(t)))) match
      case Right(_Number(d)) => d
      case other             => fail(s"$e at t = $t gave $other")

  /** The exponentials whose exponent is zero at `t = 1`: an `exp(0*t)` the answer should not hold. */
  private def zeroExponents(e: _Expression): Int =
    (e match
      case Exp(x) => if math.abs(at(x, 1.0)) < 1e-9 then 1 else 0
      case _      => 0) + e.children.map(zeroExponents).sum

  private def agrees(e: _Expression, reference: Double => Double): Unit =
    for t <- List(0.0, 0.5, 2.0, 7.0) do
      assert(math.abs(at(e, t) - reference(t)) <= 1e-12 * math.max(1.0, math.abs(reference(t))), s"$e at t = $t")

  "step through a complex pair" should "be exact under exact on, as L_0133 writes it" in {
    val y = expr("step(1/(s^2 + 2*s + 5), s, t)", exact = true)
    assert(allExact(y) && zeroExponents(y) == 0, y)
    agrees(y, t => 0.2 - math.exp(-t) * (math.cos(2 * t) / 5 + math.sin(2 * t) / 10))
  }

  it should "keep an irrational frequency exact, as a surd" in {
    val y = expr("step(1/(s^2 + 2*s + 3), s, t)", exact = true)
    assert(allExact(y), y)
    val reference = expr("step(1/(s^2 + 2*s + 3), s, t)", exact = false)
    agrees(y, at(reference, _))
  }

  it should "hold no exp(0*t) on the Double route either" in {
    val y = expr("step(1/(s^2 + 2*s + 5), s, t)", exact = false)
    assert(zeroExponents(y) == 0, y)
    agrees(y, t => 0.2 - math.exp(-t) * (math.cos(2 * t) / 5 + math.sin(2 * t) / 10))
  }

  // F_0503 (the 2026-12-19 audit): a quadratic irreducible over the rationals may still have real roots.
  "a quadratic with irrational real roots" should "answer real exponentials, never an imaginary frequency" in {
    // 1/(s·(s² + 4s + 2)): poles 0 and -2 ± √2, residues 1/2 and 1/(r·(r - r')) at each real root r
    val (r1, r2) = (-2 + math.sqrt(2.0), -2 - math.sqrt(2.0))
    val y = expr("step(1/(s^2 + 4*s + 2), s, t)", exact = true)
    agrees(y, t => 0.5 + math.exp(r1 * t) / (r1 * (r1 - r2)) + math.exp(r2 * t) / (r2 * (r2 - r1)))
    // 1/(s² - 2): sinh(√2·t)/√2
    val g = expr("impulse(1/(s^2 - 2), s, t)", exact = true)
    agrees(g, t => math.sinh(math.sqrt(2.0) * t) / math.sqrt(2.0))
  }

  "invlaplace with a pole pair and a real pole" should "be exact and agree with the Double route" in {
    val f = expr("invlaplace((s + 3)/((s + 1)*(s^2 + 4)), s, t)", exact = true)
    assert(allExact(f), f)
    val reference = expr("invlaplace((s + 3)/((s + 1)*(s^2 + 4)), s, t)", exact = false)
    agrees(f, at(reference, _))
  }
