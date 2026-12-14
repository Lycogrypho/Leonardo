package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0458: an improper integral's setup (the antiderivative, the domain analysis, the limits) is charged to the
 *  shared quadrature budget, as the finite paths' is (F_0453), on the numeric and the closed-constant limits. */
class ImproperSetupChargeTest extends AnyFlatSpec:

  private def ev(s: String, env: Environment, exact: Boolean): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(env)

  /** Answered: a value, or an expression that is no longer the integral (`1/pi` stays symbolic in exact mode). */
  private def answered(r: Either[_Expression, _Value]): Boolean = r match
    case Right(_) => true
    case Left(e)  => !e.isInstanceOf[_DefIntegral]

  private val plenty = new Environment(exactMode = true)

  // below one setup's charge
  private def starved(exact: Boolean) =
    new Environment(exactMode = exact).withLimit(Limit.MaxQuadratureEvaluations, 100)

  "an improper integral" should "be charged its setup, and decline below it" in {
    // the closed-constant limit (F_0455) and the numeric one
    assert(answered(ev("integral(1/x^2, x, pi, inf)", plenty, exact = true)))
    assert(!answered(ev("integral(1/x^2, x, pi, inf)", starved(true), exact = true)))
    assert(answered(ev("integral(1/x^2, x, 1, inf)", new Environment(), exact = false)))
    assert(!answered(ev("integral(1/x^2, x, 1, inf)", starved(false), exact = false)))
  }
