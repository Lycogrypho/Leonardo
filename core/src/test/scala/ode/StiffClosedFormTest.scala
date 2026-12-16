package it.grypho.scala.leonardo
package ode

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0472 (Leonardo_Training/L_0126): a closed form that overflows when evaluated (a stiff linear equation's
 *  integrating factor, `exp(1000·t)`) is never the answer: the numeric tier answers, or the node declines. */
class StiffClosedFormTest extends AnyFlatSpec:

  private val env = new Environment()
  private def ev(s: String): Either[_Expression, _Value] = Parser.parse(s).get.eval(env)

  /** Whether `x` holds an infinite or NaN number anywhere. */
  private def nonFinite(x: _Expression): Boolean = x match
    case _Number(d) => d.isNaN || d.isInfinite
    case other      => other.children.exists(nonFinite)

  /** `y' = −k(y − cos t)`, `y(0) = 1`, at `t = 1`: the steady oscillation plus the decayed transient. */
  private def exact(k: Double): Double =
    (k * k * math.cos(1) + k * math.sin(1)) / (k * k + 1) + math.exp(-k) / (k * k + 1)

  "a stiff linear ode" should "answer its value, never an expression holding inf" in {
    ev("ode(-1000*(y - cos(t)), y, t, 0, 1, 1)") match
      // the numeric tier's answer: RK4, certified
      case Right(_Number(d)) => assert(math.abs(d - exact(1000)) <= 1e-6, d)
      case Left(x)           => fail(s"declined: $x (an expression holding inf: ${nonFinite(x)})")
      case other             => fail(s"got $other")
  }

  it should "keep the closed form where it does not overflow" in {
    ev("ode(-50*(y - cos(t)), y, t, 0, 1, 1)") match
      case Right(_Number(d)) => assert(math.abs(d - exact(50)) <= 1e-9, d)
      case other             => fail(s"got $other")
  }

  "an exact closed form past the Double range" should "stay the closed form (F_0477)" in {
    // `10^400` is exact and reads as Infinity through the widening extractor; the closed form is still the answer
    val exactEnv = new Environment(exactMode = true)
    Parser.parse("ode(y, y, t, 0, 10^400, s)", Some(30)).get.eval(exactEnv) match
      case Left(x) => assert(!x.isInstanceOf[_ODE] && x.freeVars.contains("s"), s"declined: $x")
      case other   => fail(s"got $other")
    // a deliberate `inf` in a symbolic answer is the closed form's, not an overflow
    ev("ode(y, y, t, 0, 1, a*inf)") match
      case Left(x) => assert(!x.isInstanceOf[_ODE], s"declined: $x")
      case other   => fail(s"got $other")
  }
