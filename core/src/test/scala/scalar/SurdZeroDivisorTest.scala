package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0550: a surd over an exact zero stays as written, as `1/0` does.  The `Real` division threw spire's
 *  `ArithmeticException` out of `eval`. */
class SurdZeroDivisorTest extends AnyFlatSpec:

  private val env = new Environment().withExactMode(true)

  private def parsed(s: String): _Expression =
    val r = Parser.parse(s, Some(30))
    assert(r.successful, s"parse failed: $s")
    r.get

  "A surd divided by an exact zero" should "stay symbolic, as a rational does" in
  {
    for s <- List("1/0", "2^(1/2)/0", "(1 + 2^(1/2))/0", "2^(1/2)/(2^(1/2) - 2^(1/2))", "(2^(1/2) + 3^(1/2))/0") do
      assert(parsed(s).eval(env).isLeft, s)
  }

  it should "stay symbolic in a matrix, a simplification and a power" in
  {
    assert(parsed("[[1, 2^(1/2)]]/0").eval(env).isLeft)
    assert(simplifyFully(parsed("2^(1/2)/(x - x)")).eval(env).isLeft)
    assert(parsed("0^(-2^(1/2))").eval(env).isLeft)
  }

  "A surd divided by another" should "keep its exact quotient" in
  {
    assert(parsed("8^(1/2)/2^(1/2)").eval(env) == Right(_Rational(2)))
    parsed("2^(1/2)/3^(1/2)").eval(env) match
      case Right(_Number(d)) => assert(math.abs(d - math.sqrt(2.0 / 3)) < 1e-12)
      case other             => fail(s"$other")
  }
