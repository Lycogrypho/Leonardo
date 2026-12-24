package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0536 (Leonardo_Training/L_0146): LT's probe, `.claudetools/probe-normint.txt`, at the prompt. */
class GaussianIntegralReplTest extends AnyFlatSpec:

  "the normal density's integral" should "answer, in either mode" in {
    for exact <- List(false, true) do
      val s = Session()
      if exact then s.execute("exact on")
      assert(s.execute("integral(exp(-x^2/2), x, -inf, inf)").startsWith("2.50663"))
      assert(s.execute("integral(exp(-x^2/2)/√(2*pi), x, -inf, inf)").startsWith("1"))
      assert(s.execute("integral(exp(-x^2/2)/√(2*pi), x, -inf, 1)").startsWith("0.84134"))
  }

  "an exp of a quadratic that does not decay" should "stay as written, and say why" in {
    val s = Session()
    val grows = s.execute("integral(exp(x^2), x, -inf, inf)")
    assert(grows.contains("integral declined") && grows.contains("not negative"), grows)
    val symbolic = s.execute("integral(exp(-a*x^2), x, -inf, inf)")
    assert(symbolic.contains("integral declined") && symbolic.contains("not a number"), symbolic)
  }
