package it.grypho.scala.leonardo
package transform

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0495 (Leonardo_Training/L_0138): `ztrans` reads a geometric sequence in each of its usual spellings. */
class ZTransformFormsTest extends AnyFlatSpec:

  private def eval(s: String, exact: Boolean): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(if exact then new Environment(exactMode = true) else new Environment())

  private def at(e: _Expression, z: Double): Double =
    e.eval(new Environment(variables = Map("z" -> _Number(z)))) match
      case Right(_Number(d)) => d
      case other             => fail(s"$e at z = $z gave $other")

  private def agrees(line: String, reference: Double => Double): Unit =
    for exact <- List(false, true) do
      val e = eval(line, exact).toExpression
      assert(!e.isInstanceOf[_ZTransform], s"$line stayed unevaluated (exact = $exact)")
      for z <- List(3.0, 4.5, -1.5) do   // off every pole: 1/2, 2 and 9
        assert(math.abs(at(e, z) - reference(z)) <= 1e-12 * math.max(1.0, math.abs(reference(z))), s"$line = $e at z = $z")

  "ztrans" should "read a reciprocal power and a negative exponent as the geometric sequence" in {
    agrees("ztrans(1/2^n, n, z)", z => z / (z - 0.5))
    agrees("ztrans(2^(-n), n, z)", z => z / (z - 0.5))
    agrees("ztrans(3/2^n, n, z)", z => 3 * z / (z - 0.5))
  }

  it should "read a shifted and scaled exponent" in {
    agrees("ztrans(2^(n + 1), n, z)", z => 2 * z / (z - 2))
    agrees("ztrans(3^(2*n), n, z)", z => z / (z - 9))
  }

  it should "still stay unevaluated where no rule reads the sequence" in {
    assert(eval("ztrans(2^(n^2), n, z)", exact = false).isLeft)
    assert(eval("ztrans(1/n, n, z)", exact = false).swap.exists(_.isInstanceOf[_ZTransform]))
  }
