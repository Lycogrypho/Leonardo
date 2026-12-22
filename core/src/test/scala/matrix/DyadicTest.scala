package it.grypho.scala.leonardo
package matrix

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0481 (Leonardo_Training/L_0124): `dyadic(x)`, a `Double`'s exact binary value as a rational. */
class DyadicTest extends AnyFlatSpec:

  private def eval(s: String, exact: Boolean): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(new Environment(exactMode = exact))

  private def fraction(s: String, exact: Boolean = false): String = eval(s, exact) match
    case Right(r: _Rational) => r.exact
    case other               => fail(s"$s gave $other")

  "dyadic" should "answer a Double's exact binary value outside exact mode" in {
    assert(fraction("dyadic(0.1)") == "3602879701896397/36028797018963968")
    assert(fraction("dyadic(0.5)") == "1/2")
    assert(fraction("dyadic(-0.75)") == "-3/4")
    assert(fraction("dyadic(3)") == "3")
    assert(fraction("dyadic(0.1 + 0.2)") == "1351079888211149/4503599627370496")
  }

  it should "answer an exact value as it is under exact on, where the literal is already exact" in {
    assert(fraction("dyadic(0.1)", exact = true) == "1/10")
    assert(fraction("dyadic(1/3)", exact = true) == "1/3")
  }

  it should "make every cell of a dense matrix exact, and keep a symbolic expression's shape" in {
    eval("dyadic([[0.5, 0.25], [0.1, 2]])", exact = false) match
      case Left(m: _Matrix) =>
        val cells = m.elems.map { case r: _Rational => r.exact; case other => fail(s"cell $other") }
        assert(cells == Vector("1/2", "1/4", "3602879701896397/36028797018963968", "2"))
      case other => fail(s"gave $other")
    eval("dyadic(0.5 * y)", exact = false) match
      case Left(e) =>
        assert(e.freeVars == Set("y"))
        assert(e.eval(new Environment(variables = Map("y" -> _Number(4.0)))).toOption.collect { case _Number(d) => d }.contains(2.0))
      case other => fail(s"gave $other")
  }

  it should "decline a non-finite value, with a reason" in {
    eval("dyadic(inf)", exact = false) match
      case Left(d: _Dyadic) => assert(d.declineReason(new Environment()).isDefined)
      case other            => fail(s"dyadic(inf) gave $other")
  }

  it should "convert a complex value part by part (F_0502)" in {
    val half = _Rational.of(BigInt(1), BigInt(2)).get
    assert(eval("dyadic(0.5 + i)", exact = false) == Right(_ExactComplex.of(half, _Rational.One)))
  }

  it should "print as the call that rebuilds it" in {
    val r = Parser.parse("dyadic(x)", None)
    assert(r.successful && r.get.isInstanceOf[_Dyadic] && r.get.toString == "dyadic(x)")
  }
