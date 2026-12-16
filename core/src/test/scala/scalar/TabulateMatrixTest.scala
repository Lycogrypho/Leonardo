package it.grypho.scala.leonardo
package scalar

import core.*
import matrix._Matrix
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0471 (Leonardo_Training/L_0125): `tabulate(e, r, c, m, n)`, a matrix built from a formula of its indices,
 *  exact on exact input. */
class TabulateMatrixTest extends AnyFlatSpec:

  private def parse(s: String, exact: Boolean = false): _Expression =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get

  private def eval(s: String, exact: Boolean = false, env: Environment = null): Either[_Expression, _Value] =
    parse(s, exact).eval(Option(env).getOrElse(new Environment(exactMode = exact)))

  private def matrix(s: String, exact: Boolean = false): _Matrix = eval(s, exact) match
    case Left(m: _Matrix) => m
    case other            => fail(s"$s did not give a matrix: $other")

  private def double(x: _Expression): Double = x match
    case _Number(d) => d
    case other      => fail(s"not a number: $other")

  "the two-index tabulate" should "build the Hilbert matrix exactly on exact input" in {
    val h = matrix("tabulate(1/(r + c - 1), r, c, 3, 3)", exact = true)
    assert(h.rows == 3 && h.cols == 3)
    for i <- 0 until 3; j <- 0 until 3 do
      assert(h(i, j) == _Rational.of(BigInt(1), BigInt(i + j + 1)).get, s"cell ($i, $j): ${h(i, j)}")
    assert(eval("det(tabulate(1/(r + c - 1), r, c, 3, 3))", exact = true) == Right(_Rational.of(BigInt(1), BigInt(2160)).get))
  }

  it should "answer in Doubles on inexact input, rows by the first index and columns by the second" in {
    val m = matrix("tabulate(10*r + c, r, c, 2, 3)")
    assert(m.rows == 2 && m.cols == 3)
    assert(double(m(0, 0)) == 11.0 && double(m(1, 2)) == 23.0 && double(m(0, 2)) == 13.0)
    assert(math.abs(double(matrix("tabulate(1/(r + c - 1), r, c, 3, 3)")(1, 2)) - 0.25) < 1e-15)
  }

  it should "keep a symbolic cell, with the indices bound inside it" in {
    val m = matrix("tabulate(x^(r + c), r, c, 2, 2)")
    assert(m(0, 0).freeVars == Set("x"))
    val env = new Environment().withBinding("x", _Number(2.0))
    assert(double(m(1, 1).eval(env).toExpression) == 16.0)
  }

  it should "stay unevaluated past the cap, on a size that is not a positive whole number, or one index twice" in {
    for s <- List("tabulate(r, r, c, 40, 40)", "tabulate(r, r, c, 2.5, 2)", "tabulate(r, r, c, 0, 2)",
                  "tabulate(r, r, c, n, 2)", "tabulate(r, r, r, 2, 2)") do
      eval(s) match
        case Left(_: _TabulateMatrix) => ()
        case other                    => fail(s"$s answered $other")
    assert(_TabulateMatrix.refusal(parse("tabulate(r, r, c, 40, 40)").asInstanceOf[_TabulateMatrix], new Environment())
      .exists(_.contains("1600 cells exceed the limit of 1000")))
  }

  it should "print as it is typed, and leave the one-index form as it was" in {
    for s <- List("tabulate(1/(r + c - 1), r, c, 3, 4)", "tabulate(x*r, r, c, m, 2)") do
      val t = parse(s)
      assert(t.isInstanceOf[_TabulateMatrix], s)
      assert(parse(t.toString) == t, s)
    assert(parse("tabulate(k^2, k, a, b)").isInstanceOf[_Tabulate])
  }
