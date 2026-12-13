package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec


/** F_0464: in the exact tier a structural rule reads a number as `0`, `1` or whole at the working precision. */
class ExactExponentTest extends AnyFlatSpec:

  private def p(s: String, exact: Boolean): _Expression =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get

  private val exactEnv  = new Environment(exactMode = true)
  private val doubleEnv = new Environment()

  private def ev(s: String, exact: Boolean = true): Either[_Expression, _Value] =
    p(s, exact).eval(if exact then exactEnv else doubleEnv)

  private def q(n: BigInt, d: BigInt): _Rational = _Rational.of(n, d).get

  /** `s` evaluated with `x` free (its exponent read at the working precision), then expanded. */
  private def expanded(s: String): _Expression = ev(s) match
    case Left(e) => expand(e)
    case other   => fail(s"$other")

  private val tenTo31 = BigInt(10).pow(31)

  "an exact value" should "be the integer it agrees with at the working precision, and no other" in {
    assert(integerReading(q(3 * tenTo31 - 1, tenTo31)).contains(BigInt(3)))     // a carried 3
    assert(WorkingPrecision.within(40)(integerReading(q(3 * tenTo31 - 1, tenTo31))).isEmpty)
    assert(integerReading(q(2 * BigInt(10).pow(20) + 2, BigInt(10).pow(20))).isEmpty)   // 2 + 2/10^20
    assert(integerReading(_Number(2.0)).contains(BigInt(2)))
    assert(integerReading(_Number(2.5)).isEmpty)
    assert(WorkingPrecision.current == Environment.DefaultWorkingPrecision)
  }

  it should "not read as an integer its Double rounds onto (the rule's 1, 0 and whole power)" in {
    val x = _Variable("x")
    assert(simplify(p("x^(1 + 1/10^20)", exact = true)) != x)
    assert(simplify(p("(1 + 1/10^20)*x", exact = true)) != x)
    assert(!isZeroLiteral(q(1, BigInt(10).pow(20))))
    // zero is exact: agreeing with 0 would be an absolute threshold, a units bug
    assert(!isZeroLiteral(q(1, tenTo31 * 10)))
    assert(isZeroLiteral(_Rational(0)))
    // the Double tier reads its Double, as before
    assert(simplify(p("x^(1 + 1/10^20)", exact = false)) == x)
  }

  "a carried irrational" should "be the integer it stands for in expand and ==" in {
    val half = q(1, 2)
    val e = expanded("(x + 1)^(ln(8)/ln(2))")
    e.eval(exactEnv.withBinding("x", half)) match
      case Right(r: _Rational) => assert(r.compare(q(27, 8)) == 0, s"$e")
      case other               => fail(s"$e: $other")
    assert(ev("x^(ln(8)/ln(2)) == x^3") == Right(_Bool(true)))
  }

  "an exponent off an integer by more than the working precision" should "not take the integer's rule" in {
    // expand: not the square
    val e = expanded("(x + 1)^(2 + 2/10^20)")
    assert(e.eval(exactEnv.withBinding("x", _Rational(1))) != Right(_Rational(4)), s"$e")
    // the radical substitution: not asinh
    val i = ev("integral(1/(x^2 + 1)^(1/2 + 2/10^20), x)")
    assert(!i.fold(_.toString, _.toString).contains("asinh"), s"$i")
    // a matrix power: stays a power
    ev("[[1, 2], [3, 4]]^(2 + 2/10^20)") match
      case Left(Power(_, _)) => succeed
      case other             => fail(s"$other")
    // the Double twin is the square, as before
    ev("[[1, 2], [3, 4]]^2", exact = false) match
      case Right(_: _MatrixValue) => succeed
      case other                  => fail(s"$other")
  }
