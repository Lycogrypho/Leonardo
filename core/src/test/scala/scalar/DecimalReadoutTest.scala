package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0473 (Leonardo_Training/L_0127): `decimal(x, n)`, `x` to `n` decimals as a value for reading, and `digits(x)`,
 *  the size of an exact answer. */
class DecimalReadoutTest extends AnyFlatSpec:

  private def eval(s: String, exact: Boolean): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(new Environment(exactMode = exact))

  private def text(s: String, exact: Boolean = true): String = eval(s, exact) match
    case Right(d: _DecimalText) => d.display
    case other                  => fail(s"$s gave $other")

  "decimal" should "read an irrational afresh, past the working precision" in {
    assert(text("decimal(exp(1), 50)") == "2.71828182845904523536028747135266249775724709369996")
    assert(text("decimal(2^(1/2), 50)") == "1.41421356237309504880168872420969807856967187537695")
    assert(text("decimal(pi, 20)") == "3.14159265358979323846")
  }

  it should "write an exact value to any number of decimals, rounding the last half away from zero" in {
    assert(text("decimal(1/3, 10)") == "0.3333333333")
    assert(text("decimal(2/3, 5)") == "0.66667")
    assert(text("decimal(-1/8, 2)") == "-0.13")
    assert(text("decimal(0.1, 20)") == "0.10000000000000000000")
    assert(text("decimal(7, 0)") == "7")
  }

  it should "write a Double's own binary value outside exact mode" in {
    assert(text("decimal(0.1, 20)", exact = false) == "0.10000000000000000555")
    assert(text("decimal(0.5, 3)", exact = false) == "0.500")
  }

  it should "decline what has no single decimal expansion, a bad count, and past the cap" in {
    for s <- List("decimal(1, 2.5)", "decimal(1, -1)", "decimal(1, 100000)", "decimal(1 + i, 5)", "decimal(inf, 5)",
                  "decimal([[1, 2]], 5)") do
      eval(s, exact = false) match
        case Left(d: _Decimal) => assert(_Decimal.declineReason(d, new Environment()).isDefined, s)
        case other             => fail(s"$s gave $other")
    eval("decimal(y, 5)", exact = false) match
      case Left(d: _Decimal) => assert(_Decimal.declineReason(d, new Environment()).isEmpty)
      case other             => fail(s"decimal(y, 5) gave $other")
  }

  it should "be a value for reading, not a number: arithmetic on it stays unevaluated" in {
    assert(eval("decimal(1/3, 5) + 1", exact = true).isLeft)
  }

  it should "print as the call that rebuilds it, exactly, under exact on" in {
    eval("decimal(exp(1), 40)", exact = true) match
      case Right(d: _DecimalText) => assert(eval(d.toString, exact = true) == Right(d))
      case other                  => fail(s"gave $other")
    assert(_Rational.containsExact(_DecimalText(new java.math.BigDecimal("0.5"))))
  }

  /** A leaf that counts its evaluations (F_0485). */
  private final class Counted(v: _Value) extends _Expression:
    var evaluations = 0
    override def toString: String = "counted"
    override def children: List[_Expression] = Nil
    override def rebuild(c: List[_Expression]): _Expression = this
    override def eval(env: Environment): Either[_Expression, _Value] = { evaluations += 1; Right(v) }

  it should "evaluate its argument once for the answer and the REPL's questions about it (F_0485)" in {
    val env      = new Environment()
    val answered = Counted(_Number(0.1))
    val d        = _Decimal(answered, _Rational(5))
    assert(d.eval(env).isRight && _Decimal.readsDouble(d, env) && _Decimal.declineReason(d, env).isEmpty)
    assert(answered.evaluations == 1)
    val declined = Counted(_Complex.of(1.0, 2.0))
    val c        = _Decimal(declined, _Rational(5))
    assert(c.eval(env).isLeft && _Decimal.declineReason(c, env).isDefined && !_Decimal.readsDouble(c, env))
    assert(declined.evaluations == 1)
  }

  "digits" should "read a named constant at the working precision, as decimal does (F_0485)" in {
    eval("digits(pi)", exact = true) match
      case Right(r: _Rational) => assert(r.toDouble >= 25, r)
      case other               => fail(s"gave $other")
    assert(eval("digits(pi)", exact = false) == Right(_Number(17.0)))
    assert(eval("digits(pi * y)", exact = true).isLeft)
  }

  it should "count the longer term of an exact fraction, and 17 for a Double" in {
    assert(eval("digits(1/3)", exact = true) == Right(_Rational(1)))
    assert(eval("digits(harmonic(10))", exact = true) == Right(_Rational(4)))   // 7381/2520
    assert(eval("digits(2^100)", exact = true) == Right(_Rational(31)))
    assert(eval("digits(0.1)", exact = false) == Right(_Number(17.0)))
    eval("digits(exp(1))", exact = true) match
      case Right(r: _Rational) => assert(r.toDouble >= 25, r)   // a reading at the default thirty digits
      case other               => fail(s"gave $other")
    assert(eval("digits(y)", exact = false).isLeft)
    assert(eval("digits(1 + i)", exact = false).isLeft)
  }
