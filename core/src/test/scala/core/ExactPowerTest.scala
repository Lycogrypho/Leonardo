package it.grypho.scala.leonardo
package core

import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec
import spire.math.{Rational, Real}

/** F_0554: a fractional or surd power under `exact on` in the time its answer's digits take, and budgeted.
 *  `2^(10^8/3)` and `(10001/10000)^(10^6/3)` never answered. */
class ExactPowerTest extends AnyFlatSpec:

  private val env = new Environment().withExactMode(true)

  private def eval(s: String, e: Environment = env): Either[_Expression, _Value] =
    val r = Parser.parse(s, Some(30))
    assert(r.successful, s"parse failed: $s")
    r.get.eval(e)

  private def exact(s: String): Rational = eval(s) match
    case Right(r: _Rational) => Rational(r.num, r.den)
    case other               => fail(s"$s gave $other")

  private def near(got: Rational, want: Rational, digits: Int): Boolean =
    (got - want).abs <= want.abs * Rational(BigInt(1), BigInt(10).pow(digits))

  "lnReal" should "agree with spire to the last bit asked" in
  {
    val rnd = new scala.util.Random(554)
    for _ <- 1 to 150 do
      val wide = if rnd.nextInt(3) == 0 then BigInt(10).pow(rnd.nextInt(60)) else BigInt(1)
      val q    = Rational(BigInt(rnd.nextInt(1000000) + 1) * wide, BigInt(rnd.nextInt(1000000) + 1))
      val x    = if rnd.nextInt(3) == 0 then Real(q).reciprocal * Real(2).sqrt else Real(q)
      val p    = rnd.nextInt(300)
      val want = Real.log(x).toRational(p + 30) * Rational(BigInt(2).pow(p))
      assert((Rational(lnReal(x)(p).toBigInt) - want).abs <= Rational(1), s"ln($q) at $p bits")
  }

  "A fractional power with a large exponent" should "answer, or stay as written past the budget" in
  {
    val start = System.currentTimeMillis
    // cubes and squares give the value without the function under test
    val cubed = exact("2^(10001/3)").pow(3)
    assert(near(cubed, Rational(BigInt(2).pow(10001)), 28))
    assert(near(exact("(10001/10000)^(1000/3)").pow(3), Rational(BigInt(10001), BigInt(10000)).pow(1000), 28))
    for s <- List("2^(10^8/3)", "2^(10^8 + 1/17)", "3^(10^5*2^(1/2))", "(1/2)^(-(10^8)/3)") do assert(eval(s).isLeft, s)
    assert(exact("2^(-(10^8)/3)") == Rational.zero)
    assert(System.currentTimeMillis - start < 20000, "the large exponents took too long")
  }

  it should "stay close to 1 when its base is" in
  {
    // e^((10^6/3)·ln(1.0001)), against the Double kernel
    assert(math.abs(exact("(10001/10000)^(10^6/3)").toDouble / math.pow(1.0001, 1e6 / 3) - 1) < 1e-9)
  }

  it should "judge the size of a base outside the Double range, or next to 1" in
  {
    // F_0556: read as a Double, the first bases are infinite or zero, and the last is 1
    assert(near(exact("(2^(1/2)*10^400)^(1/3)").pow(6), Rational(BigInt(2) * BigInt(10).pow(800)), 27))
    assert(near(exact("(2^(1/2)/10^400)^(-1/3)").pow(6), Rational(BigInt(10).pow(800), BigInt(2)), 27))
    assert(near(exact("(10^400 + 1/3)^(1/3)").pow(3), Rational(BigInt(10).pow(400)), 27))
    assert(math.abs(exact("(1 + 1/10^30)^(10^30/3)").toDouble - math.exp(1.0 / 3)) < 1e-12)
    for s <- List("(1 + 1/10^30)^(10^35 + 1/3)", "(1 - 1/10^30)^(-(10^35) - 1/3)", "(1 + 2^(1/2)/10^30)^(10^35 + 1/3)",
                  "(1 + 1/10^30)^(10^40 + 1/3)") do assert(eval(s).isLeft, s)
  }

  "A power that is rational" should "still be read exactly" in
  {
    assert(exact("8^(1/3)") == Rational(2))
    assert(exact("(16/81)^(3/4)") == Rational(8, 27))
    assert(exact("32^(7/5)") == Rational(128))
  }

  "A surd power" should "keep the working precision" in
  {
    val want = Real.exp(Real.log(Real(3)) * Real(2).sqrt).toRational(200)
    assert(near(exact("3^(2^(1/2))"), want, 28))
  }

  it should "answer a large exponent at once" in
  {
    // spire's own square root made this 52 s on Node, alone on the machine; it takes 1.6 s
    val start = System.currentTimeMillis
    val value = exact("3^(8900*2^(1/2))")
    val ms    = System.currentTimeMillis - start
    assert(ms < 25000, "the surd exponent took too long")
    assert(near(value, exact("3^(89*2^(1/2))").pow(100), 26))
  }

  "An interval's fractional power" should "be held to the same budget" in
  {
    assert(eval("[2, 3]^(10^8/3)").isLeft)
    eval("[8, 27]^(1/3)") match
      case Right(i: _Interval) => assert(i.loDouble <= 2 && i.hiDouble >= 3 && i.hiDouble - i.loDouble < 1 + 1e-12)
      case other               => fail(s"$other")
  }
