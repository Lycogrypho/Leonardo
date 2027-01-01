package it.grypho.scala.leonardo
package core

import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec
import spire.math.{Rational, Real}

/** F_0551: the exact tier's `exp` and hyperbolic functions in the time their answer's own digits take, and budgeted.
 *  `tanh(5000)` under `exact on` ran for 45 s on the JVM. */
class ExactExpTest extends AnyFlatSpec:

  private val env = new Environment().withExactMode(true)

  private def eval(s: String, e: Environment = env): Either[_Expression, _Value] =
    val r = Parser.parse(s, Some(30))
    assert(r.successful, s"parse failed: $s")
    r.get.eval(e)

  private def exact(s: String, e: Environment = env): _Rational = eval(s, e) match
    case Right(r: _Rational) => r
    case other               => fail(s"$s gave $other")

  "expReal" should "agree with spire to the last bit asked" in
  {
    val rnd = new scala.util.Random(551)
    for _ <- 1 to 150 do
      val q = Rational(BigInt(rnd.nextInt(20001) - 10000), BigInt(rnd.nextInt(3000) + 30))
      val x = if rnd.nextInt(4) == 0 then Real(q) * Real.pi / Real(7) else Real(q)
      val p = rnd.nextInt(300)
      val want = Real.exp(x).toRational(p + 30) * Rational(BigInt(2).pow(p))
      assert((Rational(expReal(x)(p).toBigInt) - want).abs <= Rational(1), s"exp($q) at $p bits")
  }

  "A hyperbolic function of a large exact argument" should "answer without forming the large exponential" in
  {
    val start = System.currentTimeMillis
    assert(exact("tanh(5000)") == _Rational(1))
    assert(exact("tanh(-5000)") == _Rational(-1))
    assert(exact("coth(10^9)") == _Rational(1))
    assert(exact("sech(10^9)") == _Rational(0))
    assert(exact("csch(-10^9)") == _Rational(0))
    assert(exact("exp(-10^9)") == _Rational(0))
    assert(System.currentTimeMillis - start < 5000, "the large arguments took too long")
  }

  "The hyperbolic functions" should "keep the working precision at ordinary arguments" in
  {
    // references from the definitions over spire's own exp
    def near(s: String, want: Real): Unit =
      val got = exact(s)
      val err = (Rational(got.num, got.den) - want.toRational(200)).abs
      assert(err < Rational(BigInt(1), BigInt(10).pow(28)), s)
    for (t, x) <- List("2/3" -> Real(Rational(2, 3)), "-7/5" -> Real(Rational(-7, 5)), "20" -> Real(20),
                       "1/1000000" -> Real(Rational(1, 1000000))) do
      val (p, m) = (Real.exp(x), Real.exp(-x))
      near(s"exp($t)", p)
      near(s"sinh($t)", (p - m) / Real(2))
      near(s"cosh($t)", (p + m) / Real(2))
      near(s"tanh($t)", (p - m) / (p + m))
      near(s"sech($t)", Real(2) / (p + m))
    val (p, m) = (Real.exp(Real(3)), Real.exp(Real(-3)))
    near("coth(3)", (p + m) / (p - m))
    near("csch(-3)", Real(-2) / (p - m))
  }

  it should "read every digit of a value below one" in
  {
    val got  = exact("exp(-100)")
    val want = Real.exp(Real(-100)).toRational(400)
    assert(((Rational(got.num, got.den) - want) / want).abs < Rational(BigInt(1), BigInt(10).pow(25)))
  }

  "An exact exponential past its budget" should "stay as written" in
  {
    for s <- List("exp(10^9)", "sinh(10^9)", "cosh(-10^9)", "exp(10^400)") do assert(eval(s).isLeft, s)
    assert(exact("exp(1000)").num.toString.length > 430)
    val tight = env.withLimits(env.limits.withLimit(Limit.MaxExactExpBits, 1000))
    assert(eval("exp(1000)", tight).isLeft)
    assert(eval("exp(-1000)", tight).isRight)
  }

  "An interval's exponential" should "be held to the same budget and contain its value" in
  {
    assert(eval("exp([10^9, 10^9 + 1])").isLeft)
    assert(eval("tanh([5000, 5001])").isRight)
    eval("exp([1, 2])") match
      case Right(i: _Interval) =>
        assert(math.abs(i.loDouble - math.E) < 1e-12 && math.abs(i.hiDouble - math.exp(2)) < 1e-12)
        assert(i.loDouble <= math.E && i.hiDouble >= math.exp(2))
      case other => fail(s"$other")
  }
