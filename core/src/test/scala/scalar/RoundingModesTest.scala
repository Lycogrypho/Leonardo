package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec


/** F_0448 -- `round(x, mode)` with the five modes, and `round(x, n[, mode])` to `n` decimals (the
 *  owner's decision: the tie modes and the decimals).  Before it `round` had one convention, half away
 *  from zero, and half to even or truncation had no one-line form at all. */
class RoundingModesTest extends AnyFlatSpec:

  private val plain    = new Environment()
  private val exactEnv = new Environment(workingPrecision = 30, exactMode = true)

  private def parse(src: String, exact: Boolean = false): _Expression =
    Parser.parse(src, if exact then Some(30) else None) match
      case Parser.Success(e, _) => e
      case other                => fail(s"parse failed for '$src': $other")

  private def value(src: String): Either[_Expression, _Value] = parse(src).eval(plain)
  private def exact(src: String): Either[_Expression, _Value] = parse(src, exact = true).eval(exactEnv)

  private def num(src: String): Double = value(src) match
    case Right(_Number(d)) => d
    case other             => fail(s"'$src' did not reduce to a real number: $other")

  private def rat(n: BigInt, d: BigInt = BigInt(1)): _Rational = _Rational.of(n, d).getOrElse(fail("rational"))

  "the tie modes" should "differ only at a tie, in Double" in {
    val cases = Seq(
      //  x      away  even   up    down  zero
      ( 2.5,     3.0,  2.0,  3.0,  2.0,  2.0),
      (-2.5,    -3.0, -2.0, -2.0, -3.0, -2.0),
      ( 3.5,     4.0,  4.0,  4.0,  3.0,  3.0),
      (-0.5,    -1.0,  0.0,  0.0, -1.0,  0.0),
      ( 2.7,     3.0,  3.0,  3.0,  3.0,  2.0),
      (-2.7,    -3.0, -3.0, -3.0, -3.0, -2.0),
      ( 2.2,     2.0,  2.0,  2.0,  2.0,  2.0))
    for (x, away, even, up, down, zero) <- cases do
      assert(num(s"round($x, away)") == away && num(s"round($x, even)") == even, x)
      assert(num(s"round($x, up)") == up && num(s"round($x, down)") == down && num(s"round($x, zero)") == zero, x)
  }

  they should "read the fraction exactly beside one half, and never answer a negative zero" in {
    // the largest double below one half is no tie: every nearest mode answers 0, and its negative too
    for m <- Seq("away", "even", "up", "down") do
      assert(num(s"round(0.49999999999999994, $m)") == 0.0 && num(s"round(-0.49999999999999994, $m)") == 0.0, m)
    for src <- Seq("round(-0.5, even)", "round(-0.5, up)", "round(-0.7, zero)")
    do assert(1.0 / num(src) == Double.PositiveInfinity, src)
  }

  they should "be exact on exact input, a surd decided by integer arithmetic" in {
    assert(exact("round(5/2, even)") == Right(rat(2)) && exact("round(7/2, even)") == Right(rat(4)))
    assert(exact("round(-5/2, up)") == Right(rat(-2)) && exact("round(5/2, down)") == Right(rat(2)))
    assert(exact("round(-7/3, zero)") == Right(rat(-2)) && exact("round(7/3, zero)") == Right(rat(2)))
    assert(exact("round(2^(1/2), zero)") == Right(rat(1)) && exact("round(-(2^(1/2)), zero)") == Right(rat(-1)))
    // sqrt(10^80 - 1) is 10^40 - 5e-41: a 30-digit reading is 10^40 itself, truncation is one less
    assert(exact("round((10^80 - 1)^(1/2), zero)") == Right(_Rational(BigInt(10).pow(40) - 1)))
    // a tie past Double's reach: 10^30 + 1/2 goes to the even 10^30
    assert(exact("round(10^30 + 1/2, even)") == Right(_Rational(BigInt(10).pow(30))))
  }

  they should "act element-wise on a matrix, and stay symbolic on a free name" in {
    assert(value("round([[2.5, -2.5, 3.5]], even)") == value("[[2, -2, 4]]"))
    assert(value("round(x, even)") == Left(parse("round(x, even)")))
  }

  "the decimals" should "round the binary value a Double holds, correctly" in {
    assert(num("round(3.14159, 2)") == 3.14 && num("round(-3.14159, 3)") == -3.142)
    // 2.675 is stored as 2.67499999999999982236431605997495353221893310546875
    assert(num("round(2.675, 2)") == 2.67)
    // 0.125 is exact in binary, so it is a tie
    assert(num("round(0.125, 2)") == 0.13 && num("round(0.125, 2, even)") == 0.12)
    assert(num("round(-0.125, 2, up)") == -0.12 && num("round(0.129, 2, zero)") == 0.12)
    assert(num("round(1234.5, -2)") == 1200.0 && num("round(1250, -2, even)") == 1200.0)
  }

  they should "not form x·10^n in Double, which overflows, and bound the work at any n" in {
    assert(num("round(1e300, 10)") == 1e300)
    assert(num("round(0.1, 2000)") == 0.1 && num("round(0.1, 1074)") == 0.1)
    assert(num("round(1e300, -400)") == 0.0 && num("round(5, -1000000)") == 0.0)
    // an answer past Double's range stays unevaluated
    assert(value("round(1.7976931348623157e308, -308, up)").isLeft)
  }

  they should "be exact on exact input, a tie of the exact value included" in {
    assert(exact("round(1/3, 3)") == Right(rat(333, 1000)))
    assert(exact("round(1/8, 2, even)") == Right(rat(3, 25)) && exact("round(1/8, 2)") == Right(rat(13, 100)))
    assert(exact("round(2^(1/2), 5)") == Right(rat(141421, 100000)))
    assert(exact("round(12345, -2)") == Right(rat(12300)) && exact("round(7, 10^9)") == Right(rat(7)))
  }

  they should "decline a number of decimals that is not whole" in {
    assert(value("round(3.14159, 1.5)").isLeft && exact("round(1/3, 1/2)").isLeft)
    val call = parse("round(3.14159, 1.5)")
    call match
      case r: RoundTo => assert(r.declined(plain).exists(_.contains("whole number")), r.declined(plain))
      case other      => fail(s"parsed as $other")
  }

  "the printed form" should "re-parse to the same expression, and the default mode be round itself" in {
    for src <- Seq("round(x, even)", "round(x, 2)", "round(x, 2, zero)", "round(x/2, up)", "round(round(x, up), 1, down)")
    do
      val e = parse(src)
      assert(parse(e.toString) == e, s"$src -> $e")
    assert(parse("round(x, away)") == Round(_Variable("x")))
    assert(parse("round(x, 2, away)") == parse("round(x, 2)"))
  }

  it should "read a mode word only as the last argument, and only whole" in {
    assert(parse("round(x, upper)") == RoundTo(_Variable("x"), _Variable("upper"), RoundMode.Away))
    assert(parse("round(x, up)") == RoundBy(_Variable("x"), RoundMode.Up))
    for w <- RoundMode.values.map(_.word) do assert(!Parser.ReservedWords.contains(w), w)
  }

  "derive" should "be zero away from the jumps" in {
    def at(src: String, x: Double): Double = parse(src).eval(plain.withBinding("x", _Number(x))) match
      case Right(_Number(d)) => d
      case other             => fail(s"'$src' did not reduce: $other")
    assert(at("derive(round(x, even), x)", 1.2) == 0.0 && at("derive(round(x^2, 2), x)", 1.2345) == 0.0)
  }

  "limit" should "take each side of a jump" in {
    def lim(src: String): Either[_Expression, _Value] = exact(src)
    // the nearest modes share round's sides; only the value at the tie differs
    assert(lim("limit(round(x, even), x, 1/2, +)") == Right(rat(1)) && lim("limit(round(x, even), x, 1/2, -)") == Right(rat(0)))
    // truncation jumps at the non-zero integers, as floor above zero and as ceil below it
    assert(lim("limit(round(x, zero), x, 2, -)") == Right(rat(1)) && lim("limit(round(x, zero), x, 2, +)") == Right(rat(2)))
    assert(lim("limit(round(x, zero), x, -2, +)") == Right(rat(-1)) && lim("limit(round(x, zero), x, -2, -)") == Right(rat(-2)))
    assert(lim("limit(round(x, zero), x, 0)") == Right(rat(0)))
    // the decimals jump where x·10^n is a half-integer
    assert(lim("limit(round(x, 1), x, 1/4, +)") == Right(rat(3, 10)) && lim("limit(round(x, 1), x, 1/4, -)") == Right(rat(1, 5)))
  }

  "integral" should "split a rounding at its jumps" in {
    assert(exact("integral(round(x, zero), x, -2, 2)") == Right(rat(0)))
    assert(exact("integral(round(x, zero), x, 0, 3)") == Right(rat(3)))
    assert(exact("integral(round(x, even), x, 0, 2)") == Right(rat(2)))
    assert(exact("integral(round(x, 1), x, 0, 1)") == Right(rat(1, 2)))
  }

  "the LaTeX" should "write the mode as a subscript, the decimals as a second argument" in {
    assert(latex.ToLatex(parse("round(x, even)")) == "\\mathrm{round}_{\\mathrm{even}}\\left(x\\right)")
    assert(latex.ToLatex(parse("round(x, 2)")) == "\\mathrm{round}\\left(x, 2.0\\right)")
    assert(latex.ToLatex(parse("round(x, 2, zero)")) == "\\mathrm{round}_{\\mathrm{zero}}\\left(x, 2.0\\right)")
  }

  // F_0460: the edges the 2026-12-13 audit found

  "the decimals" should "answer the Double nearest the rounded decimal, never one ulp off" in {
    val rng = new scala.util.Random(460)
    val misses = (1 to 400).flatMap { _ =>
      val x = 100 + rng.nextDouble() * 900
      val n = 15 + rng.nextInt(2)
      val p = BigInt(10).pow(n)
      val d = Rounding.roundToD(x, n, RoundMode.Away).getOrElse(fail(s"no answer for $x, $n"))
      val q = _Rational.fromDouble(x).getOrElse(fail("x"))
      val m = Rounding.roundOf(_Rational.of(q.num * p, q.den).getOrElse(fail("scaled")), RoundMode.Away)
      // |y - m/p| as a fraction, compared by cross-multiplication: exact on both platforms
      def gap(y: Double): (BigInt, BigInt) =
        val r = _Rational.fromDouble(y).getOrElse(fail("y"))
        ((r.num * p - m * r.den).abs, r.den * p)
      def within(a: (BigInt, BigInt), b: (BigInt, BigInt)) = a._1 * b._2 <= b._1 * a._2
      Option.unless(within(gap(d), gap(math.nextUp(d))) && within(gap(d), gap(math.nextDown(d))))((x, n, d))
    }
    assert(misses.isEmpty, s"${misses.size} of 400 one ulp off, e.g. ${misses.take(3)}")
  }

  they should "read an exact number of decimals past Double exactly" in {
    // exact: 10^400 is a whole number; 10.0^400 in Double is infinite, and declined as not whole
    assert(exact("round(7, 10^400)") == Right(rat(7)))
    assert(exact("round(1/3, 10^400)").isLeft)
  }

  they should "never answer a wrong limit, derivative or integral when 10^n leaves Double" in {
    assert(value("limit(round(x, 400), x, 1.2)") == Right(_Number(1.2)))
    // 10.0^-400 is 0, so the lowered form is 0/0: the limit is round's own, 0 at every finite Double
    assert(value("limit(round(x, -400), x, 1.2)") == Right(_Number(0.0)))
    for n <- Seq(400, -400) do
      assert(parse(s"derive(round(x, $n), x)").eval(plain.withBinding("x", _Number(1.2))) == Right(_Number(0.0)), n)
    assert(math.abs(num("integral(round(x, 400), x, 0, 1)") - 0.5) <= 1e-12)
    assert(num("integral(round(x, -400), x, 0, 1)") == 0.0)
  }

  "the printed form" should "print the default mode built through the API as round itself" in {
    val e = RoundBy(_Variable("x"), RoundMode.Away)
    assert(parse(e.toString).toString == e.toString, e.toString)
  }

  "sample" should "agree with the tree, through the compiled closure" in {
    val e   = parse("round(x, even) + round(x, zero) + round(x, 1, down)")
    val pts = sample(e, _Variable("x"), -2.5, 2.5, 3, plain)
    for (x, y) <- pts do
      assert(Right(_Number(y)) == e.eval(plain.withBinding("x", _Number(x))), x)
  }
