package it.grypho.scala.leonardo
package core

import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0502 (Leonardo_Training/L_0139) -- under `exact on` the imaginary unit is exact, and a complex number with
 *  rational parts stays exact through `+ − × ÷` and integer powers.  A partner that is not exact (a surd, a
 *  `Double`) takes the `Double` route, the promotion lattice's float contagion. */
class ExactComplexTest extends AnyFlatSpec:

  private val exactEnv = new Environment(exactMode = true)

  private def eval(s: String, exact: Boolean = true): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(if exact then exactEnv else new Environment())

  private def q(n: Int, d: Int = 1): _Rational = _Rational.of(BigInt(n), BigInt(d)).get

  /** The rational parts of an exact complex answer. */
  private def parts(s: String): (_Rational, _Rational) = eval(s) match
    case Right(c: _ExactComplex) => (c.re, c.im)
    case other                   => fail(s"$s is not an exact complex: $other")

  "the imaginary unit under exact on" should "build an exact complex value" in {
    assert(parts("i") == (q(0), q(1)))
    assert(parts("-1 + 2*i") == (q(-1), q(2)))
    assert(parts("-1 + 2i") == (q(-1), q(2)))
    assert(parts("1/2 - 3i/4") == (q(1, 2), q(-3, 4)))
  }

  it should "stay exact through the four operations" in {
    assert(parts("(1 + i)^2") == (q(0), q(2)))
    assert(parts("1/(1 + i)") == (q(1, 2), q(-1, 2)))
    assert(parts("(1 + 2i)*(3 - i)") == (q(5), q(5)))
    assert(parts("(2 + 3i) + (1/3 - i)") == (q(7, 3), q(2)))
    assert(parts("(1 + i)^(-2)") == (q(0), q(-1, 2)))
  }

  "an integer power" should "equal the repeated product, over mixed denominators and negative exponents (F_0525)" in {
    val x = eval("1/3 + (2/5)*i").toOption.get
    for k <- List(-7, -2, -1, 0, 1, 2, 3, 8, 13) do
      val byProduct = (1 to math.abs(k)).foldLeft(_Rational.One: _Value)((acc, _) =>
        _ExactComplex.multiply(acc, x, GcdPolicy.Eager).get)
      val expected = if k >= 0 then byProduct else _ExactComplex.divide(_Rational.One, byProduct, GcdPolicy.Eager).get
      for policy <- List(GcdPolicy.Eager, GcdPolicy.Lazy) do
        assert(_ExactComplex.pow(x, k, policy, 1L << 20) == Some(expected), s"k = $k, $policy")
    assert(parts("(1/2 + i/2)^2") == (q(0), q(1, 2)))
  }

  it should "never pass its size budget, a negative exponent included" in {
    // (3 + 4i)^-1000 = (3 - 4i)^1000 / 25^1000: the denominator alone is 4644 bits.  Estimated from the base's
    // own parts (3 bits) it looked like 4000.
    def bits(v: _Value): Long = _ExactComplex.exactParts(v).fold(Long.MaxValue)((a, b) => math.max(a.maxBitLength, b.maxBitLength))
    val x = eval("3 + 4i").toOption.get
    for (k, budget) <- List((-1000, 4500L), (1000, 2500L), (-1000, 6000L)) do
      val r = _ExactComplex.pow(x, k, GcdPolicy.Eager, budget)
      assert(r.forall(bits(_) <= budget), s"k = $k within $budget: ${r.map(bits)} bits")
    assert(_ExactComplex.pow(x, -1000, GcdPolicy.Eager, 6000L).isDefined)
  }

  "the exact tier's readers" should "keep an exact complex or surd answer exact (F_0528)" in {
    def exactNear(r: Either[_Expression, _Value], x: Double): Boolean = r match
      case Right(v) if _Surd.isExact(v) => _Complex.parts(v).exists((re, im) => math.abs(re - x) < 1e-12 && im == 0.0)
      case _                           => false
    // damp of the real surd poles -2 ± √2: each ratio -re/|p| is exactly 1
    eval("damp(1/(s^2 + 4*s + 2), s)") match
      case Left(m: matrix._Matrix) => assert(m.elems.grouped(3).map(_(1)).forall(_ == q(1)), m)
      case other                   => fail(s"damp: $other")
    // norm of an exact complex is its exact modulus, as abs is
    assert(eval("norm(3 + 4i)") == Right(q(5)), eval("norm(3 + 4i)"))
    assert(exactNear(eval("norm([[1 + i, 1 - i]])"), 2.0), eval("norm([[1 + i, 1 - i]])"))
    // lu of a complex cell says the decomposition is over the reals
    val lu = Parser.parse("lu([[1, i], [0, 1]])", Some(30)).get.asInstanceOf[matrix._LUDecomposition]
    assert(lu.declineReason(exactEnv).exists(_.contains("is complex")), lu.declineReason(exactEnv))
  }

  it should "collapse to a rational when the imaginary part vanishes" in {
    assert(eval("i^2") == Right(q(-1)))
    assert(eval("(1 + 2i)*(1 - 2i)") == Right(q(5)))
    assert(eval("(2 + 3i) - (2 + 3i)") == Right(q(0)))
  }

  it should "leave a division by zero unevaluated" in {
    assert(eval("(1 + i)/(i - i)").isLeft)
  }

  "a negative rational to a half-integer power" should "be exact when its root is rational" in {
    assert(parts("(-4)^(1/2)") == (q(0), q(2)))
    assert(parts("(-4)^(3/2)") == (q(0), q(-8)))
    assert(parts("(-4)^(-1/2)") == (q(0), q(-1, 2)))
    assert(parts("(-9/4)^(1/2)") == (q(0), q(3, 2)))
    eval("(-2)^(1/2)") match   // i√2 is not a Gaussian rational
      case Right(c: _Complex) => assert(math.abs(c.im - math.sqrt(2)) < 1e-12 && c.re.abs < 1e-12)
      case other              => fail(s"(-2)^(1/2): $other")
  }

  "an inexact partner" should "take the Double route" in {
    eval("√2 + i") match
      case Right(c: _Complex) => assert(math.abs(c.re - math.sqrt(2)) < 1e-12 && c.im == 1.0)
      case other              => fail(s"√2 + i: $other")
    eval("exp(i)") match
      case Right(c: _Complex) => assert(math.abs(c.re - math.cos(1)) < 1e-12 && math.abs(c.im - math.sin(1)) < 1e-12)
      case other              => fail(s"exp(i): $other")
    assert(_Complex.parts(_ExactComplex.of(q(-1), q(2))) == Some((-1.0, 2.0)))
  }

  "exact off" should "keep the Double complex value" in {
    assert(eval("-1 + 2*i", exact = false) == Right(_Complex.of(-1.0, 2.0)))
    assert(eval("(1 + i)^2", exact = false).isRight)
  }

  "the printed forms" should "read back as the same value under exact on" in {
    val cases = Map("-1 + 2i" -> "(-1 + 2i)", "2*i" -> "2i", "i" -> "i", "-i" -> "-i",
                    "1/2 - i/2" -> "(1/2 - (1/2)i)", "3i/4" -> "(3/4)i")
    for (in, shown) <- cases do
      val v = eval(in).getOrElse(fail(in))
      assert(v.toString == shown, in)
      assert(eval(v.toString) == Right(v), s"$in re-read from ${v.toString}")
      v match
        case c: _ExactComplex => assert(eval(c.exact) == Right(v), s"$in re-read from ${c.exact}")
        case _                => fail(s"$in is not an exact complex: $v")
  }

  "equality" should "compare the exact parts" in {
    assert(_ExactComplex.of(q(1), q(2)) == _ExactComplex.of(q(2, 2), q(4, 2)))
    assert(_ExactComplex.of(q(1), q(2)).hashCode == _ExactComplex.of(q(2, 2), q(4, 2)).hashCode)
    assert(_ExactComplex.of(q(1), q(2)) != _ExactComplex.of(q(1), q(-2)))
    assert(_ExactComplex.of(q(3), q(0)) == q(3))
  }

  "the part functions" should "answer in the exact tier" in {
    eval("abs(-1 + 2i)") match
      case Right(s: _Surd) => assert(math.abs(s.toDouble - math.sqrt(5)) < 1e-12)
      case other           => fail(s"abs: $other")
    assert(eval("abs(3 + 4i)") == Right(q(5)))
    assert(eval("re(-1 + 2i)") == Right(q(-1)))
    assert(eval("im(-1 + 2i)") == Right(q(2)))
    assert(eval("conj(-1 + 2i)") == Right(_ExactComplex.of(q(-1), q(-2))))
    // arg on an axis or a diagonal is a multiple of pi, kept symbolic and compared through `=`
    assert(eval("arg(-1 + i)").isLeft)
    assert(eval("arg(-1 + i) = 3*pi/4") == Right(_Bool(true)))
    assert(eval("arg(2i) = pi/2") == Right(_Bool(true)))
    eval("arg(-1 + 2i)") match
      case Right(_Number(d)) => assert(math.abs(d - math.atan2(2, -1)) < 1e-12)
      case other             => fail(s"arg off the axes: $other")
  }

  "a derivative of an exact complex constant" should "be exact" in {
    assert(eval("derive(i*x, x)") == Right(_ExactComplex.I))
  }

  "a power past the exact budget" should "stay unevaluated" in {
    assert(eval("(1 + i)^10000000").isLeft)
  }
