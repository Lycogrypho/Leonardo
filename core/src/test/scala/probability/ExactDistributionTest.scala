package it.grypho.scala.leonardo
package probability

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0534 (Leonardo_Training/L_0144): under `exact on` a distribution with exact parameters stays exact, and the
 *  discrete families and the uniform answer their queries and moments as exact rationals. */
class ExactDistributionTest extends AnyFlatSpec:

  private val exactEnv = new Environment(exactMode = true)

  private def eval(s: String, env: Environment = exactEnv, exact: Boolean = true): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(env)

  private def rational(s: String, env: Environment = exactEnv): _Rational = eval(s, env) match
    case Right(r: _Rational) => r
    case other               => fail(s"$s gave $other")

  private def q(n: Int, d: Int = 1): _Rational = _Rational.of(BigInt(n), BigInt(d)).get

  private def exactDist(s: String): _ExactDistribution = eval(s) match
    case Right(d: _ExactDistribution) => d
    case other                        => fail(s"$s gave $other")

  /** The value as a `Double`, whatever exact or decimal tier it came in. */
  private def reading(s: String, env: Environment = exactEnv): Double = eval(s, env) match
    case Right(r: _Rational) => r.toDouble
    case Right(_Number(d))   => d
    case other               => fail(s"$s gave $other")

  private def close(a: Double, b: Double): Boolean = math.abs(a - b) <= 1e-12 * math.max(1.0, math.abs(b))

  "a distribution with exact parameters" should "stay exact and print as written" in {
    val b = exactDist("binomial(10, 1/2)")
    assert(b.kind == DistKind.Binomial && b.params == Vector(q(10), q(1, 2)))
    assert(b.toString == "binomial(10, 1/2)")
    assert(exactDist("uniform(-1/2, 3)").toString == "uniform(-1/2, 3)")
    for s <- List("binomial(10, 1/2)", "geometric(1/4)", "hypergeometric(20, 7, 5)", "uniform(-1/2, 3)",
                  "poisson(2)", "exponential(1/3)") do
      val d = exactDist(s)
      assert(exactDist(d.toString) == d, s)
  }

  it should "leave a family with no exact kernel, and every Double parameter, as before" in {
    assert(eval("normal(0, 1)").exists(_.isInstanceOf[_Distribution]))
    assert(eval("studentt(3)").exists(_.isInstanceOf[_Distribution]))
    assert(eval("binomial(10, 0.5)", new Environment(), exact = false).exists(_.isInstanceOf[_Distribution]))
    assert(eval("binomial(10, 1/2)", new Environment(), exact = false).exists(_.isInstanceOf[_Distribution]))
  }

  it should "refuse parameters outside the family's domain, as the Double factory does" in {
    for s <- List("binomial(10, 3/2)", "binomial(5/2, 1/2)", "geometric(0)", "uniform(1, 1)", "poisson(-1)",
                  "hypergeometric(5, 7, 2)") do
      assert(eval(s).isLeft, s)
    assert(_ExactDistribution.of(DistKind.Normal, Vector(q(0), q(1))).isEmpty)
  }

  "the binomial" should "answer pdf, cdf, prob, quantile and its moments exactly" in {
    assert(rational("pdf(binomial(10, 1/2), 3)") == q(15, 128))
    assert(rational("pdf(binomial(10, 1/2), 5/2)") == q(0))
    assert(rational("pdf(binomial(10, 1/2), 11)") == q(0))
    assert(rational("cdf(binomial(10, 1/2), 2)") == q(7, 128))
    assert(rational("cdf(binomial(10, 1/2), 5/2)") == q(7, 128))
    assert(rational("prob(binomial(10, 1/2), 2, 4)") == q(375, 1024))
    assert(rational("quantile(binomial(10, 1/2), 1/2)") == q(5))
    assert(rational("expect(binomial(10, 1/2))") == q(5))
    assert(rational("variance(binomial(10, 1/2))") == q(5, 2))
    assert(rational("pdf(binomial(3, 1/3), 1)") == q(4, 9))
  }

  "the geometric and the hypergeometric" should "answer exactly" in {
    assert(rational("pdf(geometric(1/4), 3)") == q(9, 64))
    assert(rational("cdf(geometric(1/4), 2)") == q(7, 16))
    assert(rational("expect(geometric(1/4))") == q(4))
    assert(rational("variance(geometric(1/4))") == q(12))
    assert(rational("quantile(geometric(1/4), 7/16)") == q(2))
    assert(rational("variance(hypergeometric(20, 7, 5))") == q(273, 304))
    assert(rational("expect(hypergeometric(20, 7, 5))") == q(7, 4))
    // C(7,2)·C(13,3)/C(20,5) = 21·286/15504
    assert(rational("pdf(hypergeometric(20, 7, 5), 2)") == q(21 * 286, 15504))
    val total = (0 to 5).map(k => rational(s"pdf(hypergeometric(20, 7, 5), $k)")).reduce(_.add(_))
    assert(total == q(1))
    assert(rational("cdf(hypergeometric(20, 7, 5), 5)") == q(1))
  }

  "the uniform" should "answer exactly" in {
    assert(rational("pdf(uniform(0, 3), 1)") == q(1, 3))
    assert(rational("pdf(uniform(0, 3), 4)") == q(0))
    assert(rational("cdf(uniform(0, 3), 1)") == q(1, 3))
    assert(rational("prob(uniform(0, 3), 1/2, 5)") == q(5, 6))
    assert(rational("quantile(uniform(0, 3), 1/4)") == q(3, 4))
    assert(rational("expect(uniform(0, 3))") == q(3, 2))
    assert(rational("variance(uniform(0, 3))") == q(3, 4))
  }

  "the poisson and the exponential" should "answer their closed forms at the working precision" in {
    val pois = _Distribution.of(DistKind.Poisson, Vector(2.0)).get
    assert(close(reading("pdf(poisson(2), 3)"), pois.pdf(3.0).get))
    assert(close(reading("cdf(poisson(2), 3)"), pois.cdf(3.0).get))
    assert(close(reading("prob(poisson(2), 1, 3)"), pois.probability(1.0, 3.0).get))
    assert(eval("pdf(poisson(2), 3)").exists(_.isInstanceOf[_Rational]))
    assert(rational("expect(poisson(2))") == q(2) && rational("variance(poisson(2))") == q(2))
    assert(rational("pdf(poisson(2), 1/2)") == q(0))
    val ex = _Distribution.of(DistKind.Exponential, Vector(1.0 / 3.0)).get
    assert(close(reading("pdf(exponential(1/3), 1)"), ex.pdf(1.0).get))
    assert(close(reading("cdf(exponential(1/3), 1)"), ex.cdf(1.0).get))
    assert(close(reading("prob(exponential(1/3), 1, 2)"), ex.probability(1.0, 2.0).get))
    assert(close(reading("quantile(exponential(1/3), 1/2)"), 3.0 * math.log(2.0)))
    assert(eval("cdf(exponential(1/3), 1)").exists(_.isInstanceOf[_Rational]))
    assert(rational("cdf(exponential(1/3), -1)") == q(0))
    assert(rational("expect(exponential(1/3))") == q(3) && rational("variance(exponential(1/3))") == q(9))
  }

  "a random variable bound to an exact distribution" should "answer predicates and linear moments exactly" in {
    val env = exactEnv.withBinding("X", exactDist("binomial(10, 1/2)"))
    assert(rational("prob(X < 3)", env) == q(7, 128))
    assert(rational("prob(X <= 2)", env) == q(7, 128))
    assert(rational("prob(X > 1 and X < 5)", env) == q(375, 1024))
    assert(rational("prob(X == 3)", env) == q(15, 128))
    assert(rational("prob(X != 3)", env) == q(113, 128))
    assert(rational("expect(2*X + 3, X)", env) == q(13))
    assert(rational("variance(2*X + 3, X)", env) == q(10))
    val u = exactEnv.withBinding("U", exactDist("uniform(0, 4)"))
    assert(rational("prob(U < 1)", u) == q(1, 4))
    assert(rational("prob(U == 1)", u) == q(0))
  }

  it should "still be read by the Double paths" in {
    val env = exactEnv.withBinding("Y", exactDist("poisson(2)"))
    assert(close(reading("prob(Y < 3)", env), _Distribution.of(DistKind.Poisson, Vector(2.0)).get.cdf(2.0).get))
    // A family with no exact kernel for the query answers in decimals as before.
    assert(eval("quantile(poisson(2), 1/2)").isRight)
  }

  // F_0537: the exact kernels charge their work; past the cap the Double view answers, never a freeze.
  "an exact kernel" should "answer far in the poisson's tail without freezing" in {
    // ran for minutes before F_0537: 10⁴ fractions with growing denominators, unbudgeted
    assert(close(reading("cdf(poisson(2), 9999)"), 1.0))
    assert(close(reading("cdf(poisson(7/3), 3000)"), 1.0))
    val pois = _Distribution.of(DistKind.Poisson, Vector(7.0 / 3)).get
    assert(close(reading("cdf(poisson(7/3), 4)"), pois.cdf(4.0).get))
    assert(close(reading("prob(poisson(7/3), 2, 5)"), pois.probability(2.0, 5.0).get))
  }

  it should "leave a query past its work cap to the Double view" in {
    val tight = exactEnv.withLimit(Limit.MaxExactDistributionWork, 10)
    assert(rational("cdf(binomial(10, 1/2), 3)") == q(11, 64))
    for s <- List("cdf(binomial(10, 1/2), 3)", "cdf(hypergeometric(20, 7, 12), 4)", "cdf(geometric(1/3), 40)",
                  "quantile(binomial(10, 1/2), 1/3)") do
      eval(s, tight) match
        case Right(_: _Rational) => fail(s"$s stayed exact past the cap")
        case Right(_Number(d))   => assert(close(d, reading(s, exactEnv)), s)
        case other               => fail(s"$s gave $other")
  }

  // F_0538 (Leonardo_Training/L_0148): the square of a symbolic scale is built in the session's tier.
  "the moments of a linear form" should "square a symbolic scale exactly" in {
    val env = exactEnv.withBinding("C", exactDist("uniform(10, 20)"))
    val form = eval("variance(a*C + b, C)", env) match
      case Left(x)  => x
      case other    => fail(s"gave $other")
    // a^2.0 with a = 3 would give the decimal 75.0
    assert(form.eval(env.withBinding("a", q(3)).withBinding("b", q(1))) == Right(q(75)))
  }

  // F_0539 (Leonardo_Training/L_0150): the root of an exact variance is exact.
  "stddev of an exact distribution" should "be the exact root of its variance" in {
    assert(rational("stddev(exponential(2))") == q(1, 2))
    assert(rational("stddev(exponential(1/2))") == q(2))
    eval("stddev(binomial(10, 1/2))") match
      case Right(s) => assert(_Surd.isExact(s) && close(s match { case _Number(d) => d; case _ => Double.NaN },
                                                       math.sqrt(2.5)), s.toString)
      case other    => fail(s"gave $other")
    assert(eval("stddev(exponential(2))", new Environment(), exact = false) == Right(_Number(0.5)))
  }

  // F_0540 (Leonardo_Training/L_0149): linearity of expectation over several random variables.
  "expect of a sum of random variables" should "answer by linearity, and variance stay as written" in {
    val env = exactEnv.withBinding("X", exactDist("binomial(10, 1/2)")).withBinding("Y", exactDist("poisson(7)"))
    assert(rational("expect(X + Y, X)", env) == q(12))
    assert(rational("expect(2*X - Y/7 + 1, X)", env) == q(10))
    assert(eval("variance(X + Y, X)", env).isLeft)
    assert(eval("expect(X*Y, X)", env).isLeft)
  }
