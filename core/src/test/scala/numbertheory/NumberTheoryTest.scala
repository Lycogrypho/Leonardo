package it.grypho.scala.leonardo
package numbertheory

import org.scalatest.flatspec.AnyFlatSpec

import core.*
import parser.Parser

/** F_0005: the number-theory kernels and the node that calls them.  The expected values are published ones
 *  (OEIS, DLMF) or recomputed by the definition. */
class NumberTheoryTest extends AnyFlatSpec:

  private val env = Environment()

  private def exactly(s: String): String =
    Parser.parse(s, Some(Environment.DefaultWorkingPrecision)).get.eval(env.withExactMode(true)).toExpression.toString

  private def decimal(s: String): _Expression = Parser.parse(s).get.eval(env).toExpression

  private def got[A](r: Either[NumberTheoryFailure, A]): A = r.fold(w => fail(w.reason), identity)

  private def refused(s: String): String =
    val exactCall = Parser.parse(s, Some(Environment.DefaultWorkingPrecision)).get.asInstanceOf[_NumberTheory]
    val here      = env.withExactMode(true)
    assert(exactCall.eval(here) == Left(exactCall), s)
    exactCall.declineReason(here).getOrElse(fail(s"$s gives no reason"))

  // --- divisibility ---

  "gcd and lcm" should "answer for any number of arguments, non-negative" in
  {
    assert(exactly("gcd(84, 30)") == "6")
    assert(exactly("gcd(-84, 30, 9)") == "3")
    assert(exactly("gcd(0, 0)") == "0" && exactly("gcd(0, -7)") == "7")
    assert(exactly("lcm(4, 6, 10)") == "60" && exactly("lcm(-4, 6)") == "12" && exactly("lcm(5, 0)") == "0")
  }

  it should "satisfy gcd(a, b)·lcm(a, b) = |a·b|" in
  {
    val random = scala.util.Random(5)
    for _ <- 1 to 200 do
      val (a, b) = (BigInt(60, random) + 1, BigInt(50, random) + 1)
      assert(got(greatestCommonDivisor(Vector(a, b), env)) * got(leastCommonMultiple(Vector(a, b), env)) == a * b)
  }

  "modinv" should "invert, or say what the numbers share" in
  {
    assert(exactly("modinv(3, 11)") == "4" && exactly("modinv(-3, 11)") == "7" && exactly("modinv(5, 1)") == "0")
    assert(refused("modinv(6, 9)").contains("share the factor 3"))
    assert(refused("modinv(3, 0)").contains("at least 1"))
  }

  "crt" should "solve congruences, coprime or not" in
  {
    assert(exactly("crt([[2, 3, 2]], [[3, 5, 7]])") == "23")
    assert(exactly("crt([[2], [3], [2]], [[3], [5], [7]])") == "23")
    assert(exactly("crt([[3, 5]], [[4, 6]])") == "11")
    assert(exactly("crt([[-1]], [[7]])") == "6")
    assert(refused("crt([[1, 2]], [[4, 6]])").contains("no whole number"))
    assert(refused("crt([[1, 2]], [[4, 6, 5]])").contains("2 remainders for 3 moduli"))
    assert(refused("crt([[1]], [[0]])").contains("at least 1"))
  }

  it should "agree with a search on small random systems" in
  {
    val random = scala.util.Random(23)
    for _ <- 1 to 200 do
      val ms    = Vector.fill(3)(BigInt(random.nextInt(12) + 1))
      val rs    = ms.map(_ => BigInt(random.nextInt(20) - 5))
      val found = (0 until 12 * 11 * 12).find(x => rs.zip(ms).forall((r, m) => (r - x).mod(m).signum == 0))
      assert(chineseRemainder(rs, ms, env).toOption == found.map(BigInt(_)), s"$rs mod $ms")
  }

  // --- primes ---

  "isprime" should "agree with trial division up to 5000" in
  {
    def byDefinition(n: Int) = n > 1 && (2 to math.sqrt(n.toDouble).toInt).forall(n % _ != 0)
    for n <- -3 to 5000 do assert(got(isPrime(n, env)) == byDefinition(n), n)
  }

  it should "decide large numbers and refuse what it cannot prove" in
  {
    assert(exactly("isprime(2^61 - 1)") == "true")
    assert(exactly("isprime(3215031751)") == "false")            // a strong pseudoprime to 2, 3, 5 and 7
    assert(exactly("isprime(3825123056546413051)") == "false")   // and one to the first nine primes
    assert(exactly("isprime(2^89 - 3)") == "false")
    assert(refused("isprime(2^89 - 1)").contains("proves primality only below"))
  }

  "factorint" should "give ascending rows of primes and exponents" in
  {
    assert(exactly("factorint(360)") == "[[2, 3], [3, 2], [5, 1]]")
    assert(exactly("factorint(97)") == "[[97, 1]]")
    assert(exactly("factorint(1000003^2)") == "[[1000003, 2]]")
    assert(exactly("factorint(2^67 - 1)") == "[[193707721, 1], [761838257287, 1]]")
    assert(refused("factorint(1)").contains("at least 2"))
    assert(refused("factorint(5/2)").contains("not a whole number"))
  }

  it should "multiply back to the number, every factor prime" in
  {
    val random = scala.util.Random(360)
    for _ <- 1 to 150 do
      val n  = BigInt(44, random) + 2
      val fs = got(factorise(n, env))
      assert(fs.map((p, k) => p.pow(k)).product == n && fs.forall((p, _) => got(isPrime(p, env))), n)
  }

  it should "stop on a product of two large primes" in
  {
    assert(exactly("factorint(10000000019*9999999967)") == "[[9999999967, 1], [10000000019, 1]]")
    assert(refused("factorint(1000000000039*1000000000061)").contains("MaxNumberTheoryWork"))
  }

  it should "divide a high power of a small prime out within the budget (F_0563)" in
  {
    assert(got(factorise(BigInt(2).pow(200000), env)) == Vector((BigInt(2), 200000)))
    assert(got(factorise(BigInt(6).pow(20000) * 7, env)) == Vector((BigInt(2), 20000), (BigInt(3), 20000), (BigInt(7), 1)))
    for k <- 1 to 40 do assert(got(factorise(BigInt(3).pow(k) * 10, env))(1) == (BigInt(3), k))
    assert(factorise(BigInt(3).pow(200000), env).isLeft)   // what is charged now
    assert(modularInverse(BigInt(3).pow(100000), BigInt(5).pow(70000), env).isLeft)
    assert(modularInverse(2, BigInt(3).pow(100000), env).isLeft)   // the modulus alone sets the cost
    assert(got(modularInverse(1, BigInt(3).pow(100000), env)) == BigInt(1))
  }

  "totient" should "count the numbers coprime to n" in
  {
    assert(exactly("totient(1)") == "1" && exactly("totient(360)") == "96" && exactly("totient(2^61 - 1)") == "2305843009213693950")
    for n <- 1 to 300 do
      assert(got(eulerTotient(n, env)) == BigInt((1 to n).count(k => BigInt(k).gcd(n) == BigInt(1))), n)
  }

  "primepi" should "count the primes up to any real number" in
  {
    assert(exactly("primepi(10^6)") == "78498" && exactly("primepi(10^9)") == "50847534")
    assert(exactly("primepi(1)") == "0" && exactly("primepi(-5)") == "0" && exactly("primepi(2)") == "1")
    assert(exactly("primepi(21/2)") == "4" && decimal("primepi(10.5)") == _Number(4))
    assert(exactly("primepi(10*2^(1/2))") == "6" && exactly("primepi(10*pi)") == "11")   // F_0563: exact irrationals
    assert(Parser.parse("primepi(x + 1/2)").get.eval(env).toExpression.toString == "primepi((x + 0.5))")
    val counts = (1 to 3000).scanLeft(0)((c, n) => if got(isPrime(n, env)) then c + 1 else c)
    for n <- 0 to 3000 do assert(got(primeCount(n, env)) == BigInt(counts(n)), n)
    assert(refused("primepi(10^12)").contains("MaxPrimeCount"))
  }

  // --- fractions ---

  "cfrac" should "give the partial quotients of a fraction" in
  {
    assert(exactly("cfrac(415/93)") == "[[4, 2, 6, 7]]" && exactly("cfrac(5)") == "[[5]]")
    assert(exactly("cfrac(-7/3)") == "[[-3, 1, 2]]" && exactly("cfrac(0)") == "[[0]]")
    assert(refused("cfrac(2^(1/2))").contains("irrational"))
  }

  it should "read a decimal as the fraction it stands for" in
  {
    assert(decimal("cfrac(415/93)") == decimal("[[4, 2, 6, 7]]"))
    assert(decimal("cfrac(0.1)") == decimal("[[0, 10]]"))
  }

  it should "refuse a decimal whose quotients pass 2^53 (F_0563)" in
  {
    for s <- List("cfrac(1e300)", "cfrac(1e-300)") do
      val call = Parser.parse(s).get.asInstanceOf[_NumberTheory]
      assert(call.eval(env) == Left(call) && call.declineReason(env).exists(_.contains("exact on")), s)
  }

  "farey" should "list the fractions in order, each in lowest terms" in
  {
    assert(exactly("farey(5)") == "[[0, 1/5, 1/4, 1/3, 2/5, 1/2, 3/5, 2/3, 3/4, 4/5, 1]]")
    assert(exactly("farey(1)") == "[[0, 1]]")
    val seven = got(fareySequence(7, env))
    assert(seven == (for d <- 1 to 7; n <- 0 to d if BigInt(n).gcd(d) == BigInt(1) yield (BigInt(n), BigInt(d)))
      .sortBy((n, d) => n.toDouble / d.toDouble).toVector)
    assert(refused("farey(60)").contains("MaxTabulateTerms") && refused("farey(0)").contains("at least 1"))
  }

  // --- sequences ---

  "bernoulli" should "be exact, with B(1) = -1/2" in
  {
    assert(exactly("bernoulli(0)") == "1" && exactly("bernoulli(1)") == exactly("-1/2") && exactly("bernoulli(7)") == "0")
    assert(exactly("bernoulli(2)") == "1/6" && exactly("bernoulli(12)") == exactly("-691/2730"))
    assert(got(bernoulliNumber(30, env)) == (BigInt("8615841276005"), BigInt(14322)))
  }

  it should "satisfy its defining recurrence" in
  {
    def b(k: Int): _Rational = got(bernoulliNumber(k, env)) match
      case (n, d) => _Rational(n).divide(_Rational(d)).get
    for m <- 1 to 30 do
      val total = (0 to m).map(k => _Rational(scalar.binomExact(m + 1, k).get).multiply(b(k))).reduce(_.add(_))
      assert(total.isZero, m)
  }

  "stirling1 and stirling2" should "agree with the tables, the first kind signed" in
  {
    assert((0 to 5).map(k => got(stirlingFirst(5, k, env)).toInt) == Seq(0, 24, -50, 35, -10, 1))
    assert((0 to 5).map(k => got(stirlingSecond(5, k, env)).toInt) == Seq(0, 1, 15, 25, 10, 1))
    assert(exactly("stirling1(0, 0)") == "1" && exactly("stirling2(3, 4)") == "0")
    assert(exactly("stirling2(10, 5)") == "42525" && exactly("stirling1(10, 3)") == exactly("-1172700"))
  }

  it should "be inverse matrices of each other" in
  {
    for n <- 0 to 12; k <- 0 to 12 do
      val cell = (0 to 12).map(j => got(stirlingFirst(n, j, env)) * got(stirlingSecond(j, k, env))).sum
      assert(cell == BigInt(if n == k then 1 else 0), s"($n, $k)")
  }

  "bell" should "add up a row of stirling2" in
  {
    assert(exactly("bell(0)") == "1" && exactly("bell(10)") == "115975")
    for n <- 0 to 40 do
      assert(got(bellNumber(n, env)) == (0 to n).map(k => got(stirlingSecond(n, k, env))).sum, n)
  }

  "partitions" should "agree with the published values" in
  {
    assert((0 to 10).map(n => got(partitionCount(n, env)).toInt) == Seq(1, 1, 2, 3, 5, 7, 11, 15, 22, 30, 42))
    assert(exactly("partitions(100)") == "190569292" && exactly("partitions(1000)") == "24061467864032622473692149727991")
  }

  // --- the node ---

  "a call" should "keep the tier of its arguments" in
  {
    assert(decimal("gcd(84, 30)") == _Number(6) && decimal("gcd(84, 30)").isInstanceOf[_Number])
    assert(decimal("factorint(12)") == decimal("[[2, 2], [3, 1]]"))
    assert(decimal("bernoulli(2)") == _Number(1.0 / 6))
  }

  it should "refuse a decimal that no longer says which whole number is meant" in
  {
    val call = Parser.parse("isprime(2^61 - 1)").get.asInstanceOf[_NumberTheory]
    assert(call.eval(env) == Left(call))
    assert(call.declineReason(env).exists(_.contains("exact on")))
  }

  it should "be a constant to derive when the variable is not in it (F_0563)" in
  {
    val x = _Variable("x")
    for s <- List("gcd(n, 6)", "crt([[1, n]], [[3, 5]])", "bell(4)") do
      assert(scalar.derive(Parser.parse(s).get, x) == _Number(0), s)
    val rows = Parser.parse("factorint(n)").get          // a matrix, whose derivative is not the number 0
    assert(scalar.derive(rows, x) == scalar._Derivative(rows, x))
  }

  it should "name a long number by its length in the reason (F_0563)" in
  {
    val why = refused("isprime(2^521 - 1)")
    assert(why.contains("a number of 157 digits") && why.length < 200, why)
  }

  it should "wait for a free name and then answer" in
  {
    val call = Parser.parse("gcd(n, 30)").get.asInstanceOf[_NumberTheory]
    assert(call.eval(env).isLeft && call.declineReason(env).isEmpty)
    assert(call.eval(env.withBinding("n", _Number(84))) == Right(_Number(6)))
    assert(decimal("tabulate(partitions(k), k, 0, 5)").eval(env).toExpression == decimal("[[1, 1, 2, 3, 5, 7]]"))
  }

  it should "be read back from its own text" in
  {
    for s <- List("gcd(n, 30, 4)", "modinv(a, m)", "crt([[a, 1]], [[3, 5]])", "factorint(n)", "stirling2(n, k)") do
      val e = Parser.parse(s).get
      assert(Parser.parse(e.toString).get == e, s)
  }

  it should "be a parse error with the wrong number of arguments" in
  {
    for s <- List("gcd(4)", "modinv(3)", "isprime(3, 5)", "crt([[1]])", "bell(1, 2)") do
      assert(!Parser.parse(s).successful, s)
  }
