package it.grypho.scala.leonardo
package numbertheory

import core.*


/** Why a number-theory kernel gives no answer. */
enum NumberTheoryFailure:
  /** The arguments are outside the function's domain; `detail` says how. */
  case InvalidInput(detail: String)
  /** `a` has no inverse modulo `m`: they share the factor `gcd`. */
  case NotInvertible(gcd: BigInt)
  /** The congruences contradict each other. */
  case Inconsistent
  /** `n` passes the primality test, which proves nothing for a number this large. */
  case PrimalityUnproven(n: BigInt)
  /** The work passed `limit`. */
  case OverBudget(limit: Limit)

  /** The reason in prose, as the REPL prints it. */
  def reason: String = this match
    case InvalidInput(detail)  => detail
    case NotInvertible(g)      => s"the number and the modulus share the factor $g, so there is no inverse"
    case Inconsistent          => "no whole number satisfies all the congruences"
    case PrimalityUnproven(n)  =>
      val digits = n.toString
      val named  = if digits.length <= 40 then digits else s"a number of ${digits.length} digits"
      s"$named passes the primality test, which proves primality only below $ProvenBelow"
    case OverBudget(limit)     => s"the work passes the limit $limit"


/** The work one call has done, in 32-bit-word operations, against `Limit.MaxNumberTheoryWork`. */
private[numbertheory] final class Meter(env: Environment):
  private val cap   = env.limits(Limit.MaxNumberTheoryWork)
  private var spent = 0L

  /** Charges `work`; `false` once the budget is passed. */
  def spend(work: Long): Boolean =
    spent = if work > cap - spent then cap + 1 else spent + work
    spent <= cap

  /** Charges `steps` operations quadratic in the size of `n`, a product or a remainder. */
  def quadratic(n: BigInt, steps: Long = 1): Boolean =
    val w = words(n)
    if w > 1000000L then spend(cap + 1) else spend(steps * (w * w + Meter.Product))

  /** Charges `steps` products of `a` and `b`. */
  def pair(a: BigInt, b: BigInt, steps: Long): Boolean = spend(steps * (words(a) * words(b) + Meter.Product))

  /** Charges an operation linear in the size of `n`, a sum or a product by a small number. */
  def linear(n: BigInt): Boolean = spend(words(n) + Meter.Call)

private object Meter:
  /** What a `BigInt` sum costs besides its words: the call and the allocation. */
  val Call = 20L
  /** The same for a product or a remainder.  With these two, one unit takes about 10 ns on Node whatever the
   *  kernel. */
  val Product = 50L
  /** What a gcd costs on Node, in products of its two numbers. */
  val Gcd = 6L
  /** What a modular inverse costs there, in squares of the modulus, however small the other number is. */
  val Inverse = 24L

private def words(n: BigInt): Long = n.bitLength / 32 + 1

private val Spent: Left[NumberTheoryFailure, Nothing] = Left(NumberTheoryFailure.OverBudget(Limit.MaxNumberTheoryWork))

private def invalid(detail: String): Left[NumberTheoryFailure, Nothing] = Left(NumberTheoryFailure.InvalidInput(detail))

private val One  = BigInt(1)
private val Zero = BigInt(0)


// ── divisibility ──

/** The greatest common divisor, non-negative; `gcd(0, 0)` is `0`.
 *  @param ns  the numbers
 *  @param env the budgets
 *  @return the divisor, or why it was not computed */
def greatestCommonDivisor(ns: Vector[BigInt], env: Environment): Either[NumberTheoryFailure, BigInt] =
  val meter = Meter(env)
  ns.foldLeft[Either[NumberTheoryFailure, BigInt]](Right(Zero)) { (acc, n) =>
    acc.flatMap(g => if meter.pair(g, n, Meter.Gcd) then Right(g.gcd(n)) else Spent)
  }

/** The least common multiple, non-negative; `0` when one of the numbers is.
 *  @param ns  the numbers
 *  @param env the budgets
 *  @return the multiple, or why it was not computed */
def leastCommonMultiple(ns: Vector[BigInt], env: Environment): Either[NumberTheoryFailure, BigInt] =
  val meter = Meter(env)
  ns.foldLeft[Either[NumberTheoryFailure, BigInt]](Right(One)) { (acc, n) =>
    acc.flatMap { l =>
      if l.signum == 0 || n.signum == 0 then Right(Zero)
      else if meter.pair(l, n, Meter.Gcd + 2) then Right(l / l.gcd(n) * n.abs)
      else Spent
    }
  }

/** The inverse of `a` modulo `m`, in `0 until m`.
 *  @param a   the number
 *  @param m   the modulus, at least 1
 *  @param env the budgets
 *  @return the inverse, or why there is none */
def modularInverse(a: BigInt, m: BigInt, env: Environment): Either[NumberTheoryFailure, BigInt] =
  if m.signum <= 0 then invalid("the modulus must be at least 1")
  else
    val meter = Meter(env)
    if !meter.pair(a, m, 2) then Spent else inverseMod(a.mod(m), m, meter)

/** The inverse of `a` modulo `m`, for `a` in `0 until m`. */
private def inverseMod(a: BigInt, m: BigInt, meter: Meter): Either[NumberTheoryFailure, BigInt] =
  if m == One then Right(Zero)
  else if a == One then Right(One)
  else if !meter.pair(a, m, Meter.Gcd) then Spent
  else
    val g = a.gcd(m)
    if g != One then Left(NumberTheoryFailure.NotInvertible(g))
    else if !meter.quadratic(m, Meter.Inverse) then Spent
    else Right(a.modInverse(m))

/** The smallest non-negative `x` with `x ≡ rᵢ (mod mᵢ)` for every `i`.  The moduli need not be coprime: two
 *  that share a factor are accepted when their residues agree on it.
 *  @param residues the remainders
 *  @param moduli   the moduli, as many, each at least 1
 *  @param env      the budgets
 *  @return the solution, unique modulo the moduli's least common multiple, or why there is none */
def chineseRemainder(residues: Vector[BigInt], moduli: Vector[BigInt],
                     env: Environment): Either[NumberTheoryFailure, BigInt] =
  val meter = Meter(env)
  if residues.size != moduli.size then invalid(s"there are ${residues.size} remainders for ${moduli.size} moduli")
  else if moduli.exists(_.signum <= 0) then invalid("every modulus must be at least 1")
  else
    // (x, m) stands for every number that is x modulo m
    residues.zip(moduli).foldLeft[Either[NumberTheoryFailure, (BigInt, BigInt)]](Right((Zero, One))) {
      case (acc, (r, m2)) => acc.flatMap { (x, m1) =>
        if !meter.pair(m1, m2, Meter.Gcd + 6) || !meter.pair(r, m2, 2) then Spent
        else
          val g    = m1.gcd(m2)
          val step = m2 / g
          if (r - x).mod(g).signum != 0 then Left(NumberTheoryFailure.Inconsistent)
          else inverseMod((m1 / g).mod(step), step, meter).map { inv =>
            val merged = m1 * step
            ((x + m1 * (((r - x) / g * inv).mod(step))).mod(merged), merged)
          }
      }
    }.map(_._1)


// ── primes ──

/** Below this, a number that passes Miller–Rabin for the first thirteen primes is prime (Sorenson and
 *  Webster, 2015). */
private val ProvenBelow: BigInt = BigInt("3317044064679887385961981")

private val Witnesses: Vector[BigInt] = Vector(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41).map(BigInt(_))

/** The primes below 1000, divided out before any other method. */
private val SmallPrimes: Vector[Int] =
  (2 until 1000).filter(n => (2 to math.sqrt(n.toDouble).toInt).forall(n % _ != 0)).toVector

/** Whether `n` is prime.  A number below 2 is not.
 *
 *  Certain in both directions: `Right(false)` has a witness, `Right(true)` is a theorem below
 *  `3.3·10^24`, and a larger number that no witness refutes is a `Left`.
 *
 *  @param n   the number
 *  @param env the budgets
 *  @return the verdict, or why there is none */
def isPrime(n: BigInt, env: Environment): Either[NumberTheoryFailure, Boolean] = primality(n, Meter(env))

private def primality(n: BigInt, meter: Meter): Either[NumberTheoryFailure, Boolean] =
  if n < 2 then Right(false)
  else if !meter.spend(SmallPrimes.size * words(n)) then Spent
  else SmallPrimes.find(p => (n % p).signum == 0) match
    case Some(p)                    => Right(n == BigInt(p))
    case None if n < 1000L * 1000L => Right(true)
    case None =>
      val twos = (n - 1).lowestSetBit
      val odd  = (n - 1) >> twos
      def refutes(a: BigInt): Boolean =
        val x = a.modPow(odd, n)
        x != One && !Iterator.iterate(x)(y => y * y % n).take(twos).contains(n - 1)
      @annotation.tailrec
      def test(left: List[BigInt]): Either[NumberTheoryFailure, Boolean] = left match
        case Nil => if n < ProvenBelow then Right(true) else Left(NumberTheoryFailure.PrimalityUnproven(n))
        case a :: rest =>
          if !meter.quadratic(n, n.bitLength.toLong) then Spent
          else if refutes(a) then Right(false)
          else test(rest)
      test(Witnesses.toList)

/** The prime factors of `n` with their exponents, ascending.
 *
 *  Small primes first, then Pollard's rho in Brent's form on what is left, every factor proven prime.
 *  The time grows with the square root of the second largest prime, which is what the budget stops.
 *
 *  @param n   the number, at least 2
 *  @param env the budgets
 *  @return the pairs `(prime, exponent)`, or why the factorisation is not complete */
def factorise(n: BigInt, env: Environment): Either[NumberTheoryFailure, Vector[(BigInt, Int)]] =
  if n < 2 then invalid("only a whole number of at least 2 has prime factors")
  else
    val meter = Meter(env)
    val twos  = n.lowestSetBit
    // what is left of n, and the powers found so far
    type Split = (BigInt, Vector[(BigInt, Int)])
    val odd: Split = (n >> twos, if twos > 0 then Vector((BigInt(2), twos)) else Vector.empty)
    SmallPrimes.tail.foldLeft[Either[NumberTheoryFailure, Split]](Right(odd)) { (acc, p) =>
      acc.flatMap { (m, found) =>
        divideOut(m, p, meter).map((left, k) => (left, if k > 0 then found :+ (BigInt(p), k) else found))
      }
    }.flatMap { (rest, small) =>
      primesOf(rest, meter).map(large => small ++ large.groupBy(identity).map((p, ps) => (p, ps.size)).toVector.sortBy(_._1))
    }

/** `n` without its factors `p`, and how many there were, by trying `p`, `p²`, `p⁴`, … in turn: a high power costs a few
 *  divisions of its own size, not one for each factor. */
private def divideOut(n: BigInt, p: BigInt, meter: Meter): Either[NumberTheoryFailure, (BigInt, Int)] =
  if !meter.spend(2 * (words(n) * words(p) + Meter.Product)) then Spent
  else if (n % p).signum != 0 then Right((n, 0))
  else divideOut(n / p, p * p, meter).map { (rest, k) =>
    if (rest % p).signum == 0 then (rest / p, 2 * k + 2) else (rest, 2 * k + 1)
  }

/** The primes of `n`, repeated, none of them below 1000. */
private def primesOf(n: BigInt, meter: Meter): Either[NumberTheoryFailure, Vector[BigInt]] =
  if n == One then Right(Vector.empty)
  else primality(n, meter).flatMap { prime =>
    if prime then Right(Vector(n))
    else
      for
        d <- divisor(n, meter)
        a <- primesOf(d, meter)
        b <- primesOf(n / d, meter)
      yield a ++ b
  }

/** A proper divisor of the composite `n`: its square root when it is a square, which rho finds badly, else
 *  by rho, one constant after another until one works. */
private def divisor(n: BigInt, meter: Meter): Either[NumberTheoryFailure, BigInt] =
  val root = _Surd.isqrt(n)
  if root * root == n then Right(root)
  else
    LazyList.from(1).map(c => rho(n, BigInt(c), meter)).collectFirst {
      case Left(w)        => Left(w)
      case Right(Some(d)) => Right(d)
    }.getOrElse(Spent)

/** Pollard's rho with Brent's cycle search: the differences are multiplied together and one gcd is taken
 *  for 64 of them.  `Right(None)` when this constant only finds `n` itself. */
private def rho(n: BigInt, c: BigInt, meter: Meter): Either[NumberTheoryFailure, Option[BigInt]] =
  def next(x: BigInt): BigInt = (x * x + c) % n
  val batch = 64
  var y     = BigInt(2)
  var x     = y
  var back  = y
  var g     = One
  var q     = One
  var r     = 1
  var ok    = true
  while ok && g == One do
    x = y
    ok = meter.quadratic(n, 2L * r)
    var i = 0
    while ok && i < r do { y = next(y); i += 1 }
    var k = 0
    while ok && k < r && g == One do
      back = y
      val m = math.min(batch, r - k)
      ok = meter.quadratic(n, 4L * m + 8)
      var j = 0
      while ok && j < m do
        y = next(y)
        q = q * (x - y).abs % n
        j += 1
      g = q.gcd(n)
      k += m
    r *= 2
  if !ok then Spent
  else
    // A whole batch can hold every factor at once: walk it again one difference at a time.
    if g == n then
      g = One
      while g == One do
        back = next(back)
        g = (x - back).abs.gcd(n)
    Right(Option.when(g != n)(g))

/** Euler's totient: how many of `1, …, n` are coprime to `n`.
 *  @param n   the number, at least 1
 *  @param env the budgets, those of its factorisation
 *  @return the count, or why it was not computed */
def eulerTotient(n: BigInt, env: Environment): Either[NumberTheoryFailure, BigInt] =
  if n < 1 then invalid("the totient is of a whole number of at least 1")
  else if n == One then Right(One)
  else factorise(n, env).map(_.foldLeft(One) { case (acc, (p, k)) => acc * (p - 1) * p.pow(k - 1) })

/** `π(x)`, the number of primes up to `x`.
 *
 *  Legendre's count by the sieve recurrence over the values `⌊x/k⌋` (Lucy's method): time `x^(3/4)` and
 *  memory `x^(1/2)`, with no list of the primes themselves.  In `Double`, exact here, since every value is
 *  below `2^53` and a quotient's error is smaller than its distance to the next whole number.
 *
 *  @param x   the bound, already a whole number
 *  @param env the budgets; the bound is held to `Limit.MaxPrimeCount`
 *  @return the count, or why it was not computed */
def primeCount(x: BigInt, env: Environment): Either[NumberTheoryFailure, BigInt] =
  if x < 2 then Right(Zero)
  else if x > env.limits(Limit.MaxPrimeCount) || x > MaxWholeDouble then
    Left(NumberTheoryFailure.OverBudget(Limit.MaxPrimeCount))
  else
    val n     = x.toDouble
    val r     = math.floor(math.sqrt(n)).toInt
    // low(i) counts up to i, high(i) up to ⌊n/i⌋: first every number from 2, then without the multiples of p
    val low   = Array.tabulate(r + 1)(i => i - 1.0)
    val high  = Array.tabulate(r + 1)(i => if i == 0 then 0.0 else math.floor(n / i) - 1)
    var p     = 2
    while p.toDouble * p <= n do
      if low(p) != low(p - 1) then
        val below  = low(p - 1)
        val square = p.toDouble * p
        val top    = math.min(r.toDouble, math.floor(n / square)).toInt
        var i      = 1
        while i <= top do
          val d = i.toDouble * p
          high(i) -= (if d <= r then high(d.toInt) else low(math.floor(n / d).toInt)) - below
          i += 1
        i = r
        while i >= square do
          low(i) -= low(i / p) - below
          i -= 1
      p += 1
    Right(BigDecimal(high(1)).toBigInt)

/** The largest whole number below which a `Double` holds every whole number: `2^53`. */
private[numbertheory] val MaxWholeDouble: BigInt = BigInt(1) << 53


// ── fractions ──

/** The partial quotients of `q`, its simple continued fraction: `415/93` is `[4; 2, 6, 7]`.  The first may be
 *  negative, the others are positive, and the last is at least 2 unless it is the only one.
 *  @param q   the fraction
 *  @param env the budgets; at most `Limit.MaxTabulateTerms` quotients
 *  @return the quotients, or why they were not computed */
def continuedFraction(q: _Rational, env: Environment): Either[NumberTheoryFailure, Vector[BigInt]] =
  val cap   = env.limits.count(Limit.MaxTabulateTerms)
  val meter = Meter(env)
  @annotation.tailrec
  def loop(n: BigInt, d: BigInt, acc: Vector[BigInt]): Either[NumberTheoryFailure, Vector[BigInt]] =
    if d.signum == 0 then Right(acc)
    else if acc.size >= cap then Left(NumberTheoryFailure.OverBudget(Limit.MaxTabulateTerms))
    else if !meter.linear(d) then Spent
    else
      val rest = n.mod(d)
      loop(d, rest, acc :+ (n - rest) / d)
  loop(q.num, q.den, Vector.empty)

/** The Farey sequence of order `n`: every fraction in `[0, 1]` in lowest terms with a denominator up to
 *  `n`, ascending.
 *  @param n   the order, at least 1
 *  @param env the budgets; at most `Limit.MaxTabulateTerms` fractions, so an order up to 56
 *  @return the pairs (numerator, denominator), or why they were not computed */
def fareySequence(n: BigInt, env: Environment): Either[NumberTheoryFailure, Vector[(BigInt, BigInt)]] =
  val cap = env.limits.count(Limit.MaxTabulateTerms)
  if n < 1 then invalid("the order must be a whole number of at least 1")
  else
    @annotation.tailrec
    def loop(a: BigInt, b: BigInt, c: BigInt, d: BigInt,
             acc: Vector[(BigInt, BigInt)]): Either[NumberTheoryFailure, Vector[(BigInt, BigInt)]] =
      if acc.size > cap then Left(NumberTheoryFailure.OverBudget(Limit.MaxTabulateTerms))
      else if c > n then Right(acc)
      else
        val k = (n + b) / d
        loop(c, d, k * c - a, k * d - b, acc :+ (c, d))
    loop(Zero, One, One, n, Vector((Zero, One)))
