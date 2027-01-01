package it.grypho.scala.leonardo
package numbertheory

import core.*


// The classical sequences of combinatorics, each by its recurrence over `BigInt`: additions and
// products by small numbers, metered as they are done.

/** `n` as an index of a sequence, held to `Limit.MaxExactSequenceIndex`. */
private def index(n: BigInt, env: Environment): Either[NumberTheoryFailure, Int] =
  if n.signum < 0 then invalid("the index must be a whole number of at least 0")
  else if n > env.limits(Limit.MaxExactSequenceIndex) || !n.isValidInt then
    Left(NumberTheoryFailure.OverBudget(Limit.MaxExactSequenceIndex))
  else Right(n.toInt)

/** The Bernoulli number `B(n)`, with `B(1) = -1/2`: the convention of `t/(e^t - 1)`.
 *
 *  Through the tangent numbers (Brent and Harvey, 2011), which are integers, so the only fraction is the
 *  answer.
 *
 *  @param n   the index, at least 0
 *  @param env the budgets
 *  @return the numerator and the denominator, in lowest terms, or why it was not computed */
def bernoulliNumber(n: BigInt, env: Environment): Either[NumberTheoryFailure, (BigInt, BigInt)] =
  index(n, env).flatMap {
    case 0               => Right((One, One))
    case 1               => Right((-One, BigInt(2)))
    case k if k % 2 == 1 => Right((Zero, One))
    case k =>
      val m       = k / 2
      val meter   = Meter(env)
      val tangent = new Array[BigInt](m + 1)
      tangent(1) = One
      var ok = true
      var i  = 2
      while ok && i <= m do
        tangent(i) = tangent(i - 1) * (i - 1)
        ok = meter.linear(tangent(i))
        i += 1
      i = 2
      while ok && i <= m do
        var j = i
        while ok && j <= m do
          tangent(j) = tangent(j - 1) * (j - i) + tangent(j) * (j - i + 2)
          ok = meter.spend(3 * words(tangent(j)) + 3 * Meter.Call)
          j += 1
        i += 1
      if !ok then Spent
      else
        val four = One << k
        val num  = tangent(m) * k * (if m % 2 == 0 then -1 else 1)
        val den  = four * (four - 1)
        val g    = num.gcd(den)
        Right((num / g, den / g))
  }

/** The last row of a triangle `t(n, k) = t(n-1, k-1) + weight(n, k)·t(n-1, k)` at column `k`. */
private def triangle(n: BigInt, k: BigInt, env: Environment)
                    (weight: (Int, Int) => Int): Either[NumberTheoryFailure, BigInt] =
  for
    rows <- index(n, env)
    col  <- index(k, env)
    cell <-
      if col > rows then Right(Zero)
      else
        val meter = Meter(env)
        val row   = Array.fill(col + 1)(Zero)
        row(0) = One
        var ok = true
        var r  = 1
        while ok && r <= rows do
          var c = math.min(r, col)
          while ok && c >= 1 do
            row(c) = row(c - 1) + row(c) * weight(r, c)
            ok = meter.spend(2 * words(row(c)) + 2 * Meter.Call)
            c -= 1
          row(0) = row(0) * weight(r, 0)
          r += 1
        if ok then Right(row(col)) else Spent
  yield cell

/** The Stirling number of the first kind `s(n, k)`, **signed**: the coefficient of `x^k` in
 *  `x(x-1)…(x-n+1)`.  Its absolute value counts the permutations of `n` things with `k` cycles.
 *  @param n   the size, at least 0
 *  @param k   the number of cycles, at least 0
 *  @param env the budgets
 *  @return the number, or why it was not computed */
def stirlingFirst(n: BigInt, k: BigInt, env: Environment): Either[NumberTheoryFailure, BigInt] =
  triangle(n, k, env)((r, _) => r - 1).map(c => if (n - k).testBit(0) then -c else c)

/** The Stirling number of the second kind `S(n, k)`: the ways to split `n` things into `k` non-empty sets.
 *  @param n   the size, at least 0
 *  @param k   the number of sets, at least 0
 *  @param env the budgets
 *  @return the number, or why it was not computed */
def stirlingSecond(n: BigInt, k: BigInt, env: Environment): Either[NumberTheoryFailure, BigInt] =
  triangle(n, k, env)((_, c) => c)

/** The Bell number `B(n)`: the ways to split `n` things into non-empty sets, by the Bell triangle.
 *  @param n   the size, at least 0
 *  @param env the budgets
 *  @return the number, or why it was not computed */
def bellNumber(n: BigInt, env: Environment): Either[NumberTheoryFailure, BigInt] =
  index(n, env).flatMap { size =>
    val meter = Meter(env)
    // row(0) is B(r); each row starts with the last entry of the one before
    val row = Array.fill(size + 1)(Zero)
    row(0) = One
    var ok = true
    var r  = 1
    while ok && r <= size do
      var above = row(0)
      row(0) = row(r - 1)
      var c = 1
      while ok && c <= r do
        val sum = row(c - 1) + above
        above = row(c)
        row(c) = sum
        ok = meter.linear(sum)
        c += 1
      r += 1
    if ok then Right(row(0)) else Spent
  }

/** The number of ways to write `n` as a sum of positive whole numbers, the order not counting, by Euler's
 *  pentagonal-number recurrence.
 *  @param n   the number, at least 0
 *  @param env the budgets
 *  @return the count, or why it was not computed */
def partitionCount(n: BigInt, env: Environment): Either[NumberTheoryFailure, BigInt] =
  index(n, env).flatMap { size =>
    val meter = Meter(env)
    val p     = Array.fill(size + 1)(Zero)
    p(0) = One
    var ok = true
    var i  = 1
    while ok && i <= size do
      var k     = 1
      var total = Zero
      while ok && k * (3 * k - 1) / 2 <= i do
        val first  = p(i - k * (3 * k - 1) / 2)
        val second = if k * (3 * k + 1) / 2 <= i then p(i - k * (3 * k + 1) / 2) else Zero
        total = if k % 2 == 1 then total + first + second else total - first - second
        ok = meter.spend(2 * words(total) + 2 * Meter.Call)
        k += 1
      p(i) = total
      i += 1
    if ok then Right(p(size)) else Spent
  }
