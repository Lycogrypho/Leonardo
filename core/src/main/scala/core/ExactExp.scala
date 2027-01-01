package it.grypho.scala.leonardo
package core

import spire.math.{Real, SafeLong}
import spire.math.Rational as SpireRational


/** `e^x` as a `Real`, by fixed-point arithmetic (F_0551).
 *
 *  spire's `Real.exp` of a large argument carries its intermediates at many more bits than the answer has: `e^5000` took
 *  3.4 s on the JVM, and `tanh(5000)`, a quotient of two such values, 45 s.  Here `x = n·ln 2 + f` with
 *  `0 <= f < ln 2`; `e^f` is a short series after halving `f` several times, squared back; and `n` is a shift.  So the
 *  work is that of the answer's own bits, and a value below the precision asked reads `0` at no cost.
 *
 *  @param x the argument
 *  @return `e^x`
 */
private[leonardo] def expReal(x: Real): Real = x match
  case Real.Exact(n) if n.isZero => Real.one
  case _                         => Real(p => SafeLong(expFixed(x, p)))

/** `sinh x`. */
private[leonardo] def sinhReal(x: Real): Real = halfOf(x, _ - _)

/** `cosh x`. */
private[leonardo] def coshReal(x: Real): Real = halfOf(x, _ + _)

/** `(e^x op e^-x)/2`, each exponential formed once, at one bit more than asked. */
private def halfOf(x: Real, op: (BigInt, BigInt) => BigInt): Real =
  Real(p => SafeLong((op(expFixed(x, p + 1), expFixed(-x, p + 1)) + 2) >> 2))

/** `tanh x = ±(1 − m)/(1 + m)` with `m = e^(−2|x|)`, which never forms the large exponential (F_0551).
 *  @param x the argument, an exact `Real`, whose sign is therefore decidable */
private[leonardo] def tanhReal(x: Real): Real =
  val m = expReal(x.abs * Real(-2))
  signed(x, (Real.one - m) / (Real.one + m))

/** `coth x = ±(1 + m)/(1 − m)`, as [[tanhReal]]; `x` exact and not zero. */
private[leonardo] def cothReal(x: Real): Real =
  val m = expReal(x.abs * Real(-2))
  signed(x, (Real.one + m) / (Real.one - m))

/** `sech x = 2h/(1 + h²)` with `h = e^(−|x|)`; `x` exact. */
private[leonardo] def sechReal(x: Real): Real =
  val h = expReal(-x.abs)
  Real(2) * h / (Real.one + h * h)

/** `csch x = ±2h/(1 − h²)`, as [[sechReal]]; `x` exact and not zero. */
private[leonardo] def cschReal(x: Real): Real =
  val h = expReal(-x.abs)
  signed(x, Real(2) * h / (Real.one - h * h))

private def signed(x: Real, v: Real): Real = if x.signum < 0 then -v else v

/** The integer bits of `e^r`, `0` for a negative `r`: what [[Limit.MaxExactExpBits]] holds (F_0551).
 *  @param r the exponent
 *  @return about `r/ln 2` */
private[leonardo] def expBits(r: _Rational): Double = math.max(0.0, r.toDouble / math.log(2.0))

/** `e^x · 2^p`, within one unit.  A `Real` read at `p` is its value times `2^p`, within one unit. */
private def expFixed(x: Real, p: Int): BigInt =
  // an upper bound on log2(e^x), from x to four bits
  val bound = BigDecimal(x(4).toBigInt + 1) / 16 * InverseLn2
  val top   = bound.setScale(0, BigDecimal.RoundingMode.CEILING).toBigInt + 1
  if top + p < -1 then BigInt(0)
  else
    val w         = math.max((top + p).toInt, 0) + ExpGuardBits
    val wide      = w + top.bitLength + 2
    val ln2       = ln2Fixed(wide)
    val (q, r)    = (x(w).toBigInt << (wide - w)) /% ln2
    val (n, f)    = if r.signum < 0 then (q - 1, r + ln2) else (q, r)   // a floor division
    val e         = expBelowLn2(f >> (wide - w), w)
    val shift     = w - n.toInt - p
    if shift > 0 then ((e >> (shift - 1)) + 1) >> 1 else e << -shift

/** `e^f` at `w` fractional bits, for `f` in `[0, ln 2]`, or a hair outside, given at `w` fractional bits. */
private def expBelowLn2(f: BigInt, w: Int): BigInt =
  // halving s times saves about w/s terms and costs s squarings, each of which doubles the error
  val s  = math.sqrt(w.toDouble).toInt
  val wp = w + 2 * s + 8
  val y  = f << (wp - w) >> s
  @annotation.tailrec
  def series(k: Int, term: BigInt, sum: BigInt): BigInt =
    val next = (term * y >> wp) / k
    // `>>` rounds down, so a negative term ends at -1, never at 0
    if next.signum == 0 || next == MinusOne then sum else series(k + 1, next, sum + next)
  val one = BigInt(1) << wp
  (0 until s).foldLeft(series(1, one, one))((v, _) => v * v >> wp) >> (wp - w)

/** `ln 2` at `bits` fractional bits, by `18·atanh(1/26) − 2·atanh(1/4801) + 8·atanh(1/8749)`. */
private def ln2Fixed(bits: Int): BigInt =
  val wp = bits + ExpGuardBits
  def atanhInverse(q: Int): BigInt =
    val q2 = BigInt(q) * q
    @annotation.tailrec
    def go(k: Int, power: BigInt, sum: BigInt): BigInt =
      if power.signum == 0 then sum else go(k + 2, power / q2, sum + power / k)
    go(1, (BigInt(1) << wp) / q, BigInt(0))
  (atanhInverse(26) * 18 - atanhInverse(4801) * 2 + atanhInverse(8749) * 8) >> ExpGuardBits

/** `ln x` of a positive `Real`, by Newton steps on `e^y` (F_0554).
 *
 *  spire's `Real.log` took 2.4 s at 8000 bits on the JVM, and a large power needs its logarithm at the answer's size.
 *  Here `x = 2^k*m` with `m` in `[1, 2)`, and `y = ln m` is refined from its `Double` by
 *  `y + 2(m - e^y)/(m + e^y)`, each step tripling the correct bits, so the whole costs little more than the last
 *  exponential.
 *
 *  @param x the argument, positive
 *  @return `ln x` */
private[leonardo] def lnReal(x: Real): Real = Real(p => SafeLong(lnFixed(x, p)))

/** `ln x * 2^p`, within one unit, for a positive `x`. */
private def lnFixed(x: Real, p: Int): BigInt =
  @annotation.tailrec
  def magnitude(q: Int): Int =
    val bits = x(q).toBigInt.bitLength
    if bits >= 8 then bits - q - 1 else magnitude(2 * q)
  val k = magnitude(16)
  val w = math.max(p, 0) + ExpGuardBits + BigInt(k).bitLength
  def mantissa(bits: Int): BigInt =
    val at = bits - k
    if at >= 0 then x(at).toBigInt else x(0).toBigInt >> -at
  def rescaled(v: BigInt, from: Int, to: Int): BigInt = if to >= from then v << (to - from) else v >> (from - to)
  val start  = BigDecimal(math.log(mantissa(60).toDouble / math.pow(2, 60)) * math.pow(2, 50)).toBigInt
  val widths = Iterator.iterate(w)(_ / 3 + 6).takeWhile(_ > 44).toList.reverse
  val (y, yBits) = widths.foldLeft((start, 50)) { case ((v, from), to) =>
    val y0     = rescaled(v, from, to)
    val (e, m) = (expBelowLn2(y0, to), mantissa(to))
    (y0 + ((m - e) << (to + 1)) / (m + e), to)
  }
  ((rescaled(y, yBits, w) + ln2Fixed(w) * k >> (w - p - 1)) + 1) >> 1

/** `x^r` of a non-negative `Real` (F_0554): spire's root while the numerator's power stays small, which reads a perfect
 *  power exactly (`8^(1/3)` is `2`), else `e^(r*ln x)`, whose cost does not grow with `r`'s numerator or denominator.
 *  @param x the base, not negative
 *  @param r the exponent, positive when `x` is zero
 *  @return the power */
private[leonardo] def powReal(x: Real, r: SpireRational): Real = x match
  case Real.Exact(n) if n.isZero || directRoot(n, r) => x.fpow(r)
  case _                                             => expReal(lnReal(x) * Real(r))

/** Whether `n^r` is taken by spire's root.  Its cost grows with the degree (F_0284): `2^((q + 1)/q)` at 30 digits on
 *  Node took 2 to 9 ms up to `q = 8`, 5 ms at 16, 99 ms at 256, 1.55 s at 1000; and with the size of `n` to the
 *  numerator: on the JVM `2^(2000/3)` took 73 ms and `2^(100001/3)` 8.3 s, where the exponential route takes 24 ms and 0.2 s. */
private def directRoot(n: SpireRational, r: SpireRational): Boolean =
  val bits = math.max(n.numerator.toBigInt.bitLength, n.denominator.toBigInt.bitLength)
  r.denominator <= MaxDirectRootDegree && r.numerator.abs * bits <= MaxDirectRootBits

/** The highest root degree taken directly (F_0284). */
private val MaxDirectRootDegree: Int = 16

/** The bits of the numerator's power up to which a root is taken directly. */
private val MaxDirectRootBits: Int = 1024

/** The integer bits of `b^e`, `0` for a value below one: what [[Limit.MaxExactExpBits]] holds (F_0554).
 *  @param b the base, an exact positive value
 *  @param e the exponent, an exact value
 *  @return about `e*log2 b` */
private[leonardo] def powerBits(b: _Value, e: _Value): Double = e match
  case _Number(k) => math.max(0.0, k * log2Of(b))
  case _          => 0.0

/** `log2 b` of an exact positive value as a `Double`, for a size (F_0556): by bit lengths outside the `Double` range, and
 *  from `b - 1` near 1, where `b` itself rounds to 1 while a large exponent still makes a large power. */
private def log2Of(b: _Value): Double =
  def lengths(r: _Rational): Double = (r.num.bitLength - r.den.bitLength).toDouble
  b match
    case _Number(x) if x == 0.0 || x.isInfinite => b match
      case r: _Rational => lengths(r)
      case s: _Surd     => s.leading(1).fold(0.0)(lengths)
      case _            => 0.0
    case _Number(x) if math.abs(x - 1) < 0.5 =>
      val above = _Surd.subtract(b, _Rational(1)) match
        case Some(_Number(d)) => d
        case _                => x - 1
      math.log1p(above) / math.log(2.0)
    case _Number(x) => math.log(x) / math.log(2.0)
    case _          => 0.0

/** The fractional bits carried past the last one asked. */
private val ExpGuardBits = 16

private val MinusOne = BigInt(-1)

/** A decimal just above `1/ln 2`, so the bound it forms is one. */
private val InverseLn2 = BigDecimal("1.4426950408889635")
