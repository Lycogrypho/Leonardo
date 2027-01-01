package it.grypho.scala.leonardo
package core

import spire.math.{Real, SafeLong}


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

/** `e^f` at `w` fractional bits, for `f` in `[0, ln 2]` given at `w` fractional bits. */
private def expBelowLn2(f: BigInt, w: Int): BigInt =
  // halving s times saves about w/s terms and costs s squarings, each of which doubles the error
  val s  = math.sqrt(w.toDouble).toInt
  val wp = w + 2 * s + 8
  val y  = f << (wp - w) >> s
  @annotation.tailrec
  def series(k: Int, term: BigInt, sum: BigInt): BigInt =
    val next = (term * y >> wp) / k
    if next.signum == 0 then sum else series(k + 1, next, sum + next)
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

/** The fractional bits carried past the last one asked. */
private val ExpGuardBits = 16

/** A decimal just above `1/ln 2`, so the bound it forms is one. */
private val InverseLn2 = BigDecimal("1.4426950408889635")
