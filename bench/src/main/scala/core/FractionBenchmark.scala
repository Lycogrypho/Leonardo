package it.grypho.scala.leonardo
package core

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations.*

/** One product of two fractions against the integer operations inside it, by the size of their
 *  parts: `gcd` is what a faster integer library would replace.  In this package because
 *  [[_Rational.make]], the reduction with no budget in front of it, is not public. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class FractionBenchmark:

  /** The number of bits of each numerator and denominator, as a power of two. */
  @Param(Array("12", "15", "18"))
  var logBits: Int = 0

  private var a: _Rational = _Rational(0)
  private var b: _Rational = _Rational(0)

  @Setup
  def setup(): Unit =
    // Seeded, so every run and every build multiplies the same numbers.
    val random = scala.util.Random(20270101L)
    val bits   = 1 << logBits
    def part(): BigInt = BigInt(bits, random).setBit(bits - 1).setBit(0)
    a = _Rational.make(part(), part(), GcdPolicy.Eager)
    b = _Rational.make(part(), part(), GcdPolicy.Eager)

  @Benchmark
  def fractionProduct(): _Rational = _Rational.make(a.num * b.num, a.den * b.den, GcdPolicy.Eager)

  @Benchmark
  def integerProduct(): BigInt = a.num * b.num

  @Benchmark
  def integerGcd(): BigInt = a.num.gcd(b.den)
