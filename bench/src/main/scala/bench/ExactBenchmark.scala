package it.grypho.scala.leonardo
package bench

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations.*

import core.*

/** The exact matrix kernels on a Hilbert matrix, by order. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class ExactMatrixBenchmark:

  @Param(Array("8", "12", "20"))
  var order: Int = 0

  private val env                         = Environment().withExactMode(true)
  private var determinant: _Expression    = _Number(0)
  private var inverse: _Expression        = _Number(0)

  @Setup
  def setup(): Unit =
    val matrix  = Problems.hilbert(order)
    determinant = Problems.parsed(s"det($matrix)", exact = true)
    inverse     = Problems.parsed(s"inv($matrix)", exact = true)
    Problems.answered(determinant.eval(env)) match
      case _: _Rational => ()
      case other        => sys.error(s"not exact: $other")

  @Benchmark
  def detHilbert(): Either[_Expression, _Value] = determinant.eval(env)

  /** The exact inverse is a symbolic matrix of fractions, so the answer is a `Left`. */
  @Benchmark
  def invHilbert(): Either[_Expression, _Value] = inverse.eval(env)
