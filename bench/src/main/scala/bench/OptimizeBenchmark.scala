package it.grypho.scala.leonardo
package bench

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations.*

import core.*
import optimize.*

/** `minimize` on the chained Rosenbrock function, by size and by method. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class MinimizeBenchmark:

  @Param(Array("10", "30", "100"))
  var n: Int = 0

  @Param(Array("bfgs", "pbfgs"))
  var method: String = ""

  private val env                        = Environment()
  private var objective: _Expression     = _Number(0)
  private var vars: Vector[_Variable]    = Vector.empty
  private var start: Vector[Double]      = Vector.empty
  private var chosen: MinimizeMethod     = MinimizeMethod.BFGS

  @Setup
  def setup(): Unit =
    objective = Problems.rosenbrock(n)
    vars      = Problems.names(n)
    start     = Vector.tabulate(n)(i => if i % 2 == 0 then -0.5 else 0.5)
    chosen    = MinimizeMethod.fromKeyword(method).getOrElse(sys.error(s"no method $method"))

  @Benchmark
  def minimizeRosenbrock(): MinimizeResult =
    Problems.answered(minimize(objective, vars, start, None, chosen, env))

/** `lsqfit` on a decaying oscillation sampled at 50 points, four parameters. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class LeastSquaresBenchmark:

  private val env    = Environment()
  private val params = Vector("a", "b", "w", "c").map(_Variable(_))

  private val residual: _Expression =
    def model(t: Double): Double = 2 * math.exp(-0.3 * t) * math.cos(1.5 * t) + 0.4
    val rows = Vector.tabulate(50) { k =>
      val t = k * 0.1
      s"[a*exp(-b*$t)*cos(w*$t) + c - (${model(t)})]"
    }
    Problems.parsed(rows.mkString("[", ", ", "]"))

  @Benchmark
  def lsqfitOscillation(): LsqResult =
    Problems.answered(lsqfit(residual, params, Vector(1.5, 0.2, 1.4, 0.0), None, env))
