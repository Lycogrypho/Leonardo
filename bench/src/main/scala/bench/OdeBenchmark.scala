package it.grypho.scala.leonardo
package bench

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations.*

import core.*
import ode.*

/** The numeric ODE solvers, whose cost is the right-hand side evaluated at every stage. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class OdeBenchmark:

  private val env = Environment()
  private val t   = _Variable("t")
  private val y   = _Variable("y")

  private val logistic   = Problems.parsed("y*(1 - y)*(1 + sin(t)/2)")
  private val pendulum   = Problems.parsed("[[v], [-sin(x) - v/10 + cos(t)/5]]")
  private val linear     = Problems.parsed("[[-1/10, 1], [-1, -1/10]]*y")
  private val components = OdeState.Components(Vector(_Variable("x"), _Variable("v")))
  private val start      = Vector(1.0, 0.0)

  /** `y' = f(t, y)` over two units: 2000 RK4 steps. */
  @Benchmark
  def scalarRk4(): Double =
    solveODE(logistic, y, t, 0, 0.1, 2, env).getOrElse(sys.error("declined"))

  /** A driven pendulum, its state named by component: 1000 RK4 steps. */
  @Benchmark
  def vectorRk4(): Vector[(Double, Vector[Double])] =
    Problems.answered(odeSolve(pendulum, components, t, 0, start, 10, 0.01, OdeMethod.RK4, env))

  /** The same pendulum by adaptive Dormand-Prince steps. */
  @Benchmark
  def vectorRk45(): Vector[(Double, Vector[Double])] =
    Problems.answered(odeSolve(pendulum, components, t, 0, start, 10, 1, OdeMethod.RK45, env))

  /** `y' = A*y` with the state named as a whole column: 1000 RK4 steps. */
  @Benchmark
  def wholeStateRk4(): Vector[(Double, Vector[Double])] =
    Problems.answered(odeSolve(linear, OdeState.Whole(y), t, 0, start, 10, 0.01, OdeMethod.RK4, env))
