package it.grypho.scala.leonardo
package bench

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations.*

import core.*
import scalar.*

/** One expression at one point, by walking its tree and through the compiled closure; and a
 *  definite integral whose integrand compiles against the same one written so that it does not. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class EvaluateBenchmark:

  private val env  = Environment()
  private val vars = Vector(_Variable("x"), _Variable("y"))
  private val expr = Problems.parsed("x^2*exp(-y/3) + sin(x*y)/(1 + x^2) - 3*x + ln(2 + y^2)")

  private val closure: Array[Double] => Double = compile(expr, vars, env).getOrElse(sys.error("does not compile"))

  private val compilable = Problems.parsed("integral(exp(sin(x))*(1 + x), x, 0, 8)")
  // `re` of a real expression changes no value, and has no entry in the compilation table.
  private val treeOnly   = Problems.parsed("integral(exp(sin(x))*re(1 + x), x, 0, 8)")

  private val point: Array[Double] = Array(0.7, 1.9)

  @Benchmark
  def evalTree(): Either[_Expression, _Value] =
    expr.eval(env.withBinding("x", _Number(point(0))).withBinding("y", _Number(point(1))))

  @Benchmark
  def evalCompiled(): Double = closure(point)

  @Benchmark
  def integralCompiled(): _Value = Problems.answered(compilable.eval(env))

  @Benchmark
  def integralTree(): _Value = Problems.answered(treeOnly.eval(env))

/** `simplify` and `derive` on a chain of 150 terms.  Both memoise, so every call gets names never
 *  used before: with one chain the benchmark would measure a table look-up. */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class AlgebraBenchmark:

  private val Terms = 150
  private var calls = 0L

  /** A sum of `Terms` products over two names, in names of this call alone. */
  private def chain(): (_Expression, _Variable) =
    calls += 1
    val (x, y) = (_Variable(s"x$calls"), _Variable(s"y$calls"))
    val terms = (1 to Terms).map { k =>
      val power: _Expression = Power(x, _Number(k % 5 + 1))
      if k % 3 == 0 then Product(_Number(k), Sin(Product(_Number(2), x))) else Product(Product(_Number(k), power), y)
    }
    (terms.reduceLeft[_Expression](Sum(_, _)), x)

  @Benchmark
  def simplifyChain(): _Expression = simplify(chain()._1)

  @Benchmark
  def deriveChain(): _Expression =
    val (e, x) = chain()
    derive(e, x)
