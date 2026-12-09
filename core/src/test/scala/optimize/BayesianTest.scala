package it.grypho.scala.leonardo
package optimize

import org.scalatest.flatspec.AnyFlatSpec

import core.*

/** F_0331: Bayesian optimisation — fewer evaluations than pattern search on a quadratic and on Branin,
 *  determinism, the units rule, a non-finite objective, the refusals. */
class BayesianTest extends AnyFlatSpec:

  private val env = new Environment()

  private def quadratic(x: Array[Double]): Double = (x(0) - 0.3) * (x(0) - 0.3) + (x(1) + 0.5) * (x(1) + 0.5)

  private def branin(x: Array[Double]): Double =
    val (a, b, c) = (1.0, 5.1 / (4 * math.Pi * math.Pi), 5 / math.Pi)
    val (r, s, t) = (6.0, 10.0, 1 / (8 * math.Pi))
    a * math.pow(x(1) - b * x(0) * x(0) + c * x(0) - r, 2) + s * (1 - t) * math.cos(x(0)) + s

  private def run(f: Array[Double] => Double, lo: Vector[Double], hi: Vector[Double], n: Int, init: Int,
                  acq: Acquisition = Acquisition.ExpectedImprovement, seed: Long = 11L): BayesianMinimum =
    bayesianMinimize(f, lo, hi, n, init, acq, seed, env).fold(e => fail(s"no run: $e"), identity)

  /** The evaluations pattern search spends, from the box's centre, before its first value at or below `target`. */
  private def patternEvaluations(f: Array[Double] => Double, lo: Vector[Double], hi: Vector[Double], target: Double): Int =
    var count = 0
    var reached = Int.MaxValue
    val counted: Array[Double] => Double = x =>
      count += 1
      val v = f(x)
      if v <= target && reached == Int.MaxValue then reached = count
      v
    minimizeDerivativeFree(counted, lo.zip(hi).map((a, b) => (a + b) / 2), lo, hi, DerivativeFreeMethod.PatternSearch, env)
    reached

  "bayesianMinimize" should "reach a quadratic's minimum in fewer evaluations than pattern search" in {
    val (lo, hi) = (Vector(-2.0, -2.0), Vector(2.0, 2.0))
    val r = run(quadratic, lo, hi, 25, 6)
    info(s"best ${r.value} at ${r.x}")
    assert(r.value < 1e-3, r)
    assert(r.points.size == 25 && r.values.size == 25)
    val ps = patternEvaluations(quadratic, lo, hi, r.value)
    info(s"pattern search needed $ps evaluations to match")
    assert(ps > 25)
  }

  it should "approach Branin's minimum, 0.397887, in fewer evaluations than pattern search" in {
    val (lo, hi) = (Vector(-5.0, 0.0), Vector(10.0, 15.0))
    val r = run(branin, lo, hi, 40, 8)
    info(s"best ${r.value} at ${r.x}")
    assert(r.value < 0.45, r)
    val ps = patternEvaluations(branin, lo, hi, r.value)
    info(s"pattern search needed $ps evaluations to match")
    assert(ps > 40)
  }

  it should "work with the lower confidence bound too" in {
    val r = run(quadratic, Vector(-2.0, -2.0), Vector(2.0, 2.0), 25, 6, Acquisition.LowerConfidenceBound(2.0))
    assert(r.value < 1e-2, r)
  }

  it should "give the same run for the same seed, and another for another seed" in {
    val (lo, hi) = (Vector(-2.0, -2.0), Vector(2.0, 2.0))
    val a = run(quadratic, lo, hi, 12, 5)
    val b = run(quadratic, lo, hi, 12, 5)
    assert(a == b)
    assert(run(quadratic, lo, hi, 12, 5, seed = 12L).points != a.points)
  }

  it should "place the initial design as a Latin hypercube" in {
    val r = run(quadratic, Vector(0.0, 0.0), Vector(1.0, 1.0), 7, 7)
    for i <- 0 until 2 do
      assert(r.points.map(p => (p(i) * 7).toInt).sorted == (0 until 7).toVector)
  }

  it should "rescale its run with the variables (the units rule)" in {
    val (lo, hi) = (Vector(-2.0, -2.0), Vector(2.0, 2.0))
    val a = run(quadratic, lo, hi, 12, 5)
    val scaled: Array[Double] => Double = x => quadratic(Array(x(0) / 1024, x(1) * 4))
    val b = run(scaled, lo.zip(Vector(1024.0, 0.25)).map(_ * _), hi.zip(Vector(1024.0, 0.25)).map(_ * _), 12, 5)
    assert(b.values == a.values)
    assert(b.points.map(p => Vector(p(0) / 1024, p(1) * 4)) == a.points)
  }

  it should "keep a non-finite value in the history and still answer" in {
    val holed: Array[Double] => Double = x => if x(0) > 1.0 then Double.NaN else quadratic(x)
    val r = run(holed, Vector(-2.0, -2.0), Vector(2.0, 2.0), 20, 6)
    assert(r.value.isFinite && r.x(0) <= 1.0)
    assert(r.values.exists(_.isNaN))
    assert(bayesianMinimize(_ => Double.NaN, Vector(0.0), Vector(1.0), 5, 3, Acquisition.ExpectedImprovement, 1L, env)
      == Left(BayesianFailure.NotEvaluable))
  }

  it should "hold a variable with equal bounds" in {
    val r = run(quadratic, Vector(-2.0, 0.7), Vector(2.0, 0.7), 10, 4)
    assert(r.points.forall(_(1) == 0.7))
  }

  it should "refuse malformed bounds, counts and acquisitions" in {
    def bad(lo: Vector[Double], hi: Vector[Double], n: Int, init: Int, acq: Acquisition = Acquisition.ExpectedImprovement) =
      assert(bayesianMinimize(quadratic, lo, hi, n, init, acq, 1L, env).left.exists(_.isInstanceOf[BayesianFailure.InvalidInput]))
    bad(Vector.empty, Vector.empty, 5, 2)
    bad(Vector(0.0, 0.0), Vector(1.0), 5, 2)
    bad(Vector(0.0, Double.NegativeInfinity), Vector(1.0, 1.0), 5, 2)
    bad(Vector(1.0, 0.0), Vector(0.0, 1.0), 5, 2)
    bad(Vector(0.0, 0.0), Vector(1.0, 1.0), 5, 0)
    bad(Vector(0.0, 0.0), Vector(1.0, 1.0), 5, 6)
    bad(Vector(0.0, 0.0), Vector(1.0, 1.0), 51, 6)
    bad(Vector(0.0, 0.0), Vector(1.0, 1.0), 5, 2, Acquisition.LowerConfidenceBound(0.0))
  }

  // --- F_0413 ---

  private def runWith(f: Array[Double] => Double, lo: Vector[Double], hi: Vector[Double], n: Int, init: Int,
                      integer: Set[Int], noise: ObjectiveNoise = ObjectiveNoise.Deterministic, seed: Long = 11L) =
    bayesianMinimize(f, lo, hi, n, init, Acquisition.ExpectedImprovement, integer, noise, seed, env)

  it should "answer a whole value on an integer coordinate, every point evaluated there whole" in {
    // the continuous minimum is at x1 = 2.4; on the integers it is at 2
    val mixed: Array[Double] => Double = x => (x(0) - 0.3) * (x(0) - 0.3) + (x(1) - 2.4) * (x(1) - 2.4)
    val r = runWith(mixed, Vector(-2.0, -0.5), Vector(2.0, 10.5), 20, 5, Set(1)).fold(e => fail(e.toString), identity)
    assert(r.points.forall(p => p(1) == math.rint(p(1)) && p(1) >= 0 && p(1) <= 10), r.points)
    assert(r.x(1) == 2.0 && math.abs(r.x(0) - 0.3) < 0.1, r)
    assert(r.points.distinct.size == r.points.size, "no point twice")
    val c = run(mixed, Vector(-2.0, -0.5), Vector(2.0, 10.5), 20, 5)
    assert(c.x(1) != math.rint(c.x(1)), "the continuous run answers between the integers")
  }

  it should "stop once every point of an integer box is evaluated, each once" in {
    val one: Array[Double] => Double = x => (x(0) - 3) * (x(0) - 3)
    val r = runWith(one, Vector(0.0), Vector(4.0), 20, 3, Set(0)).fold(e => fail(e.toString), identity)
    assert(r.points.map(_(0)).sorted == Vector(0.0, 1.0, 2.0, 3.0, 4.0), r.points)
    assert(r.x == Vector(3.0) && r.value == 0.0 && r.evaluations == 5)
    val two: Array[Double] => Double = x => math.abs(x(0) - 1) + math.abs(x(1) + 1)
    val s = runWith(two, Vector(0.0, -1.0), Vector(2.0, 1.0), 30, 4, Set(0, 1)).fold(e => fail(e.toString), identity)
    assert(s.points.distinct.size == 9 && s.evaluations == 9 && s.x == Vector(1.0, -1.0), s.points)
  }

  it should "refuse an integer coordinate out of range or with no whole value" in {
    def bad(r: Either[BayesianFailure, BayesianMinimum]) = assert(r.left.exists(_.isInstanceOf[BayesianFailure.InvalidInput]), r)
    bad(runWith(quadratic, Vector(-1.0, -1.0), Vector(1.0, 1.0), 10, 3, Set(2)))
    bad(runWith(quadratic, Vector(-1.0, -1.0), Vector(1.0, 1.0), 10, 3, Set(-1)))
    bad(runWith(quadratic, Vector(0.2, -1.0), Vector(0.8, 1.0), 10, 3, Set(0)))
  }

  it should "answer by the posterior mean under a noisy objective" in {
    // (x - 0.3)² plus uniform noise of width 0.2, drawn from the call count: deterministic, but the best
    // observed value is often a lucky draw; the posterior mean's choice is nearer the minimiser on average
    def noisy(seed: Long): Array[Double] => Double =
      var k = 0L
      x => { k += 1; (x(0) - 0.3) * (x(0) - 0.3) + 0.2 * (probability.SplitMix64.uniform(seed, k) - 0.5) }
    val seeds = (1L to 6L).toVector
    def miss(noise: ObjectiveNoise) = seeds.map { s =>
      val r = runWith(noisy(100 + s), Vector(-2.0), Vector(2.0), 25, 6, Set.empty, noise, s).fold(e => fail(e.toString), identity)
      assert(r.predicted.isDefined == (noise == ObjectiveNoise.Noisy))
      math.abs(r.x(0) - 0.3)
    }
    val (byMean, byValue) = (miss(ObjectiveNoise.Noisy), miss(ObjectiveNoise.Deterministic))
    info(s"mean distance: posterior mean ${byMean.sum / 6}, best observed ${byValue.sum / 6}")
    assert(byMean.sum < byValue.sum)
  }

  it should "be read, like pattern search's answer, as an UncertifiedOptimum" in {
    val b: UncertifiedOptimum = run(quadratic, Vector(-2.0, -2.0), Vector(2.0, 2.0), 10, 4)
    val p: UncertifiedOptimum = minimizeDerivativeFree(quadratic, Vector(0.0, 0.0), Vector(-2.0, -2.0), Vector(2.0, 2.0),
                                                       DerivativeFreeMethod.PatternSearch, env).fold(e => fail(e.toString), identity)
    assert(b.evaluations == 10 && b.value.isFinite && b.x.size == 2)
    assert(p.evaluations > 0 && p.value < 1e-6)
  }
