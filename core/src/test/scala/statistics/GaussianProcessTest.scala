package it.grypho.scala.leonardo
package statistics

import org.scalatest.flatspec.AnyFlatSpec

import core.*
import probability.SplitMix64

/** F_0331: Gaussian-process regression — the posterior against a hand computation, interpolation,
 *  the units rule, the hyperparameter search recovering a known length scale. */
class GaussianProcessTest extends AnyFlatSpec:

  private val env = new Environment()
  private def fit(x: Vector[Vector[Double]], y: Vector[Double], kernel: GpKernel, h: GpHyper): GpModel =
    gpFit(x, y, kernel, h, env).fold(f => fail(s"no fit: $f"), identity)

  "gpFit" should "match the posterior computed by hand for two points" in {
    // y = (3, 1): mean 2, standard deviation 1, so the standardised outputs are (1, -1).
    val x  = Vector(Vector(0.0), Vector(1.0))
    val g  = fit(x, Vector(3.0, 1.0), GpKernel.SquaredExponential, GpHyper(Vector(1.0), 1.0, 0.0))
    val r  = math.exp(-0.5)                       // k(0, 1)
    val det = 1.0 - r * r
    val inv = Array(Array(1.0 / det, -r / det), Array(-r / det, 1.0 / det))
    val ys  = Array(1.0, -1.0)
    val alpha = Array(inv(0)(0) * ys(0) + inv(0)(1) * ys(1), inv(1)(0) * ys(0) + inv(1)(1) * ys(1))
    val p   = 0.25
    val k   = Array(math.exp(-0.5 * p * p), math.exp(-0.5 * (p - 1) * (p - 1)))
    val mean = 2.0 + k(0) * alpha(0) + k(1) * alpha(1)
    val quad = k(0) * (inv(0)(0) * k(0) + inv(0)(1) * k(1)) + k(1) * (inv(1)(0) * k(0) + inv(1)(1) * k(1))
    val pred = g.predict(Vector(p))
    assert(math.abs(pred.mean - mean) < 1e-8, pred)
    assert(math.abs(pred.variance - (1.0 - quad)) < 1e-8, pred)
    val lml = -0.5 * (ys(0) * alpha(0) + ys(1) * alpha(1)) - 0.5 * math.log(det) - math.log(2 * math.Pi)
    assert(math.abs(g.logMarginalLikelihood - lml) < 1e-8)
  }

  it should "interpolate noise-free data, with no variance left at the data" in {
    val x = Vector.tabulate(8)(i => Vector(i * 0.5))
    val y = x.map(p => math.sin(p(0)) + 3.0)
    for kernel <- GpKernel.values do
      val g = fit(x, y, kernel, GpHyper(Vector(1.0), 1.0, 0.0))
      for (p, v) <- x.zip(y) do
        val pr = g.predict(p)
        assert(math.abs(pr.mean - v) < 1e-5, s"$kernel at $p: $pr")
        assert(pr.variance < 1e-6, s"$kernel at $p: $pr")
      // away from the data the process is uncertain
      assert(g.predict(Vector(20.0)).variance > 0.1)
  }

  it should "answer in the outputs' units, its variances being relative to the data's (the units rule)" in {
    val x  = Vector.tabulate(6)(i => Vector(i.toDouble))
    val y  = x.map(p => math.cos(p(0)) + 0.1 * p(0))
    val h  = GpHyper(Vector(1.5), 1.0, 1e-4)
    val g1 = fit(x, y, GpKernel.Matern52, h)
    // inputs times 1000 with the length scale, outputs times 1e-6 plus an offset
    val g2 = fit(x.map(_.map(_ * 1000)), y.map(_ * 1e-6 + 7.0), GpKernel.Matern52, h.copy(lengthScales = Vector(1500.0)))
    for p <- Vector(0.3, 2.7, 4.9) do
      val a = g1.predict(Vector(p))
      val b = g2.predict(Vector(p * 1000))
      assert(math.abs((b.mean - 7.0) / 1e-6 - a.mean) < 1e-6 * math.max(1.0, math.abs(a.mean)))
      assert(math.abs(b.variance / 1e-12 - a.variance) < 1e-6 * math.max(1e-6, a.variance))
  }

  it should "refuse malformed data and too many points" in {
    val x = Vector(Vector(0.0), Vector(1.0))
    val h = GpHyper(Vector(1.0), 1.0, 0.0)
    assert(gpFit(x, Vector(1.0), GpKernel.Matern32, h, env).isLeft)
    assert(gpFit(Vector(Vector(0.0), Vector(1.0, 2.0)), Vector(1.0, 2.0), GpKernel.Matern32, h, env).isLeft)
    assert(gpFit(x, Vector(1.0, Double.NaN), GpKernel.Matern32, h, env).isLeft)
    assert(gpFit(x, Vector(1.0, 2.0), GpKernel.Matern32, h.copy(lengthScales = Vector(0.0)), env).isLeft)
    assert(gpFit(x, Vector(1.0, 2.0), GpKernel.Matern32, h.copy(noiseVariance = -1.0), env).isLeft)
    val small = env.withLimit(Limit.MaxGpPoints, 1)
    assert(gpFit(x, Vector(1.0, 2.0), GpKernel.Matern32, h, small) == Left(GpFailure.TooManyPoints(2, 1)))
  }

  it should "condition duplicated noise-free points through the jitter, and say so" in {
    val x = Vector(Vector(1.0), Vector(1.0), Vector(2.0))
    val g = fit(x, Vector(1.0, 1.0, 0.0), GpKernel.SquaredExponential, GpHyper(Vector(1.0), 1.0, 0.0))
    assert(g.noiseUsed > 0.0 && g.noiseUsed <= 1e-6)
  }

  /** `n` standard normal draws from SplitMix64 by Box-Muller, the same on every platform up to rounding. */
  private def normals(n: Int, seed: Long): Array[Double] =
    Array.tabulate(n) { i =>
      val u1 = SplitMix64.uniform(seed, 2L * i)
      val u2 = SplitMix64.uniform(seed, 2L * i + 1)
      math.sqrt(-2.0 * math.log(u1)) * math.cos(2 * math.Pi * u2)
    }

  "gpFitHyper" should "recover the length scale of a process sampled from the prior" in {
    val n  = 40
    val xs = Array.tabulate(n)(i => Array(i * 0.1))
    val ls = 0.5
    val k  = Array.tabulate(n * n)(ij => GpCore.covariance(GpKernel.SquaredExponential, Array(ls), 1.0, xs(ij / n), xs(ij % n)))
    for i <- 0 until n do k(i * n + i) += 1e-8
    assert(GpCore.cholesky(k, n))
    val z = normals(n, 42L)
    val y = Vector.tabulate(n)(i => (0 to i).map(j => k(i * n + j) * z(j)).sum)
    val g = optimize.gpFitHyper(xs.map(_.toVector).toVector, y, GpKernel.SquaredExponential, 7L, env)
      .fold(f => fail(s"no fit: $f"), identity)
    val found = g.hyper.lengthScales.head
    info(s"length scale found: $found (sampled with $ls)")
    assert(found > ls / 2 && found < ls * 2, g.hyper)
    // the fitted process predicts the sample between its points
    val mid = g.predict(Vector(1.05))
    assert(math.abs(mid.mean - 0.5 * (y(10) + y(11))) < 0.1 * (y.max - y.min))
  }

  it should "rescale its length scale with the inputs and nothing else" in {
    val x  = Vector.tabulate(12)(i => Vector(i * 0.4))
    val y  = x.map(p => math.sin(1.3 * p(0)) * math.exp(-0.1 * p(0)))
    val g1 = optimize.gpFitHyper(x, y, GpKernel.Matern52, 3L, env).fold(f => fail(f.toString), identity)
    val g2 = optimize.gpFitHyper(x.map(_.map(_ * 1024)), y.map(_ * 8.0), GpKernel.Matern52, 3L, env).fold(f => fail(f.toString), identity)
    val (l1, l2) = (g1.hyper.lengthScales.head, g2.hyper.lengthScales.head)
    assert(math.abs(l2 / 1024 - l1) < 1e-6 * l1, s"$l1 against ${l2 / 1024}")
    assert(math.abs(g2.hyper.signalVariance - g1.hyper.signalVariance) < 1e-6 * g1.hyper.signalVariance)
  }
