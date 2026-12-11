package it.grypho.scala.leonardo
package control

import core.*
import probability.SplitMix64
import org.scalatest.flatspec.AnyFlatSpec

/** Autocovariance least squares (F_0414, AIACE F_0182): `Qw` and `Rv` recovered from a simulated record. */
class AlsTest extends AnyFlatSpec:

  private val env = new Environment()

  private def mat(rows: Vector[Double]*): _MatrixValue =
    _MatrixValue(rows.size, rows.head.size, rows.flatten.toArray)

  /** Standard normal draws, reproducible on every platform: Box–Muller over SplitMix64's uniforms. */
  private def normals(seed: Long, count: Int): Array[Double] =
    val stream = SplitMix64.at(seed, 7)
    Array.tabulate(count) { i =>
      val u1 = math.max(SplitMix64.uniform(stream, 2L * i), 1e-300)
      val u2 = SplitMix64.uniform(stream, 2L * i + 1)
      math.sqrt(-2.0 * math.log(u1)) * math.cos(2.0 * math.Pi * u2)
    }

  /** `x[k+1] = A·x + B·u + G·w`, `y = C·x + v`, `w` and `v` Gaussian with the given diagonal standard
   *  deviations, `u` a square wave; answers `(u, y)`. */
  private def simulate(a: _MatrixValue, b: _MatrixValue, c: _MatrixValue, g: _MatrixValue,
                       wSd: Vector[Double], vSd: Vector[Double], t: Int, seed: Long): (_MatrixValue, _MatrixValue) =
    val (n, p, nw) = (a.rows, c.rows, g.cols)
    val w = normals(seed, t * nw)
    val v = normals(seed + 1, t * p)
    val u = Array.tabulate(t)(k => if (k / 50) % 2 == 0 then 1.0 else -1.0)
    val y = new Array[Double](p * t)
    var x = Array.fill(n)(0.0)
    for k <- 0 until t do
      for i <- 0 until p do
        y(i * t + k) = (0 until n).map(j => c(i, j) * x(j)).sum + vSd(i) * v(k * p + i)
      x = Array.tabulate(n)(i =>
        (0 until n).map(j => a(i, j) * x(j)).sum + b(i, 0) * u(k) +
          (0 until nw).map(j => g(i, j) * wSd(j) * w(k * nw + j)).sum)
    (_MatrixValue(1, t, u), _MatrixValue(p, t, y))

  // two states, two outputs: Qw = diag(0.1, 0.05), Rv = diag(0.2, 0.3)
  private val a  = mat(Vector(0.9, 0.2), Vector(0.0, 0.7))
  private val b  = mat(Vector(0.0), Vector(1.0))
  private val c  = _MatrixValue.identity(2)
  private val d  = mat(Vector(0.0), Vector(0.0))
  private val g  = _MatrixValue.identity(2)
  private val qTrue = Vector(0.1, 0.05)
  private val rTrue = Vector(0.2, 0.3)

  private def gain(qg: Double, rg: Double): _MatrixValue =
    kalmanGain(a, c, _MatrixValue.identity(2).scale(qg), _MatrixValue.identity(2).scale(rg), env)
      .fold(f => fail(f.toString), _._1)

  private def record(seed: Long, t: Int = 20000, rSd: Vector[Double] = rTrue.map(math.sqrt)) =
    simulate(a, b, c, g, qTrue.map(math.sqrt), rSd, t, seed)

  private def estimate(m: _MatrixValue, u: _MatrixValue, y: _MatrixValue,
                       qs: CovarianceStructure = CovarianceStructure.Diagonal,
                       rs: CovarianceStructure = CovarianceStructure.Diagonal, e: Environment = env) =
    alsEstimate(a, b, c, d, g, m, u, y, 10, 50, qs, rs, e)

  private def within(got: Double, want: Double, rel: Double): Boolean = math.abs(got - want) <= rel * want

  "alsEstimate" should "recover diagonal Qw and Rv from a record, whatever stable gain filters it" in {
    // 20000 samples; measured spread over these seeds and both gains: at most 16 % (Qw), 6 % (Rv)
    for seed <- List(11L, 12L, 13L); (qg, rg) <- List((0.01, 1.0), (1.0, 0.01)) do
      val (u, y) = record(seed)
      estimate(gain(qg, rg), u, y) match
        case Left(f) => fail(s"seed $seed: $f")
        case Right(r) =>
          for i <- 0 until 2 do
            assert(within(r.qw(i, i), qTrue(i), 0.2), s"seed $seed gain ($qg, $rg): Qw $i = ${r.qw(i, i)}")
            assert(within(r.rv(i, i), rTrue(i), 0.1), s"seed $seed gain ($qg, $rg): Rv $i = ${r.rv(i, i)}")
          assert(r.qw(0, 1) == 0.0 && r.rv(0, 1) == 0.0)
          assert(r.samples == 19950 && r.lags == 10 && r.residual < 0.1)
  }

  it should "give estimates that do not depend on the gain beyond the sampling noise" in {
    // the two gains are far apart (Qw/Rv guesses 10⁻² and 10²); a model missing the −C·Āʲ⁻¹·A·M·Rv
    // term ties the answer to the gain, which this catches
    val (u, y) = record(13)
    val r1 = estimate(gain(0.01, 1.0), u, y).fold(f => fail(f.toString), identity)
    val r2 = estimate(gain(1.0, 0.01), u, y).fold(f => fail(f.toString), identity)
    for i <- 0 until 2 do
      assert(math.abs(r1.qw(i, i) - r2.qw(i, i)) <= 0.1 * qTrue(i), s"Qw $i: ${r1.qw(i, i)} vs ${r2.qw(i, i)}")
      assert(math.abs(r1.rv(i, i) - r2.rv(i, i)) <= 0.05 * rTrue(i), s"Rv $i: ${r1.rv(i, i)} vs ${r2.rv(i, i)}")
  }

  it should "estimate AIACE's two scalars on an output-disturbance model" in {
    // x' = 0.9x + u, d' = d + w (w ~ N(0, 0.01)), y = x + d + v (v ~ N(0, 0.1)): Qw = q·diag(0, 1), Rv = r
    val plant = outputDisturbanceModel(mat(Vector(0.9)), mat(Vector(1.0)), mat(Vector(1.0)), env)
      .fold(f => fail(f.toString), identity)
    val shape = mat(Vector(0.0, 0.0), Vector(0.0, 1.0))
    val m = kalmanGain(plant.a, plant.c, mat(Vector(1e-4, 0.0), Vector(0.0, 1.0)), mat(Vector(1.0)), env)
      .fold(f => fail(f.toString), _._1)
    for seed <- List(21L, 22L, 23L) do
      val (u, y) = simulate(plant.a, plant.b, plant.c, _MatrixValue.identity(2), Vector(0.0, 0.1), Vector(math.sqrt(0.1)), 20000, seed)
      alsEstimate(plant.a, plant.b, plant.c, mat(Vector(0.0)), _MatrixValue.identity(2), m, u, y, 10, 50,
                  CovarianceStructure.Scaled(shape), CovarianceStructure.Scaled(mat(Vector(1.0))), env) match
        case Left(f) => fail(s"seed $seed: $f")
        case Right(r) =>
          // measured: q within 6 %, r within 2 %
          assert(within(r.qw(1, 1), 0.01, 0.1), s"seed $seed: q = ${r.qw(1, 1)}")
          assert(r.qw(0, 0) == 0.0 && r.qw(0, 1) == 0.0, "the shape is kept")
          assert(within(r.rv(0, 0), 0.1, 0.05), s"seed $seed: r = ${r.rv(0, 0)}")
  }

  it should "scale Rv by k² and keep Qw when the outputs are measured in units k times smaller" in {
    val (u, y) = record(12)
    val k  = 1000.0
    val m  = gain(0.1, 0.1)
    val r1 = estimate(m, u, y).fold(f => fail(f.toString), identity)
    val r2 = alsEstimate(a, b, c.scale(k), d.scale(k), g, m.scale(1 / k), u, y.scale(k), 10, 50,
                         CovarianceStructure.Diagonal, CovarianceStructure.Diagonal, env).fold(f => fail(f.toString), identity)
    for i <- 0 until 2 do
      assert(math.abs(r2.qw(i, i) - r1.qw(i, i)) <= 1e-6 * r1.qw(i, i), s"Qw $i: ${r1.qw(i, i)} vs ${r2.qw(i, i)}")
      assert(math.abs(r2.rv(i, i) - k * k * r1.rv(i, i)) <= 1e-6 * k * k * r1.rv(i, i), s"Rv $i")
  }

  it should "answer a full Rv when its estimate is semidefinite, and hold it to the cone otherwise (F_0416)" in {
    // true Rv = diag(0.2, 0): the second variance's estimate falls either side of zero with the seed
    val m = gain(0.1, 0.1)
    val (u1, y1) = record(34, 5000, Vector(math.sqrt(0.2), 0.0))
    estimate(m, u1, y1, rs = CovarianceStructure.Full) match
      case Right(r) =>
        assert(within(r.rv(0, 0), 0.2, 0.05) && r.rv(0, 1) == r.rv(1, 0), r.toString)
      case Left(f) => fail(f.toString)
    // seed 35: the unconstrained second variance is negative; the fit over the cone answers a semidefinite Rv whose
    // residual is no worse than the diagonal fit's, a subset of the cone (the diagonal one holds that variance at 0)
    val (u2, y2) = record(35, 5000, Vector(math.sqrt(0.2), 0.0))
    val diagonal = estimate(m, u2, y2).fold(f => fail(f.toString), identity)
    estimate(m, u2, y2, rs = CovarianceStructure.Full) match
      case Right(r) =>
        val rv = r.rv
        assert(rv(0, 1) == rv(1, 0) && rv(1, 1) >= 0.0 && rv(0, 0) * rv(1, 1) >= rv(0, 1) * rv(0, 1) - 1e-12 * rv(0, 0),
               rv.toString)
        assert(within(rv(0, 0), 0.2, 0.06), rv.toString)
        assert(r.residual <= diagonal.residual * (1 + 1e-6), s"${r.residual} vs ${diagonal.residual}")
      case Left(f) => fail(f.toString)
  }

  it should "hold a diagonal entry at 0 where the unconstrained least squares would go negative" in {
    val (u, y) = record(35, 5000, Vector(math.sqrt(0.2), 0.0))
    estimate(gain(0.1, 0.1), u, y) match
      case Right(r) => assert(r.rv(1, 1) == 0.0 && within(r.rv(0, 0), 0.2, 0.06), r.toString)
      case Left(f)  => fail(f.toString)
  }

  it should "decline unknowns the autocovariances cannot tell apart" in {
    // both columns of G move the first state only: their two variances enter every autocovariance alike
    val gTwin = mat(Vector(1.0, 1.0), Vector(0.0, 0.0))
    val (u, y) = record(11, 3000)
    alsEstimate(a, b, c, d, gTwin, gain(0.1, 0.1), u, y, 10, 50, CovarianceStructure.Diagonal,
                CovarianceStructure.Diagonal, env) match
      case Left(AlsFailure.NotIdentifiable(rank, 4)) => assert(rank == 3)
      case other => fail(s"expected NotIdentifiable: $other")
  }

  it should "decline too few equations, an unstable filter, the budget and malformed input" in {
    val (u, y) = record(11, 3000)
    // p²·(lags + 1) = 4 equations for 3 + 3 unknowns
    assert(alsEstimate(a, b, c, d, g, gain(0.1, 0.1), u, y, 0, 50, CovarianceStructure.Full,
                       CovarianceStructure.Full, env) == Left(AlsFailure.TooFewEquations(4, 6)))
    // no gain on an unstable plant: A − A·M·C = A
    val unstable = mat(Vector(1.1, 0.0), Vector(0.0, 0.5))
    assert(alsEstimate(unstable, b, c, d, g, mat(Vector(0.0, 0.0), Vector(0.0, 0.0)), u, y, 10, 50,
                       CovarianceStructure.Diagonal, CovarianceStructure.Diagonal, env) == Left(AlsFailure.UnstableFilter))
    assert(estimate(gain(0.1, 0.1), u, y, e = env.withLimit(Limit.MaxAlsWork, 1000)) match
      case Left(AlsFailure.TooLarge(_, 1000)) => true
      case _                                  => false)
    // k = 4 unknowns: the k×k decomposition reading the rank is 4³ = 64 units
    assert(estimate(gain(0.1, 0.1), u, y, e = env.withLimit(Limit.MaxSvdWork, 10)) == Left(AlsFailure.TooLarge(64.0, 10)))
    def invalid(r: Either[AlsFailure, AlsEstimate]) = r match
      case Left(AlsFailure.InvalidInput(_)) => true
      case _                                => false
    val m = gain(0.1, 0.1)
    assert(invalid(alsEstimate(a, b, c, d, g, m, u, y, -1, 50, CovarianceStructure.Diagonal, CovarianceStructure.Diagonal, env)))
    assert(invalid(alsEstimate(a, b, c, d, g, m, u, y, 10, 2995, CovarianceStructure.Diagonal, CovarianceStructure.Diagonal, env)))
    assert(invalid(alsEstimate(a, b, c, d, g, mat(Vector(0.1), Vector(0.1)), u, y, 10, 50, CovarianceStructure.Diagonal,
                               CovarianceStructure.Diagonal, env)), "a gain that is not n×p")
    assert(invalid(alsEstimate(a, b, c, d, g, m, u, y, 10, 50,
                               CovarianceStructure.Scaled(mat(Vector(1.0, 2.0), Vector(2.0, 1.0))), CovarianceStructure.Diagonal, env)),
           "an indefinite shape")
    assert(invalid(alsEstimate(a, b, c, d, g, m, u, y, 10, 50,
                               CovarianceStructure.Scaled(mat(Vector(1.0))), CovarianceStructure.Diagonal, env)),
           "a shape of the wrong size")
  }
