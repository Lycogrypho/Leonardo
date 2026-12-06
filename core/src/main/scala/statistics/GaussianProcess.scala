package it.grypho.scala.leonardo
package statistics

import core.*

/** The covariance function of a Gaussian process (F_0331): `k(x, x') = s²·ρ(r)`, where `r` is the
 *  distance between the two inputs with each coordinate divided by its own length scale. */
enum GpKernel:
  /** `ρ(r) = exp(−r²/2)`: infinitely differentiable sample paths. */
  case SquaredExponential
  /** Matérn with `ν = 3/2`, `ρ(r) = (1 + √3·r)·exp(−√3·r)`: once differentiable sample paths. */
  case Matern32
  /** Matérn with `ν = 5/2`, `ρ(r) = (1 + √5·r + 5r²/3)·exp(−√5·r)`: twice differentiable, the usual
   *  choice for Bayesian optimisation. */
  case Matern52

  /** The correlation at scaled distance `r`.
   *  @param r the scaled distance, `≥ 0`
   *  @return `ρ(r)`, in `(0, 1]` */
  def correlation(r: Double): Double = this match
    case SquaredExponential => math.exp(-0.5 * r * r)
    case Matern32 =>
      val a = math.sqrt(3.0) * r
      (1.0 + a) * math.exp(-a)
    case Matern52 =>
      val a = math.sqrt(5.0) * r
      (1.0 + a + a * a / 3.0) * math.exp(-a)

/** The hyperparameters of a Gaussian process (F_0331).
 *
 *  **The variances are relative to the outputs' own variance**: the process is fitted to the outputs
 *  centred on their mean and divided by their standard deviation, so `signalVariance = 1` is a process
 *  that varies as much as the data does, whatever the outputs' units.  The length scales are in the
 *  inputs' own units, one per input.
 *
 *  @param lengthScales   one per input, positive
 *  @param signalVariance `s²`, positive, relative to the outputs' variance
 *  @param noiseVariance  `σ²`, `≥ 0`, relative to the outputs' variance; `0` interpolates the data
 */
final case class GpHyper(lengthScales: Vector[Double], signalVariance: Double, noiseVariance: Double)

/** The posterior at one point (F_0331).
 *  @param mean     the posterior mean, in the outputs' units
 *  @param variance the posterior variance of the latent function (the noise excluded), `≥ 0` */
final case class GpPrediction(mean: Double, variance: Double)

/** Why a Gaussian process was not fitted (F_0331). */
enum GpFailure:
  /** The data or the hyperparameters are malformed.
   *  @param detail what is wrong */
  case InvalidInput(detail: String)
  /** More points than `Limit.MaxGpPoints`: each fit is a Cholesky factorisation of `n³/3` operations.
   *  @param points the points given
   *  @param limit  the budget */
  case TooManyPoints(points: Int, limit: Long)
  /** The covariance matrix is not positive definite even with the largest jitter, `10⁻⁶` of its
   *  diagonal, added: points closer than the length scales resolve, with no noise to separate them. */
  case NotPositiveDefinite

/** A Gaussian process conditioned on data (F_0331): [[gpFit]]'s answer.
 *
 *  Holds the Cholesky factor of `K + σ²I` and `α = (K + σ²I)⁻¹·y`, both computed by two triangular
 *  solves, never by an inverse (the conditioning rule).  A prediction costs `O(n)` for the mean and
 *  `O(n²)` for the variance.
 *
 *  @param kernel    the covariance function
 *  @param hyper     the hyperparameters, as given or as found
 *  @param inputs    the inputs, one row per point
 *  @param outputs   the outputs, in their own units
 *  @param noiseUsed the noise variance actually used, relative to the outputs' variance: the given one,
 *                   or the jitter `10⁻¹⁰`, `10⁻⁸` or `10⁻⁶` of `s²` that made the factorisation
 *                   succeed when that was larger
 */
final class GpModel private[leonardo] (val kernel: GpKernel, val hyper: GpHyper, val inputs: Vector[Vector[Double]],
                                       val outputs: Vector[Double], val noiseUsed: Double, fit: GpCore):

  /** The posterior at `x`.
   *  @param x a point, as many coordinates as the inputs
   *  @return the mean and the latent variance there
   *  @throws IllegalArgumentException when `x` has another dimension */
  def predict(x: Vector[Double]): GpPrediction =
    require(x.size == fit.d, s"a point needs ${fit.d} coordinates, not ${x.size}")
    val (m, v) = fit.predict(x.toArray)
    GpPrediction(m, v)

  /** The log marginal likelihood of the outputs under this process, `log p(y)`, in the outputs' own units.
   *  @return the log density */
  def logMarginalLikelihood: Double = fit.logLikelihood

  /** The internal posterior, for a caller in the library that predicts many points. */
  private[leonardo] def core: GpCore = fit

  override def toString: String = s"GpModel($kernel, $hyper, ${inputs.size} points)"

/** The arithmetic of a fitted process over plain arrays (F_0331): what [[GpModel]] wraps and the
 *  hyperparameter search calls thousands of times. */
private[leonardo] final class GpCore(val x: Array[Array[Double]], val d: Int, kernel: GpKernel, ls: Array[Double],
                                     s2: Double, val mean: Double, val scale: Double,
                                     l: Array[Double], alpha: Array[Double], val stdLogLikelihood: Double):
  private val n = x.length

  /** The log likelihood in the outputs' units: the standardised one less `n·ln(scale)`. */
  def logLikelihood: Double = stdLogLikelihood - n * math.log(scale)

  /** The mean and latent variance at `p`, in the outputs' units. */
  def predict(p: Array[Double]): (Double, Double) =
    val k = new Array[Double](n)
    var i = 0
    while i < n do { k(i) = GpCore.covariance(kernel, ls, s2, p, x(i)); i += 1 }
    var mu = 0.0
    i = 0
    while i < n do { mu += k(i) * alpha(i); i += 1 }
    GpCore.forward(l, n, k)
    var vv = 0.0
    i = 0
    while i < n do { vv += k(i) * k(i); i += 1 }
    (mean + scale * mu, scale * scale * math.max(0.0, s2 - vv))

private[leonardo] object GpCore:
  /** The jitters tried in turn, relative to `s²` (the largest entry of `K`): relative, so the verdict
   *  does not move with the outputs' units (the 2.11 rule). */
  val Jitters: Vector[Double] = Vector(1e-10, 1e-8, 1e-6)

  /** `k(a, b)`. */
  def covariance(kernel: GpKernel, ls: Array[Double], s2: Double, a: Array[Double], b: Array[Double]): Double =
    var r2 = 0.0
    var i  = 0
    while i < a.length do
      val t = (a(i) - b(i)) / ls(i)
      r2 += t * t
      i += 1
    s2 * kernel.correlation(math.sqrt(r2))

  /** Solves `L·v = b` in place (`L` lower triangular, row-major `n×n`). */
  def forward(l: Array[Double], n: Int, b: Array[Double]): Unit =
    var i = 0
    while i < n do
      var t = b(i)
      var k = 0
      while k < i do { t -= l(i * n + k) * b(k); k += 1 }
      b(i) = t / l(i * n + i)
      i += 1

  /** Solves `Lᵀ·v = b` in place. */
  def backward(l: Array[Double], n: Int, b: Array[Double]): Unit =
    var i = n - 1
    while i >= 0 do
      var t = b(i)
      var k = i + 1
      while k < n do { t -= l(k * n + i) * b(k); k += 1 }
      b(i) = t / l(i * n + i)
      i -= 1

  /** Factors `a` (row-major `n×n`, symmetric) in place into its lower Cholesky factor.
   *  @return whether every pivot was positive */
  def cholesky(a: Array[Double], n: Int): Boolean =
    var ok = true
    var j  = 0
    while ok && j < n do
      var s = a(j * n + j)
      var k = 0
      while k < j do { s -= a(j * n + k) * a(j * n + k); k += 1 }
      if !(s > 0.0) || !s.isFinite then ok = false
      else
        val dj = math.sqrt(s)
        a(j * n + j) = dj
        var i = j + 1
        while i < n do
          var t = a(i * n + j)
          k = 0
          while k < j do { t -= a(i * n + k) * a(j * n + k); k += 1 }
          a(i * n + j) = t / dj
          i += 1
      j += 1
    ok

  /** The outputs' centre and scale: the mean, and the standard deviation, else `|mean|`, else 1. */
  def standardisation(y: Array[Double]): (Double, Double) =
    val m  = y.sum / y.length
    val sd = math.sqrt(y.map(v => (v - m) * (v - m)).sum / y.length)
    (m, if sd > 0.0 then sd else if m != 0.0 then math.abs(m) else 1.0)

  /** The process conditioned on standardised data, or `None` when no jitter makes `K + σ²I` positive
   *  definite; with the noise variance it used. */
  def condition(x: Array[Array[Double]], ystd: Array[Double], mean: Double, scale: Double, kernel: GpKernel,
                ls: Array[Double], s2: Double, noise: Double): Option[(GpCore, Double)] =
    val n = x.length
    val d = if n == 0 then 0 else x(0).length
    val base = new Array[Double](n * n)
    var i = 0
    while i < n do
      var j = 0
      while j <= i do
        val k = covariance(kernel, ls, s2, x(i), x(j))
        base(i * n + j) = k
        base(j * n + i) = k
        j += 1
      i += 1
    Jitters.iterator.map(j => math.max(noise, j * s2)).distinct.map { eff =>
      val a = base.clone()
      i = 0
      while i < n do { a(i * n + i) += eff; i += 1 }
      Option.when(cholesky(a, n)) {
        val alpha = ystd.clone()
        forward(a, n, alpha)
        var fit = 0.0
        i = 0
        while i < n do { fit += alpha(i) * alpha(i); i += 1 }
        backward(a, n, alpha)
        var logDet = 0.0
        i = 0
        while i < n do { logDet += math.log(a(i * n + i)); i += 1 }
        val lml = -0.5 * fit - logDet - 0.5 * n * math.log(2 * math.Pi)
        (GpCore(x, d, kernel, ls, s2, mean, scale, a, alpha, lml), eff)
      }
    }.collectFirst { case Some(r) => r }

/** The data of a Gaussian process checked and copied into arrays, or why it is refused (F_0331). */
private[leonardo] def gpData(x: Vector[Vector[Double]], y: Vector[Double],
                             env: Environment): Either[GpFailure, (Array[Array[Double]], Array[Double])] =
  import GpFailure.*
  val n = x.size
  val limit = env.limits(Limit.MaxGpPoints)
  if n == 0 then Left(InvalidInput("there are no points"))
  else if y.size != n then Left(InvalidInput(s"$n points need $n outputs, not ${y.size}"))
  else if n > limit then Left(TooManyPoints(n, limit))
  else
    val d = x.head.size
    if d == 0 then Left(InvalidInput("a point needs at least one coordinate"))
    else x.indices.collectFirst {
      case i if x(i).size != d             => s"point $i has ${x(i).size} coordinates, not $d"
      case i if x(i).exists(!_.isFinite)   => s"point $i has a coordinate that is not a finite number"
      case i if !y(i).isFinite             => s"output $i is not a finite number"
    } match
      case Some(why) => Left(InvalidInput(why))
      case None      => Right((x.map(_.toArray).toArray, y.toArray))

/** A Gaussian process with the given hyperparameters conditioned on data (F_0331).
 *
 *  The outputs are centred on their mean and divided by their standard deviation before the fit, so
 *  the prior mean is the data's mean and the variances in `hyper` are relative to the data's variance;
 *  predictions come back in the outputs' units.  One Cholesky factorisation of `K + σ²I`, never an
 *  inverse; when it fails the noise is raised to a jitter of `10⁻¹⁰`, `10⁻⁸`, then `10⁻⁶` of `s²`
 *  (relative, so the verdict does not move with the units), and [[GpModel.noiseUsed]] reports what was
 *  used.  The hyperparameters are found by `optimize.gpFitHyper`.
 *
 *  @param x      the inputs, one row per point, all of one dimension
 *  @param y      the outputs, one per point
 *  @param kernel the covariance function
 *  @param hyper  the hyperparameters
 *  @param env    the budget `Limit.MaxGpPoints`
 *  @return the conditioned process, or why there is none
 */
def gpFit(x: Vector[Vector[Double]], y: Vector[Double], kernel: GpKernel, hyper: GpHyper,
          env: Environment): Either[GpFailure, GpModel] =
  import GpFailure.*
  gpData(x, y, env).flatMap { (xs, ys) =>
    val d = xs(0).length
    if hyper.lengthScales.size != d then Left(InvalidInput(s"the inputs have $d coordinates and need $d length scales"))
    else if hyper.lengthScales.exists(l => !(l > 0.0) || !l.isFinite) then Left(InvalidInput("a length scale is not a positive number"))
    else if !(hyper.signalVariance > 0.0) || !hyper.signalVariance.isFinite then Left(InvalidInput("the signal variance is not a positive number"))
    else if !(hyper.noiseVariance >= 0.0) || !hyper.noiseVariance.isFinite then Left(InvalidInput("the noise variance is not a number ≥ 0"))
    else
      val (m, c) = GpCore.standardisation(ys)
      val ystd   = ys.map(v => (v - m) / c)
      GpCore.condition(xs, ystd, m, c, kernel, hyper.lengthScales.toArray, hyper.signalVariance, hyper.noiseVariance) match
        case None              => Left(NotPositiveDefinite)
        case Some((core, eff)) => Right(GpModel(kernel, hyper, x, y, eff, core))
  }
