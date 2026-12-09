package it.grypho.scala.leonardo
package optimize

import core.*
import statistics.{GpCore, GpFailure, GpHyper, GpKernel, GpModel, gpData}
import probability.SplitMix64

import scala.collection.mutable.ArrayBuffer

/** The hyperparameters of a Gaussian process that maximise its log marginal likelihood (F_0331).
 *
 *  **Uncertified**: the likelihood is not convex, so the answer is the best of a few local searches —
 *  pattern search (F_0302) over the logarithms of the length scales, the signal variance and the noise
 *  variance, from a default start (each length scale half its input's range, `s² = 1`, `σ² = 10⁻⁴`) and
 *  two starts drawn by the library's SplitMix64 from `seed`, so the same call gives the same answer on
 *  every platform up to rounding.  Each search stops at a step of `0.5·10⁻²` of its box, a few percent
 *  of each hyperparameter, which is all a surrogate needs.  The search box is each length scale from a hundredth to ten times its
 *  input's range, `s²` from `10⁻²` to `10²` and `σ²` from `10⁻⁸` to `1` (both relative to the outputs'
 *  variance, see [[statistics.GpHyper]]), so rescaling an input rescales its length scale and nothing
 *  else.  The work is held to `Limit.MaxGpHyperWork`; a search that spends it keeps the best point it
 *  reached.
 *
 *  @param x      the inputs, one row per point
 *  @param y      the outputs
 *  @param kernel the covariance function
 *  @param seed   the seed of the restarts
 *  @param env    the budgets `Limit.MaxGpPoints` and `Limit.MaxGpHyperWork`
 *  @return the process conditioned at the best hyperparameters found, or why there is none
 */
def gpFitHyper(x: Vector[Vector[Double]], y: Vector[Double], kernel: GpKernel, seed: Long,
               env: Environment): Either[GpFailure, GpModel] =
  gpData(x, y, env).flatMap { (xs, ys) =>
    val (m, c) = GpCore.standardisation(ys)
    val ystd   = ys.map(v => (v - m) / c)
    val box    = HyperBox.of(xs)
    val starts = box.default +: (0 until 2).map(k => box.drawn(seed, k)).toVector
    searchHyper(xs, ystd, m, c, kernel, box, starts, env) match
      case None => Left(GpFailure.NotPositiveDefinite)
      case Some((theta, core, eff)) => Right(GpModel(kernel, box.hyper(theta), x, y, eff, core))
  }

/** The box the logarithms of the hyperparameters are searched in: `d` length scales, then `s²`, then `σ²`. */
private[optimize] final case class HyperBox(lo: Vector[Double], hi: Vector[Double]):
  private def d = lo.size - 2
  /** Each length scale half its range, `s² = 1`, `σ² = 10⁻⁴`. */
  def default: Vector[Double] = Vector.tabulate(d)(i => lo(i) + math.log(50.0)) :+ 0.0 :+ math.log(1e-4)
  /** The `k`-th start drawn from `seed`, uniform in the box. */
  def drawn(seed: Long, k: Int): Vector[Double] =
    Vector.tabulate(lo.size)(j => lo(j) + (hi(j) - lo(j)) * SplitMix64.uniform(seed, k.toLong * lo.size + j))
  /** The hyperparameters a point of the box stands for. */
  def hyper(theta: Vector[Double]): GpHyper =
    GpHyper(theta.take(d).map(math.exp), math.exp(theta(d)), math.exp(theta(d + 1)))

private[optimize] object HyperBox:
  /** The box for these inputs: each length scale between a hundredth and ten times its input's range (the
   *  largest magnitude, else 1, for an input that does not vary). */
  def of(x: Array[Array[Double]]): HyperBox =
    val d = x(0).length
    val ranges = Vector.tabulate(d) { i =>
      val col = x.map(_(i))
      val r   = col.max - col.min
      if r > 0.0 then r else { val a = col.map(math.abs).max; if a > 0.0 then a else 1.0 }
    }
    HyperBox(ranges.map(r => math.log(r / 100)) :+ math.log(1e-2) :+ math.log(1e-8),
             ranges.map(r => math.log(10 * r)) :+ math.log(1e2) :+ 0.0)

/** The best of a pattern search from each start, within `Limit.MaxGpHyperWork`: the point, the conditioned
 *  process and the noise it used; `None` when no point of any search could be conditioned. */
private[optimize] def searchHyper(x: Array[Array[Double]], ystd: Array[Double], mean: Double, scale: Double,
                                  kernel: GpKernel, box: HyperBox, starts: Vector[Vector[Double]],
                                  env: Environment): Option[(Vector[Double], GpCore, Double)] =
  val n = x.length
  val d = box.lo.size - 2
  def conditioned(theta: Array[Double]): Option[(GpCore, Double)] = conditionAt(x, ystd, mean, scale, kernel, theta)
  val objective: Array[Double] => Double =
    theta => conditioned(theta).fold(Double.PositiveInfinity)((core, _) => -core.stdLogLikelihood)
  val total    = math.max(starts.size.toLong, (env.limits(Limit.MaxGpHyperWork) / likelihoodWork(n, d)).toLong)
  val perStart = math.max(1L, total / starts.size)
  val search   = new Environment(2).withLimits(env.limits.withLimit(Limit.MaxDerivativeFreeEvaluations, perStart))
  val ends = starts.flatMap { s =>
    val start = Vector.tabulate(s.size)(j => math.min(box.hi(j), math.max(box.lo(j), s(j))))
    minimizeDerivativeFree(objective, start, box.lo, box.hi, DerivativeFreeMethod.PatternSearch, search) match
      case Right(r)                                                    => Some((r.x, r.value))
      case Left(DerivativeFreeFailure.MaxEvaluations(_, at, v)) if at.nonEmpty => Some((at, v))
      case Left(_)                                                     => None
  }.filter(_._2.isFinite)
  ends.minByOption(_._2).flatMap((theta, _) => conditioned(theta.toArray).map((core, eff) => (theta, core, eff)))

/** The process conditioned at the logarithms `theta` of the hyperparameters (`d` length scales, `s²`, `σ²`),
 *  with the noise it used. */
private[optimize] def conditionAt(x: Array[Array[Double]], ystd: Array[Double], mean: Double, scale: Double,
                                  kernel: GpKernel, theta: Array[Double]): Option[(GpCore, Double)] =
  val d = theta.length - 2
  GpCore.condition(x, ystd, mean, scale, kernel, Array.tabulate(d)(i => math.exp(theta(i))),
                   math.exp(theta(d)), math.exp(theta(d + 1)))

/** The work units of one likelihood evaluation on `n` points of dimension `d`: the factorisation's `n³/3`
 *  multiply-adds and the `n²/2` covariances, each a distance and an exponential, weighed at `20·(d + 1)`
 *  (measured: at 50 points the covariances cost more than the factorisation). */
private[optimize] def likelihoodWork(n: Int, d: Int): Double =
  val m = n.toDouble
  math.max(1.0, m * m * m / 3 + 10.0 * m * m * (d + 1))

/** How Bayesian optimisation chooses its next point (F_0331); always named. */
enum Acquisition:
  /** The expected improvement over the best value so far, `(f* − μ)·Φ(γ) + σ·φ(γ)` with
   *  `γ = (f* − μ)/σ`: large where the mean is low or the uncertainty high. */
  case ExpectedImprovement
  /** The lower confidence bound `μ − κ·σ`, minimised: a larger `κ` explores more.
   *  @param kappa the weight of the uncertainty, positive */
  case LowerConfidenceBound(kappa: Double)

/** How the objective's values are read (F_0413); always named. */
enum ObjectiveNoise:
  /** The values are the objective: the incumbent of the expected improvement is the best value observed,
   *  and the answer the point that observed it. */
  case Deterministic
  /** The values carry noise: the incumbent is the smallest **posterior mean** at the evaluated points (the
   *  plug-in noisy expected improvement), and the answer the evaluated point with the smallest posterior
   *  mean, which a lucky draw cannot win.  The process learns the noise through its noise hyperparameter. */
  case Noisy

/** What a Bayesian-optimisation run reached (F_0331): **uncertified by type**, never a
 *  [[MinimizeResult]], since nothing proves the best point evaluated is near a minimum.
 *
 *  @param x         the answer, a point evaluated
 *  @param value     the objective observed there
 *  @param points    every point evaluated, in order (integer coordinates whole)
 *  @param values    the objective at each, as `f` returned it (a non-finite value kept as it was)
 *  @param predicted under [[ObjectiveNoise.Noisy]], the surrogate's posterior mean at `x`, the value the
 *                   answer was chosen by; `None` under [[ObjectiveNoise.Deterministic]]
 */
final case class BayesianMinimum(x: Vector[Double], value: Double, points: Vector[Vector[Double]], values: Vector[Double],
                                 predicted: Option[Double]) extends UncertifiedOptimum:
  /** How many times the objective was called: every point evaluated.
   *  @return the count */
  def evaluations: Int = points.size

/** Why a Bayesian-optimisation run gave no point (F_0331). */
enum BayesianFailure:
  /** The bounds, the counts or the acquisition are malformed.
   *  @param detail what is wrong */
  case InvalidInput(detail: String)
  /** No point of the initial design had a finite value. */
  case NotEvaluable
  /** The surrogate could not be fitted.
   *  @param failure why */
  case Gp(failure: GpFailure)

/** Minimises an expensive objective over a box by Bayesian optimisation (F_0331).
 *
 *  For an objective whose evaluation is the cost — a closed-loop simulation scoring a controller tuning —
 *  where pattern search (F_0302) spends too many.  `initial` points are placed by a Latin hypercube
 *  drawn from `seed`; then each step fits a Gaussian process (Matérn 5/2, hyperparameters by
 *  [[gpFitHyper]]'s search, warm-started from the previous step's) to every point so far and evaluates
 *  `f` where the acquisition is best, found by scoring a few hundred seeded candidates and polishing the
 *  best two and the best point so far by pattern search.  The hyperparameters get a full search at the
 *  first fit and are then searched again from the previous step's every third step (with a seeded restart
 *  every sixth), the previous ones conditioned on the new data between: the likelihood search is what a
 *  step costs.  The work is done in the box scaled to the
 *  unit cube, so rescaling a variable rescales the run.  A non-finite value of `f` is kept in the history
 *  and given to the surrogate as the worst finite value seen.  **Deterministic**: every random choice
 *  comes from SplitMix64 and `seed`, so a deterministic `f` gives the same run every time and the same
 *  initial design on every platform; after it each platform's `exp` and `log` may steer the run slightly
 *  differently.  **Uncertified**: the answer is the best point evaluated, a [[BayesianMinimum]].
 *
 *  @param f           the objective, called with a fresh array it may not keep
 *  @param lo          lower bounds, finite
 *  @param hi          upper bounds, finite, `≥ lo` (equal bounds fix the variable)
 *  @param evaluations the evaluations of `f` in all, at most `Limit.MaxBayesianEvaluations` and
 *                     `Limit.MaxGpPoints`
 *  @param initial     how many of them the initial design makes, `1 … evaluations`
 *  @param acquisition how the next point is chosen, named
 *  @param seed        the seed of every random choice
 *  @param env         the budgets
 *  @return the best point evaluated with the run's history, or why there is none
 */
def bayesianMinimize(f: Array[Double] => Double, lo: Vector[Double], hi: Vector[Double], evaluations: Int, initial: Int,
                     acquisition: Acquisition, seed: Long, env: Environment): Either[BayesianFailure, BayesianMinimum] =
  bayesianMinimize(f, lo, hi, evaluations, initial, acquisition, Set.empty, ObjectiveNoise.Deterministic, seed, env)

/** [[bayesianMinimize]] with integer coordinates and a named reading of the values (F_0413, AIACE/L_0006).
 *
 *  **Integer coordinates** take whole values only, their bounds rounded inwards.  Each whole value owns an
 *  equal cell of the unit cube, and a point is stored for the surrogate at its cell's centre, the value
 *  actually evaluated (Garrido-Merchán and Hernández-Lobato's transformation: the acquisition is flat
 *  between whole values rather than interpolating them).  The initial design's duplicates are dropped, the
 *  polishing search runs in the variables' own units with its integer steps, a proposal already evaluated
 *  gives way to the next best, and a box with only integer coordinates stops once every point is evaluated.
 *  With no integer coordinate and [[ObjectiveNoise.Deterministic]] the run is the eight-argument form's.
 *
 *  @param f           the objective, called with a fresh array it may not keep
 *  @param lo          lower bounds, finite
 *  @param hi          upper bounds, finite, `≥ lo`
 *  @param evaluations the evaluations of `f` in all
 *  @param initial     how many of them the initial design makes, `1 … evaluations`
 *  @param acquisition how the next point is chosen, named
 *  @param integer     the 0-based indices of the integer coordinates
 *  @param noise       how the values are read, named
 *  @param seed        the seed of every random choice
 *  @param env         the budgets
 *  @return the answer with the run's history, or why there is none
 */
def bayesianMinimize(f: Array[Double] => Double, lo: Vector[Double], hi: Vector[Double], evaluations: Int, initial: Int,
                     acquisition: Acquisition, integer: Set[Int], noise: ObjectiveNoise, seed: Long,
                     env: Environment): Either[BayesianFailure, BayesianMinimum] =
  import BayesianFailure.*
  val d     = lo.size
  val limit = math.min(env.limits(Limit.MaxBayesianEvaluations), env.limits(Limit.MaxGpPoints))
  val problem =
    if d == 0 then Some("there are no variables")
    else if hi.size != d then Some(s"the bounds need $d entries each")
    else if (0 until d).exists(i => !lo(i).isFinite || !hi(i).isFinite) then Some("every bound must be a finite number")
    else if (0 until d).exists(i => lo(i) > hi(i)) then Some("a lower bound is above its upper bound")
    else if initial < 1 || initial > evaluations then Some("the initial design needs 1 to `evaluations` points")
    else if evaluations > limit then Some(s"at most $limit evaluations (Limit.MaxBayesianEvaluations, Limit.MaxGpPoints)")
    else if integer.exists(i => i < 0 || i >= d) then Some(s"an integer coordinate's index must be 0 to ${d - 1}")
    else if integer.exists(i => math.ceil(lo(i)) > math.floor(hi(i))) then
      Some("an integer coordinate has no whole value between its bounds")
    else acquisition match
      case Acquisition.LowerConfidenceBound(k) if !(k > 0.0) || !k.isFinite => Some("kappa must be a positive number")
      case _ => None
  problem match
    case Some(why) => Left(InvalidInput(why))
    case None      => BayesianRun(f, lo, hi, acquisition, integer, noise, seed, env).run(evaluations, initial)

/** One Bayesian-optimisation run's state: the points in the unit cube and the values. */
private final class BayesianRun(f: Array[Double] => Double, lo: Vector[Double], hi: Vector[Double],
                                acquisition: Acquisition, integer: Set[Int], noise: ObjectiveNoise, seed: Long,
                                env: Environment):
  private val d      = lo.size
  private val width  = Vector.tabulate(d)(i => hi(i) - lo(i))
  private val zs     = ArrayBuffer.empty[Array[Double]]
  private val raw    = ArrayBuffer.empty[Double]
  private val seen   = scala.collection.mutable.Set.empty[Vector[Double]]
  private val design = SplitMix64.at(seed, 0)
  private val jitter = SplitMix64.at(seed, 1)
  // an integer coordinate's whole values loI … hiI, each owning an equal cell of [0, 1]
  private val isInt = Array.tabulate(d)(integer.contains)
  private val loI   = Array.tabulate(d)(i => math.ceil(lo(i)))
  private val hiI   = Array.tabulate(d)(i => math.floor(hi(i)))
  private def span(i: Int): Double = hiI(i) - loI(i) + 1
  private def fixed(i: Int): Boolean = if isInt(i) then loI(i) == hiI(i) else width(i) == 0.0
  /** Every coordinate integer or fixed, with this many points in all. */
  private val gridSize: Option[Double] =
    Option.when((0 until d).forall(i => isInt(i) || fixed(i)))((0 until d).map(i => if isInt(i) then span(i) else 1.0).product)

  private def coord(i: Int, z: Double): Double =
    if isInt(i) then math.min(hiI(i), math.max(loI(i), loI(i) + math.floor(span(i) * z))) else lo(i) + width(i) * z
  private def point(z: Array[Double]): Vector[Double] = Vector.tabulate(d)(i => coord(i, z(i)))
  /** `z` with each integer coordinate at its cell's centre: the point the objective is evaluated at. */
  private def snapped(z: Array[Double]): Array[Double] =
    if integer.isEmpty then z
    else Array.tabulate(d)(i => if isInt(i) then (coord(i, z(i)) - loI(i) + 0.5) / span(i) else z(i))
  /** The cube point of a point in the variables' units. */
  private def cubeOf(x: Array[Double]): Array[Double] =
    Array.tabulate(d)(i =>
      if isInt(i) then (x(i) - loI(i) + 0.5) / span(i) else if width(i) == 0.0 then 0.0 else (x(i) - lo(i)) / width(i))
  private def evaluate(z: Array[Double]): Unit =
    val s = snapped(z)
    val p = point(s)
    zs += s; seen += p; raw += f(p.toArray)
  private def exhausted: Boolean = gridSize.exists(n => seen.size.toDouble >= n)

  /** A Latin hypercube of `m` points: each coordinate one point in each of `m` equal cells, the cells
   *  shuffled per coordinate by sorting seeded keys. */
  private def hypercube(m: Int): Vector[Array[Double]] =
    val cells = Vector.tabulate(d) { i =>
      val order = (0 until m).sortBy(k => SplitMix64.uniform(design, i.toLong * m + k))
      val cell  = new Array[Int](m)
      order.zipWithIndex.foreach((k, c) => cell(k) = c)
      cell
    }
    Vector.tabulate(m)(k => Array.tabulate(d) { i =>
      if fixed(i) then 0.0 else (cells(i)(k) + SplitMix64.uniform(jitter, i.toLong * m + k)) / m
    })

  def run(evaluations: Int, initial: Int): Either[BayesianFailure, BayesianMinimum] =
    // integer coordinates can round two design points onto one: each is evaluated once
    hypercube(initial).foreach(z => if !seen.contains(point(snapped(z))) then evaluate(z))
    if !raw.exists(_.isFinite) then Left(BayesianFailure.NotEvaluable)
    else
      var theta: Option[Vector[Double]] = None
      var failure: Option[GpFailure]     = None
      var step = 0
      while failure.isEmpty && zs.size < evaluations && !exhausted do
        next(step, theta) match
          case Left(why)       => failure = Some(why)
          case Right((z, th))  => theta = Some(th); evaluate(z)
        step += 1
      failure match
        case Some(why) => Left(BayesianFailure.Gp(why))
        case None =>
          val finite = raw.indices.filter(i => raw(i).isFinite)
          val means  = if noise == ObjectiveNoise.Noisy then posteriorMeans(theta) else None
          means match
            case Some(mu) =>
              val best = finite.minBy(mu(_))
              Right(BayesianMinimum(point(zs(best)), raw(best), zs.map(point).toVector, raw.toVector, Some(mu(best))))
            case None =>
              val best = finite.minBy(raw(_))
              Right(BayesianMinimum(point(zs(best)), raw(best), zs.map(point).toVector, raw.toVector, None))

  /** The values the surrogate is fitted to: a non-finite value read as the worst finite one. */
  private def fittedValues: Array[Double] =
    val worst = raw.filter(_.isFinite).max
    raw.map(v => if v.isFinite then v else worst).toArray

  /** Under [[ObjectiveNoise.Noisy]], the posterior mean at every evaluated point, from the process at the
   *  last hyperparameters conditioned on every value (one more conditioning after the last evaluation). */
  private def posteriorMeans(theta: Option[Vector[Double]]): Option[Array[Double]] =
    val x      = zs.toArray
    val ys     = fittedValues
    val (m, c) = GpCore.standardisation(ys)
    val ystd   = ys.map(v => (v - m) / c)
    val core = theta.flatMap(th => conditionAt(x, ystd, m, c, GpKernel.Matern52, th.toArray).map(_._1))
      .orElse(searchHyper(x, ystd, m, c, GpKernel.Matern52, HyperBox.of(x), Vector(HyperBox.of(x).default), env).map(_._2))
    core.map(cr => x.map(z => cr.predict(z)._1))

  /** The next point to evaluate and the hyperparameters fitted on the way. */
  private def next(step: Int, warm: Option[Vector[Double]]): Either[GpFailure, (Array[Double], Vector[Double])] =
    val x      = zs.toArray
    val worst  = raw.filter(_.isFinite).max
    val ys     = raw.map(v => if v.isFinite then v else worst).toArray
    val (m, c) = GpCore.standardisation(ys)
    val ystd   = ys.map(v => (v - m) / c)
    val box    = HyperBox.of(x)
    val stream = SplitMix64.at(seed, 2L + step)
    // A full search at the first fit; then a search from the previous step's answer every third step, with a
    // seeded restart every sixth, and the previous answer conditioned on the new data between them.
    val fitted = warm match
      case None => searchHyper(x, ystd, m, c, GpKernel.Matern52, box,
                               Vector(box.default, box.drawn(stream, 0), box.drawn(stream, 1)), env)
      case Some(w) if step % 3 == 0 =>
        val starts = if step % 6 == 0 then Vector(w, box.drawn(stream, 0)) else Vector(w)
        searchHyper(x, ystd, m, c, GpKernel.Matern52, box, starts, env)
      case Some(w) =>
        conditionAt(x, ystd, m, c, GpKernel.Matern52, w.toArray).map((core, eff) => (w, core, eff))
          .orElse(searchHyper(x, ystd, m, c, GpKernel.Matern52, box, Vector(w), env))
    fitted match
      case None => Left(GpFailure.NotPositiveDefinite)
      case Some((th, core, _)) =>
        // the incumbent: the best value observed, or under Noisy the best posterior mean at an evaluated point
        val best = if noise == ObjectiveNoise.Noisy then x.map(z => core.predict(z)._1).min else ys.min
        val score: Array[Double] => Double = z =>
          val (mu, v) = core.predict(z)
          val sigma = math.sqrt(v)
          acquisition match
            case Acquisition.LowerConfidenceBound(k) => mu - k * sigma
            case Acquisition.ExpectedImprovement      => -expectedImprovement(best - mu, sigma)
        val candidates = Vector.tabulate(200 + 50 * d)(k => Array.tabulate(d)(i =>
          // a fixed integer coordinate sits at its cell's centre, where the evaluated points store it (F_0443)
          if fixed(i) then (if integer.contains(i) then 0.5 else 0.0)
          else SplitMix64.uniform(stream, 1000L + k.toLong * d + i)))
        val bestSoFar = zs(ys.indices.minBy(ys(_)))
        // scored once each: `sortBy(score)` would call the O(n²) prediction at every comparison
        val polish    = candidates.map(z => (z, score(z))).sortBy(_._2).take(2).map(_._1) :+ bestSoFar
        val search    = new Environment(3).withLimits(env.limits.withLimit(Limit.MaxDerivativeFreeEvaluations, 300))
        if integer.isEmpty then
          val zLo      = Vector.fill(d)(0.0)
          val zHi      = Vector.tabulate(d)(i => if fixed(i) then 0.0 else 1.0)
          val polished = polish.map { z =>
            minimizeDerivativeFree(score, z.toVector, zLo, zHi, DerivativeFreeMethod.PatternSearch, search) match
              case Right(r)                                                        => (r.x.toArray, r.value)
              case Left(DerivativeFreeFailure.MaxEvaluations(_, at, v)) if at.nonEmpty => (at.toArray, v)
              case Left(_)                                                         => (z, score(z))
          }
          Right((polished.minBy(_._2)._1, th))
        else
          // polished in the variables' own units, so the pattern search takes its whole steps on the integer
          // coordinates; a proposal already evaluated gives way to the next best
          val xLo     = Vector.tabulate(d)(i => if isInt(i) then loI(i) else lo(i))
          val xHi     = Vector.tabulate(d)(i => if isInt(i) then hiI(i) else hi(i))
          val scoreX: Array[Double] => Double = xs => score(cubeOf(xs))
          val polished = polish.map { z =>
            val x0 = point(snapped(z))
            minimizeDerivativeFree(scoreX, x0, xLo, xHi, integer, DerivativeFreeMethod.PatternSearch, search) match
              case Right(r)                                                        => (cubeOf(r.x.toArray), r.value)
              case Left(DerivativeFreeFailure.MaxEvaluations(_, at, v)) if at.nonEmpty => (cubeOf(at.toArray), v)
              case Left(_)                                                         => (snapped(z), score(snapped(z)))
          }
          val ranked = (polished ++ candidates.map(z => (snapped(z), score(snapped(z))))).sortBy(_._2).map(_._1)
          val fresh  = ranked.find(z => !seen.contains(point(z))).orElse(unevaluatedGridPoint(score))
          Right((fresh.getOrElse(ranked.head), th))

  /** In a box of integer coordinates small enough to list (at most 10⁴ points), the best-scoring point not
   *  yet evaluated: what the candidates may all miss once most points are taken. */
  private def unevaluatedGridPoint(score: Array[Double] => Double): Option[Array[Double]] =
    gridSize.filter(_ <= 1e4).flatMap { _ =>
      val axes = (0 until d).map(i => if isInt(i) then (0 until span(i).toInt).map(k => (k + 0.5) / span(i)) else Vector(0.0))
      val grid = axes.foldLeft(Vector(Vector.empty[Double]))((acc, ax) => for p <- acc; v <- ax yield p :+ v)
      grid.map(_.toArray).filter(z => !seen.contains(point(z))).map(z => (z, score(z))).minByOption(_._2).map(_._1)
    }

/** `E[max(f* − Y, 0)]` for `Y ~ N(μ, σ²)`, given `gap = f* − μ`; the gap itself, or `0`, when `σ = 0`. */
private def expectedImprovement(gap: Double, sigma: Double): Double =
  if !(sigma > 0.0) then math.max(gap, 0.0)
  else
    val g   = gap / sigma
    val cdf = 0.5 * scalar.erfcOf(-g / math.sqrt(2.0)).getOrElse(if g > 0 then 2.0 else 0.0)
    val pdf = math.exp(-0.5 * g * g) / math.sqrt(2 * math.Pi)
    math.max(0.0, gap * cdf + sigma * pdf)
