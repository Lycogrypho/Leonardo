package it.grypho.scala.leonardo
package optimize

import core.*
import logic.{Antecedent, Consequent, FuzzyController, FuzzyFailure, FuzzyInference, FuzzyOutput, FuzzyRule, FuzzyTerm,
  LinguisticVariable, MembershipFunction, fuzzyController}
import statistics.leastSquares

import scala.annotation.tailrec


// ANFIS (F_0419): a first-order Sugeno controller's parameters learnt from data by Jang's hybrid rule.  Library-only.

/** The settings of an [[anfis]] fit (F_0419).
 *
 *  @param epochs     the most hybrid-learning passes, at least 1
 *  @param step       the first premise step, positive: a mean moves in widths of its input's universe and a spread
 *                    in natural-log units, so a step means the same whatever the inputs' units
 *  @param validation the fraction of the samples held out to choose the epoch kept, taken from the end, in `[0, 1)`
 */
final case class AnfisSettings(epochs: Int, step: Double, validation: Double)


/** Why an [[anfis]] fit stopped with an answer (F_0419). */
enum AnfisStop:
  /** Every epoch was run. */
  case EpochsDone
  /** The gradient vanished, or no premise step decreased the training error down to a step below `0.5·10⁻ᵖ`. */
  case Converged
  /** Another epoch would pass `Limit.MaxAnfisWork`; the parameters kept are the best so far. */
  case BudgetSpent


/** Why [[anfis]] declined (F_0419). */
enum AnfisFailure:
  /** What `logic.fuzzyController` refuses of the initial system: names, universes, curves, depth, budget. */
  case Structure(failure: FuzzyFailure)
  /** A term that is not a Gaussian: the premise gradient is taken through the Gaussian's mean and spread. */
  case NotGaussian(variable: String, term: String)
  /** A rule whose antecedent is not `variable is term` or a conjunction of them (ANFIS's product layer). */
  case NotConjunctive(rule: Int)
  /** The settings are malformed; `detail` says how. */
  case InvalidSettings(detail: String)
  /** The samples are malformed; `detail` says how. */
  case InvalidData(detail: String)
  /** Fewer training samples than consequent parameters, so the least squares is not determined. */
  case TooFewSamples(samples: Int, parameters: Int)
  /** No rule fires at a training sample of the initial system. */
  case Uncovered(sample: Int)
  /** The consequents' least squares of the initial system is rank-deficient. */
  case RankDeficient
  /** The first evaluation alone would pass `Limit.MaxAnfisWork`. */
  case TooLarge(work: Long, limit: Long)

  /** The reason in words. */
  def message: String = this match
    case Structure(f)        => f.message
    case NotGaussian(v, t)   => s"the term $t of $v is not a Gaussian, which ANFIS's gradient needs"
    case NotConjunctive(r)   => s"rule $r is not a conjunction of 'variable is term' conditions"
    case InvalidSettings(d)  => s"the settings are invalid: $d"
    case InvalidData(d)      => s"the data are invalid: $d"
    case TooFewSamples(n, p) => s"$n training samples cannot determine $p consequent parameters"
    case Uncovered(i)        => s"no rule fires at training sample $i"
    case RankDeficient       => "the consequents' least squares is rank-deficient"
    case TooLarge(w, l)      => s"one evaluation costs $w units, past the budget of $l"


/** An ANFIS fit (F_0419).  **Uncertified by its type**: the premise parameters are a local search's (the training
 *  error is not convex in them), and nothing claims the controller is the best one; it is never a
 *  [[MinimizeResult]] or an [[LsqResult]].
 *
 *  @param controller      the fitted first-order Sugeno controller, under the product t-norm
 *  @param trainingError   the controller's root-mean-square error on the training samples
 *  @param validationError the same on the held-out samples (infinite when one fires no rule), or `None` with none
 *  @param epochs          the passes made
 *  @param kept            the pass whose parameters were kept: the least validation error, the later pass on a tie
 *                         (so the last when no held-out sample fires a rule), else the last (0 is the initial
 *                         system with its fitted consequents)
 *  @param stop            why the passes stopped
 */
final case class AnfisFit(controller: FuzzyController, trainingError: Double, validationError: Option[Double],
                          epochs: Int, kept: Int, stop: AnfisStop)


/** Fits a first-order Sugeno controller to samples by ANFIS (Jang 1993) (F_0419).
 *
 *  The rules are the antecedents given, each `variable is term` or a conjunction of them, every term a Gaussian;
 *  each concludes about `output` with a linear consequent.  An epoch of the hybrid rule solves the consequents by
 *  least squares with the premises fixed (`statistics.leastSquares`: QR, never the normal equations), then moves
 *  the premises one normalised gradient step of the squared error, in coordinates where a mean is in its universe's
 *  widths and a spread in log units (so a spread stays positive and the step is unit-free); a step that does not
 *  decrease the training error, with the consequents re-solved, is halved until it does or falls below
 *  `0.5·10⁻ᵖ`, and one that does is tried 10 % longer at the next epoch (Jang's growth rate).  The last `validation` fraction of the samples is held out, and the epoch with the least error on
 *  it is kept.
 *
 *  @param inputs      the input variables with their initial Gaussian terms
 *  @param output      the output variable (its name and universe; a Sugeno output has no terms)
 *  @param antecedents one antecedent per rule
 *  @param xs          the samples' inputs, one value per input each
 *  @param ys          the samples' outputs
 *  @param settings    epochs, first step and held-out fraction
 *  @param env         the precision (the step's floor) and `Limit.MaxAnfisWork`
 *  @return the fit, or why there is none
 */
def anfis(inputs: Vector[LinguisticVariable], output: LinguisticVariable, antecedents: Vector[Antecedent],
          xs: Vector[Vector[Double]], ys: Vector[Double], settings: AnfisSettings,
          env: Environment): Either[AnfisFailure, AnfisFit] =
  import AnfisFailure.*
  val n = inputs.size
  val rules = antecedents.size
  val p = rules * (n + 1)
  val limit = env.limits(Limit.MaxAnfisWork)
  val floor = 0.5 * math.pow(10.0, -env.precision)

  def build(ins: Vector[LinguisticVariable], coefficients: Array[Double]) =
    val rs = antecedents.indices.map { r =>
      val c = coefficients.slice(r * (n + 1), (r + 1) * (n + 1))
      FuzzyRule(antecedents(r), Consequent.Linear(output.name, c.take(n).toVector, c(n)), 1.0)
    }.toVector
    fuzzyController(ins, Vector(FuzzyOutput(output, None)), rs, FuzzyInference.Sugeno, LogicSemantics.Product,
      env.limits)

  def leaves(a: Antecedent): Option[List[(String, String)]] = a match
    case Antecedent.Is(v, t)          => Some(List((v, t)))
    case Antecedent.Conjunction(x, y) => for l <- leaves(x); m <- leaves(y) yield l ++ m
    case _                            => None

  val settingsProblem =
    if settings.epochs < 1 then Some(s"epochs must be at least 1, not ${settings.epochs}")
    else if !(settings.step > 0.0 && settings.step.isFinite) then Some(s"the step must be positive, not ${settings.step}")
    else if !(settings.validation >= 0.0 && settings.validation < 1.0) then
      Some(s"the held-out fraction must lie in [0, 1), not ${settings.validation}")
    else None
  val dataProblem =
    if xs.isEmpty || xs.size != ys.size then Some(s"${xs.size} input rows for ${ys.size} outputs")
    else xs.indexWhere(_.size != n) match
      case i if i >= 0 => Some(s"sample $i has ${xs(i).size} inputs, not $n")
      case _ =>
        (xs.indexWhere(!_.forall(_.isFinite)), ys.indexWhere(!_.isFinite)) match
          case (i, _) if i >= 0 => Some(s"an input of sample $i is not finite")
          case (_, i) if i >= 0 => Some(s"the output of sample $i is not finite")
          case _                => None

  // the terms, flattened: term k belongs to input inputOf(k)
  val terms = for (v, i) <- inputs.zipWithIndex; t <- v.terms yield (i, v, t)
  val nonGaussian = terms.collectFirst {
    case (_, v, t) if !t.function.isInstanceOf[MembershipFunction.Gaussian] => NotGaussian(v.name, t.name)
  }

  for
    _      <- settingsProblem.map(InvalidSettings(_)).toLeft(())
    _      <- dataProblem.map(InvalidData(_)).toLeft(())
    _      <- build(inputs, new Array[Double](p)).left.map(Structure(_))
    _      <- nonGaussian.toLeft(())
    leafed <- antecedents.indices.foldLeft[Either[AnfisFailure, Vector[List[(String, String)]]]](Right(Vector.empty)) {
                (acc, r) => acc.flatMap(done => leaves(antecedents(r)).toRight(NotConjunctive(r)).map(done :+ _)) }
    fit    <- AnfisHybrid(inputs, terms.map((i, _, t) => (i, t)), leafed, xs, ys, settings, limit, floor).run()
    controller <- build(fittedInputs(inputs, fit.means, fit.logSpreads), fit.coefficients).left.map(Structure(_))
  yield
    val held = anfisHeldOut(xs.size, settings.validation)
    def rmse(from: Int, until: Int): Double =
      val squares = (from until until).map(s => controller.step(xs(s)).fold(_ => Double.PositiveInfinity, _.head))
        .zip(ys.slice(from, until)).map((f, y) => (f - y) * (f - y))
      math.sqrt(squares.sum / (until - from))
    AnfisFit(controller, rmse(0, xs.size - held), Option.when(held > 0)(rmse(xs.size - held, xs.size)), fit.epochs,
      fit.kept, fit.stop)


/** The samples held out of `size` (F_0459): `size·fraction` rounded down, unless it is a whole `h` with `h/size`
 *  exactly the `fraction` given, which `Double` can hold a hair below it (`100·0.29` is `28.999…`, meant `29`). */
private def anfisHeldOut(size: Int, fraction: Double): Int =
  val whole = math.rint(size * fraction)
  if whole / size == fraction then whole.toInt else (size * fraction).toInt


/** The inputs with each term's Gaussian replaced by the fitted one, the terms in the flattened order. */
private def fittedInputs(inputs: Vector[LinguisticVariable], means: Array[Double],
                         logSpreads: Array[Double]): Vector[LinguisticVariable] =
  val offsets = inputs.scanLeft(0)(_ + _.terms.size)
  inputs.indices.toVector.map { i =>
    val v = inputs(i)
    LinguisticVariable(v.name, v.lo, v.hi, v.terms.indices.toVector.map { j =>
      val k = offsets(i) + j
      FuzzyTerm(v.terms(j).name, MembershipFunction.Gaussian(means(k), math.exp(logSpreads(k))))
    })
  }


/** What the hybrid loop answers (F_0419): the kept premises and consequents, the epochs made, the one kept and why
 *  the loop stopped. */
private final case class AnfisRun(means: Array[Double], logSpreads: Array[Double], coefficients: Array[Double],
                                  epochs: Int, kept: Int, stop: AnfisStop)


/** The hybrid rule's state and loop (F_0419), over flat parameter arrays: term `k` has the mean `m(k)` and the
 *  spread `exp(logs(k))`, and belongs to input `terms(k)._1`. */
private final class AnfisHybrid(inputs: Vector[LinguisticVariable], terms: Vector[(Int, FuzzyTerm)],
                           leafed: Vector[List[(String, String)]], xs: Vector[Vector[Double]], ys: Vector[Double],
                           settings: AnfisSettings, limit: Long, floor: Double):
  private val n        = inputs.size
  private val rules    = leafed.size
  private val p        = rules * (n + 1)
  private val held     = anfisHeldOut(xs.size, settings.validation)
  private val training = xs.size - held
  private val width    = terms.map((i, _) => inputs(i).hi - inputs(i).lo).toArray
  // each input's universe width: the least squares reads an input in it, so its columns are unit-free (F_0459)
  private val unit     = inputs.map(v => v.hi - v.lo).toArray
  private val inputOf  = terms.map(_._1).toArray
  // each rule's leaves as term indices
  private val leaves: Vector[Array[Int]] = leafed.map(_.map { (v, t) =>
    terms.indexWhere((i, u) => inputs(i).name == v && u.name == t) }.toArray)
  private val longest  = leaves.map(_.length).max.toLong
  private val evaluation = training.toLong * (p.toLong * p + rules * longest)
  private val gradientCost = training.toLong * rules * longest * longest
  private val scoring = held.toLong * rules * longest

  /** Premises, the consequents solved for them, and the training sum of squares. */
  private final case class State(m: Array[Double], logs: Array[Double], coefficients: Array[Double], sse: Double)

  private def degrees(m: Array[Double], logs: Array[Double], x: Vector[Double]): Array[Double] =
    Array.tabulate(m.length)(k => MembershipFunction.Gaussian(m(k), math.exp(logs(k)))(x(inputOf(k))))

  private def strengths(mu: Array[Double]): Array[Double] =
    leaves.map(_.foldLeft(1.0)((w, k) => w * mu(k))).toArray

  private def predict(w: Array[Double], total: Double, coefficients: Array[Double], x: Vector[Double]): Double =
    (0 until rules).map { r =>
      val base = r * (n + 1)
      w(r) / total * ((0 until n).map(j => coefficients(base + j) * x(j)).sum + coefficients(base + n))
    }.sum

  /** The consequents solved for the premises, or why not: `Left(Some(s))` when training sample `s` fires no rule,
   *  `Left(None)` when the least squares is rank-deficient or its error not finite. */
  private def evaluate(m: Array[Double], logs: Array[Double]): Either[Option[Int], State] =
    val firings = (0 until training).map(s => strengths(degrees(m, logs, xs(s))))
    firings.indexWhere(_.sum <= 0.0) match
      case s if s >= 0 => Left(Some(s))
      case _ =>
        val design = new Array[Double](training * p)
        for s <- 0 until training do
          val w = firings(s)
          val total = w.sum
          for r <- 0 until rules; j <- 0 to n do
            design(s * p + r * (n + 1) + j) = w(r) / total * (if j < n then xs(s)(j) / unit(j) else 1.0)
        leastSquares(_MatrixValue(training, p, design), _MatrixValue(training, 1, ys.take(training).toArray)) match
          case None => Left(None)
          case Some(solution) =>
            val c = solution.toVector.toArray
            for r <- 0 until rules; j <- 0 until n do c(r * (n + 1) + j) /= unit(j)
            val sse = (0 until training).map { s =>
              val e = predict(firings(s), firings(s).sum, c, xs(s)) - ys(s)
              e * e
            }.sum
            if sse.isFinite then Right(State(m, logs, c, sse)) else Left(None)

  /** The squared error's gradient in the scaled coordinates: a mean in widths, a spread's log.  Each term is taken
   *  through `u = (x − m)/σ` and `width/σ`, never `σ²`, which leaves `Double` in extreme units (F_0459). */
  private def gradient(state: State): Array[Double] =
    val k = state.m.length
    val g = new Array[Double](2 * k)
    for s <- 0 until training do
      val x = xs(s)
      val mu = degrees(state.m, state.logs, x)
      val w = strengths(mu)
      val total = w.sum
      val f = predict(w, total, state.coefficients, x)
      val e = f - ys(s)
      for r <- 0 until rules do
        val base = r * (n + 1)
        val z = (0 until n).map(j => state.coefficients(base + j) * x(j)).sum + state.coefficients(base + n)
        val c = e * (z - f) / total
        val ls = leaves(r)
        for j <- ls.indices do
          val t = ls(j)
          val others = ls.indices.filter(_ != j).foldLeft(1.0)((acc, i) => acc * mu(ls(i)))
          val spread = math.exp(state.logs(t))
          val u = (x(inputOf(t)) - state.m(t)) / spread
          val common = c * others * mu(t)
          g(t)     += common * u * (width(t) / spread)
          g(k + t) += common * u * u
    g

  private def validationError(state: State): Double =
    if held == 0 then 0.0
    else
      val squares = (training until xs.size).map { s =>
        val w = strengths(degrees(state.m, state.logs, xs(s)))
        val total = w.sum
        if total <= 0.0 then Double.PositiveInfinity
        else
          val e = predict(w, total, state.coefficients, xs(s)) - ys(s)
          e * e
      }
      squares.sum / held

  /** The fit: the kept premises (means, log spreads) and consequents, the epochs made, the epoch kept, the stop. */
  def run(): Either[AnfisFailure, AnfisRun] =
    val m0 = terms.map((_, t) => t.function match
      case MembershipFunction.Gaussian(mean, _) => mean
      case _                                    => 0.0).toArray
    val logs0 = terms.map((_, t) => t.function match
      case MembershipFunction.Gaussian(_, sigma) => math.log(sigma)
      case _                                     => 0.0).toArray
    if training < p then Left(AnfisFailure.TooFewSamples(training, p))
    else if evaluation > limit then Left(AnfisFailure.TooLarge(evaluation, limit))
    else evaluate(m0, logs0) match
      case Left(Some(s)) => Left(AnfisFailure.Uncovered(s))
      case Left(None)    => Left(AnfisFailure.RankDeficient)
      case Right(start)  =>
        val k = m0.length

        // One epoch's descent: the gradient once, charged once by the caller, then the step halved until the error
        // falls (F_0458: the gradient was recomputed on every halving and charged once).
        def descend(state: State, step: Double, work: Long): Either[(State, Double, Long), (State, Long, AnfisStop)] =
          if work + evaluation > limit then Right((state, work, AnfisStop.BudgetSpent))
          else
            val g = gradient(state)
            val norm = math.sqrt(g.map(d => d * d).sum)
            if !(norm > 0.0 && norm.isFinite) then Right((state, work, AnfisStop.Converged))
            else search(state, g, norm, step, work)

        @tailrec
        def search(state: State, g: Array[Double], norm: Double, step: Double, work: Long)
            : Either[(State, Double, Long), (State, Long, AnfisStop)] =
          if work + evaluation > limit then Right((state, work, AnfisStop.BudgetSpent))
          else
            val m = Array.tabulate(k)(t => state.m(t) - step * g(t) / norm * width(t))
            val logs = Array.tabulate(k)(t => state.logs(t) - step * g(k + t) / norm)
            evaluate(m, logs) match
              case Right(next) if next.sse < state.sse => Left((next, step, work + evaluation))
              case _ if step / 2 < floor               => Right((state, work + evaluation, AnfisStop.Converged))
              case _                                   => search(state, g, norm, step / 2, work + evaluation)

        @tailrec
        def epochs(state: State, step: Double, epoch: Int, work: Long, best: (State, Double, Int))
            : (State, Int, Int, AnfisStop) =
          if epoch == settings.epochs then (best._1, epoch, best._3, AnfisStop.EpochsDone)
          else descend(state, step, work + gradientCost) match
            case Right((_, _, stop)) => (best._1, epoch, best._3, stop)
            case Left((next, used, spent)) =>
              val v = validationError(next)
              // a tie goes to the later pass, whose training error is lower: with every held-out sample firing no
              // rule, every pass ties at infinity and the last is kept, as `kept` says (F_0459)
              val kept = if held == 0 || v <= best._2 then (next, v, epoch + 1) else best
              // Jang's rule: a step that was accepted is tried 10 % longer next, so halving is not for ever
              epochs(next, used * 1.1, epoch + 1, spent + scoring, kept)

        val (kept, made, keptEpoch, stop) =
          epochs(start, settings.step, 0, evaluation, (start, validationError(start), 0))
        Right(AnfisRun(kept.m, kept.logs, kept.coefficients, made, keptEpoch, stop))
