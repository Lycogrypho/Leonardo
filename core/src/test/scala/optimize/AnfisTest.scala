package it.grypho.scala.leonardo
package optimize

import core.*
import logic.*
import org.scalatest.flatspec.AnyFlatSpec

/** F_0419: ANFIS, the hybrid rule over a first-order Sugeno controller. */
class AnfisTest extends AnyFlatSpec:

  import MembershipFunction.{Gaussian, Triangular}
  import Antecedent.*

  private val env = new Environment()

  private def variable(name: String, lo: Double, hi: Double, terms: (String, Double, Double)*) =
    LinguisticVariable(name, lo, hi, terms.toVector.map((t, m, s) => FuzzyTerm(t, Gaussian(m, s))))

  private val out = LinguisticVariable("y", -100, 100, Vector.empty)
  private val two = Vector(Is("x", "low"), Is("x", "high"))

  // the system the data come from: low around 2, high around 8, y = 3x + 1 and y = -2x + 30
  private val truth = variable("x", 0, 10, ("low", 2.0, 2.0), ("high", 8.0, 2.0))
  private val trueController = fuzzyController(Vector(truth), Vector(FuzzyOutput(out)), Vector(
      FuzzyRule(two(0), Consequent.Linear("y", Vector(3.0), 1.0)),
      FuzzyRule(two(1), Consequent.Linear("y", Vector(-2.0), 30.0))),
    FuzzyInference.Sugeno, LogicSemantics.Product, Limits.Default).fold(f => fail(f.message), identity)
  private val xs = Vector.tabulate(81)(i => Vector(i / 8.0))
  private val ys = xs.map(x => trueController.step(x).fold(f => fail(f.message), _.head))

  private def fit(start: LinguisticVariable, settings: AnfisSettings, e: Environment = env) =
    anfis(Vector(start), out, two, xs, ys, settings, e)

  "anfis" should "recover the consequents exactly when the premises are already right" in {
    val f = fit(truth, AnfisSettings(5, 0.05, 0.0)).fold(w => fail(w.message), identity)
    assert(f.trainingError < 1e-9, f.trainingError)
    val conclusions = f.controller.rules.map(_.consequent)
    conclusions(0) match
      case Consequent.Linear(_, Vector(a), b) => assert(math.abs(a - 3) < 1e-8 && math.abs(b - 1) < 1e-8, conclusions)
      case other                              => fail(other.toString)
  }

  it should "move wrong premises toward the data, never raising the training error" in {
    val start = variable("x", 0, 10, ("low", 3.5, 1.2), ("high", 6.0, 3.5))
    val errors = List(1, 5, 40).map(k => fit(start, AnfisSettings(k, 0.05, 0.0)).fold(w => fail(w.message), _.trainingError))
    assert(errors.zip(errors.tail).forall((a, b) => b <= a), errors)
    // an accepted step always lowers the error, so the sequence is monotone; 40 epochs gained 5.7x (2026-12-12)
    assert(errors.last < errors.head / 2, errors)
  }

  it should "report the error its controller makes" in {
    val start = variable("x", 0, 10, ("low", 3.5, 1.2), ("high", 6.0, 3.5))
    val f = fit(start, AnfisSettings(10, 0.05, 0.25)).fold(w => fail(w.message), identity)
    val training = xs.size - (xs.size * 0.25).toInt
    def rmse(from: Int, until: Int) = math.sqrt((from until until).map { s =>
      val e = f.controller.step(xs(s)).fold(w => fail(w.message), _.head) - ys(s); e * e }.sum / (until - from))
    assert(f.trainingError == rmse(0, training))
    assert(f.validationError.contains(rmse(training, xs.size)))
    assert(f.kept <= f.epochs && f.controller.semantics == LogicSemantics.Product)
  }

  it should "learn the same in any units" in {
    val k = 1000.0
    val start = variable("x", 0, 10, ("low", 3.5, 1.2), ("high", 6.0, 3.5))
    val scaled = variable("x", 0, 10 * k, ("low", 3.5 * k, 1.2 * k), ("high", 6.0 * k, 3.5 * k))
    val a = fit(start, AnfisSettings(15, 0.05, 0.0)).fold(w => fail(w.message), identity)
    val b = anfis(Vector(scaled), out, two, xs.map(_.map(_ * k)), ys, AnfisSettings(15, 0.05, 0.0), env)
      .fold(w => fail(w.message), identity)
    assert(math.abs(a.trainingError - b.trainingError) <= 1e-6 * (1 + a.trainingError), (a.trainingError, b.trainingError))
    assert(a.epochs == b.epochs)
  }

  it should "refuse what it cannot fit" in {
    val ok = AnfisSettings(3, 0.05, 0.0)
    assert(fit(truth, AnfisSettings(0, 0.05, 0.0)).left.exists(_.isInstanceOf[AnfisFailure.InvalidSettings]))
    assert(fit(truth, AnfisSettings(3, 0.0, 0.0)).left.exists(_.isInstanceOf[AnfisFailure.InvalidSettings]))
    assert(fit(truth, AnfisSettings(3, 0.05, 1.0)).left.exists(_.isInstanceOf[AnfisFailure.InvalidSettings]))
    assert(anfis(Vector(truth), out, two, xs, ys.tail, ok, env).left.exists(_.isInstanceOf[AnfisFailure.InvalidData]))
    assert(anfis(Vector(truth), out, two, xs.updated(3, Vector(Double.NaN)), ys, ok, env)
      .left.exists(_.isInstanceOf[AnfisFailure.InvalidData]))
    val triangle = LinguisticVariable("x", 0, 10, Vector(FuzzyTerm("low", Triangular(0, 0, 5)), FuzzyTerm("high", Gaussian(8, 2))))
    assert(fit(triangle, ok) == Left(AnfisFailure.NotGaussian("x", "low")))
    assert(anfis(Vector(truth), out, Vector(Is("x", "low"), Disjunction(Is("x", "low"), Is("x", "high"))), xs, ys, ok, env)
      == Left(AnfisFailure.NotConjunctive(1)))
    assert(anfis(Vector(truth), out, Vector(Is("x", "low"), Is("x", "cold")), xs, ys, ok, env)
      .left.exists(_.isInstanceOf[AnfisFailure.Structure]))
    assert(anfis(Vector(truth), out, two, xs.take(3), ys.take(3), ok, env) == Left(AnfisFailure.TooFewSamples(3, 4)))
    val narrow = variable("x", 0, 10, ("low", 0.0, 0.01), ("high", 0.5, 0.01))
    assert(fit(narrow, ok).left.exists(_.isInstanceOf[AnfisFailure.Uncovered]))
    val tiny = new Environment(limits = Limits.Default.withLimit(Limit.MaxAnfisWork, 100))
    assert(fit(truth, ok, tiny).left.exists(_.isInstanceOf[AnfisFailure.TooLarge]))
  }

  it should "keep the best so far when the budget runs out" in {
    val start = variable("x", 0, 10, ("low", 3.5, 1.2), ("high", 6.0, 3.5))
    val few = new Environment(limits = Limits.Default.withLimit(Limit.MaxAnfisWork, 81L * 20 * 5))
    val f = fit(start, AnfisSettings(1000, 0.05, 0.0), few).fold(w => fail(w.message), identity)
    assert(f.stop == AnfisStop.BudgetSpent && f.epochs < 1000, f)
  }

  it should "stop inside its default budget on a large problem" in {
    // two inputs, three terms each, nine rules (p = 27), 400 noisy samples: spends the budget or converges
    val rng = new scala.util.Random(11)
    val data = Vector.fill(400)(Vector(rng.nextDouble() * 10, rng.nextDouble() * 10))
    val target = data.map(x => math.sin(x(0)) * math.cos(x(1)) + 0.05 * rng.nextGaussian())
    def v(name: String) = variable(name, 0, 10, ("a", 0.0, 2.0), ("b", 5.0, 2.0), ("c", 10.0, 2.0))
    val rules = for s <- Vector("a", "b", "c"); t <- Vector("a", "b", "c") yield Conjunction(Is("u", s), Is("w", t))
    val started = System.nanoTime()
    val f = anfis(Vector(v("u"), v("w")), out, rules, data, target, AnfisSettings(100000, 0.05, 0.2), env)
      .fold(w => fail(w.message), identity)
    val seconds = (System.nanoTime() - started) / 1e9
    info(f"${f.epochs} epochs, stopped ${f.stop}, $seconds%.2f s")
    assert(f.trainingError.isFinite && seconds < 30)
  }

  // F_0459: the edges the 2026-12-13 audit found

  private val start = variable("x", 0, 10, ("low", 3.5, 1.2), ("high", 6.0, 3.5))

  it should "learn the same in units whose spread squared leaves Double" in {
    val a = fit(start, AnfisSettings(15, 0.05, 0.0)).fold(w => fail(w.message), identity)
    for k <- List(1e-170, 1e170) do
      val scaled = variable("x", 0, 10 * k, ("low", 3.5 * k, 1.2 * k), ("high", 6.0 * k, 3.5 * k))
      val b = anfis(Vector(scaled), out, two, xs.map(_.map(_ * k)), ys, AnfisSettings(15, 0.05, 0.0), env)
        .fold(w => fail(s"$k: ${w.message}"), identity)
      assert(math.abs(a.trainingError - b.trainingError) <= 1e-6 * (1 + a.trainingError), (k, a, b))
      assert(a.epochs == b.epochs && b.stop == a.stop, (k, a, b))
  }

  it should "end a step as long as Double allows without spending the budget on it" in {
    val f = fit(start, AnfisSettings(30, 1e308, 0.0)).fold(w => fail(w.message), identity)
    assert(f.stop != AnfisStop.BudgetSpent && f.trainingError.isFinite, f)
  }

  it should "hold out the fraction written, not one sample fewer to rounding" in {
    // 100 · 0.29 is 28.999... in Double: 29 samples held out, not 28
    val more = Vector.tabulate(100)(i => Vector(i / 10.0))
    val noisy = more.map(x => trueController.step(x).fold(f => fail(f.message), _.head) + math.sin(7 * x(0)))
    val f = anfis(Vector(start), out, two, more, noisy, AnfisSettings(3, 0.05, 0.29), env).fold(w => fail(w.message), identity)
    def rmse(from: Int, until: Int) = math.sqrt((from until until).map { s =>
      val e = f.controller.step(more(s)).fold(w => fail(w.message), _.head) - noisy(s); e * e }.sum / (until - from))
    assert(f.trainingError == rmse(0, 71), (f.trainingError, rmse(0, 71), rmse(0, 72)))
    assert(f.validationError.contains(rmse(71, 100)))
  }

  it should "keep the last pass when no held-out sample fires a rule" in {
    val far = xs ++ Vector.fill(20)(Vector(1000.0))
    val f = anfis(Vector(start), out, two, far, ys ++ Vector.fill(20)(0.0), AnfisSettings(5, 0.05, 0.2), env)
      .fold(w => fail(w.message), identity)
    assert(f.validationError.contains(Double.PositiveInfinity) && f.epochs > 0 && f.kept == f.epochs, f)
  }
