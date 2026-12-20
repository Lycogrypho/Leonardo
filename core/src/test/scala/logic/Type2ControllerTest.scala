package it.grypho.scala.leonardo
package logic

import core.*
import org.scalatest.flatspec.AnyFlatSpec

/** F_0418: the interval type-2 controller and its Karnik–Mendel type reduction. */
class Type2ControllerTest extends AnyFlatSpec:

  import MembershipFunction.*
  import Antecedent.*

  private val env = new Environment()

  /** A term whose band has closed: the lower curve is the upper one. */
  private def crisp(name: String, mf: MembershipFunction) = Type2Term(name, mf, mf, 1.0)

  private val e  = Type2Variable("e", -10, 10, Vector(
    crisp("neg", Triangular(-10, -10, 0)), crisp("zero", Gaussian(0, 3)), crisp("pos", Trapezoidal(0, 5, 10, 10))))
  private val de = Type2Variable("de", -5, 5, Vector(
    crisp("neg", Sigmoid(-2, -1)), crisp("zero", Triangular(-3, 0, 3)), crisp("pos", Sigmoid(2, 1))))
  private val u  = Type2Variable("u", -1, 1, Vector(
    crisp("neg", Triangular(-1, -1, 0)), crisp("zero", Gaussian(0, 0.25)), crisp("pos", Trapezoidal(0, 0.5, 1, 1))))

  private val rules = Vector(
    FuzzyRule(Conjunction(Is("e", "neg"), Is("de", "neg")), Consequent.Term("u", "neg"), 0.8),
    FuzzyRule(Disjunction(Is("e", "pos"), Concentrated(Is("de", "zero"))), Consequent.Term("u", "pos")),
    FuzzyRule(Conjunction(Dilated(Is("e", "zero")), Negation(Is("de", "pos"))), Consequent.Term("u", "zero"), 0.5))

  private def typeOne(v: Type2Variable) = LinguisticVariable(v.name, v.lo, v.hi, v.terms.map(t => FuzzyTerm(t.name, t.upper)))

  private val points = List((-6.0, -2.0), (3.5, 0.5), (8.0, 4.0), (-1.0, 0.2))

  "karnikMendel" should "find the extremes a brute force over every vertex finds" in {
    val rng = new scala.util.Random(7)
    for _ <- 1 to 200 do
      val n  = 1 + rng.nextInt(9)
      val xs = Array.fill(n)(rng.nextDouble() * 20 - 10).sorted
      val lo = Array.fill(n)(if rng.nextInt(4) == 0 then 0.0 else rng.nextDouble())
      val hi = lo.map(l => l + rng.nextDouble() * (1 - l))
      // the weighted average is monotone in each weight, so its extremes sit at vertices of the box
      val averages = (0 until (1 << n)).flatMap { mask =>
        val w = Array.tabulate(n)(i => if (mask >> i & 1) == 1 then hi(i) else lo(i))
        val total = w.sum
        Option.when(total > 0.0)(xs.indices.map(i => xs(i) * w(i)).sum / total)
      }
      karnikMendel(xs, lo, hi) match
        case Some((yl, yr)) =>
          assert(math.abs(yl - averages.min) <= 1e-12 * (1 + math.abs(yl)), s"yl at n = $n")
          assert(math.abs(yr - averages.max) <= 1e-12 * (1 + math.abs(yr)), s"yr at n = $n")
        case None => assert(averages.isEmpty)
  }

  it should "answer nothing when no upper weight is positive" in {
    assert(karnikMendel(Array(1.0, 2.0), Array(0.0, 0.0), Array(0.0, 0.0)).isEmpty)
  }

  "A closed band" should "answer the type-1 controller's step, as a point" in {
    for method <- List(DefuzzMethod.Centroid) do
      val two = type2Controller(Vector(e, de), Vector(Type2Output(u, None)), rules, FuzzyInference.Mamdani(method), env)
        .fold(f => fail(f.message), identity)
      val one = fuzzyController(Vector(typeOne(e), typeOne(de)), Vector(FuzzyOutput(typeOne(u))), rules,
        FuzzyInference.Mamdani(method), env).fold(f => fail(f.message), identity)
      for (x, y) <- points do
        val expected = one.step(Vector(x, y)).fold(f => fail(f.message), _.head)
        val (yl, yr) = two.typeReduced(Vector(x, y)).fold(f => fail(f.message), _.head)
        assert(math.abs(yl - expected) <= 1e-12 && math.abs(yr - expected) <= 1e-12, s"($x, $y): [$yl, $yr] vs $expected")
  }

  it should "answer the type-1 Sugeno step too" in {
    val sugenoRules = Vector(
      FuzzyRule(Is("e", "neg"), Consequent.Constant("u", -1)),
      FuzzyRule(Is("e", "zero"), Consequent.Linear("u", Vector(0.1, -0.2), 0.05)),
      FuzzyRule(Disjunction(Is("e", "pos"), Is("de", "pos")), Consequent.Constant("u", 1), 0.7))
    val two = type2Controller(Vector(e, de), Vector(Type2Output(u, None)), sugenoRules, FuzzyInference.Sugeno, env)
      .fold(f => fail(f.message), identity)
    val one = fuzzyController(Vector(typeOne(e), typeOne(de)), Vector(FuzzyOutput(typeOne(u))), sugenoRules,
      FuzzyInference.Sugeno, env).fold(f => fail(f.message), identity)
    for (x, y) <- points do
      val expected = one.step(Vector(x, y)).fold(f => fail(f.message), _.head)
      val got      = two.step(Vector(x, y)).fold(f => fail(f.message), _.head)
      assert(math.abs(got - expected) <= 1e-12, s"($x, $y)")
  }

  "A footprint of uncertainty" should "widen the answer into an interval holding both type-1 answers" in {
    // the band: each upper curve with a lower one of the same shape at half height
    def banded(v: Type2Variable) = v.copy(terms = v.terms.map(t => t.copy(lowerHeight = 0.5)))
    val two = type2Controller(Vector(banded(e), banded(de)), Vector(Type2Output(banded(u), None)), rules,
      FuzzyInference.Mamdani(DefuzzMethod.Centroid), env).fold(f => fail(f.message), identity)
    val one = fuzzyController(Vector(typeOne(e), typeOne(de)), Vector(FuzzyOutput(typeOne(u))), rules,
      FuzzyInference.Mamdani(DefuzzMethod.Centroid), env).fold(f => fail(f.message), identity)
    for (x, y) <- points do
      val (yl, yr) = two.typeReduced(Vector(x, y)).fold(f => fail(f.message), _.head)
      val upperOnly = one.step(Vector(x, y)).fold(f => fail(f.message), _.head)
      assert(yl < yr, s"($x, $y)")
      // the upper degrees are one admissible choice of weights, so their centroid lies in the interval
      assert(yl <= upperOnly + 1e-12 && upperOnly <= yr + 1e-12, s"($x, $y): $upperOnly outside [$yl, $yr]")
      assert(two.step(Vector(x, y)).toOption.contains(Vector((yl + yr) / 2)))
      two.firingIntervals(Vector(x, y)).fold(f => fail(f.message), identity).foreach((l, h) => assert(l <= h))
  }

  "type2Controller" should "refuse what is not an interval type-2 description" in {
    def build(in: Vector[Type2Variable], out: Vector[Type2Variable], inference: FuzzyInference) =
      type2Controller(in, out.map(Type2Output(_, None)), rules, inference, env)
    val mamdani = FuzzyInference.Mamdani(DefuzzMethod.Centroid)
    assert(build(Vector(e, de), Vector(u), FuzzyInference.Mamdani(DefuzzMethod.Bisector)) ==
      Left(Type2Failure.NotCentroid(DefuzzMethod.Bisector)))
    for h <- List(0.0, 1.5, Double.NaN) do
      val bad = e.copy(terms = e.terms.updated(0, e.terms(0).copy(lowerHeight = h)))
      assert(build(Vector(bad, de), Vector(u), mamdani).left.exists(_.isInstanceOf[Type2Failure.InvalidHeight]), h)
    val badLower = e.copy(terms = e.terms.updated(1, e.terms(1).copy(lower = Gaussian(0, -1))))
    assert(build(Vector(badLower, de), Vector(u), mamdani).left.exists(_.isInstanceOf[Type2Failure.InvalidLowerCurve]))
    // an output's lower curve wider than its upper one, found on the grid
    val wide = u.copy(terms = u.terms.updated(1, u.terms(1).copy(lower = Gaussian(0, 0.5))))
    assert(build(Vector(e, de), Vector(wide), mamdani).left.exists(_.isInstanceOf[Type2Failure.NotNested]))
    // the type-1 refusals pass through
    val unknown = rules :+ FuzzyRule(Is("e", "cold"), Consequent.Term("u", "pos"))
    assert(type2Controller(Vector(e, de), Vector(Type2Output(u, None)), unknown, mamdani, env) ==
      Left(Type2Failure.Structure(FuzzyFailure.UnknownTerm(3, "e", "cold"))))
  }

  it should "charge a step twice a type-1 step's work, and say so against the whole budget" in {
    val limit = 1000L
    val tight = new Environment(limits = Limits.Default.withLimit(Limit.MaxFuzzyWork, limit))
    // three rules on a 201-point grid cost a type-1 step about 620 units: under 1000, but not twice over
    assert(fuzzyController(Vector(typeOne(e), typeOne(de)), Vector(FuzzyOutput(typeOne(u))), rules,
      FuzzyInference.Mamdani(DefuzzMethod.Centroid), tight).isRight)
    type2Controller(Vector(e, de), Vector(Type2Output(u, None)), rules,
        FuzzyInference.Mamdani(DefuzzMethod.Centroid), tight) match
      case Left(Type2Failure.Structure(FuzzyFailure.TooLarge(work, l))) => assert(l == limit && work > limit, work)
      case other                                                       => fail(other.toString)
  }

  it should "decline, never throw, when the nesting check leaves under two units of budget" in {
    // F_0505: three output terms on a 5000-point grid cost the nesting check 15000 units
    for limit <- List(15000L, 15001L) do
      val tight = new Environment(limits = Limits.Default.withLimit(Limit.MaxFuzzyWork, limit))
      type2Controller(Vector(e, de), Vector(Type2Output(u, None)), rules,
          FuzzyInference.Mamdani(DefuzzMethod.Centroid, 5000), tight) match
        case Left(Type2Failure.Structure(FuzzyFailure.TooLarge(work, l))) => assert(l == limit && work > limit, work)
        case other                                                       => fail(other.toString)
  }

  it should "report the first thing wrong, the structure, even on a spent budget" in {
    // F_0513: F_0505's early decline answered TooLarge before fuzzyController read the names
    val tight = new Environment(limits = Limits.Default.withLimit(Limit.MaxFuzzyWork, 15001L))
    val twice = type2Controller(Vector(e, e), Vector(Type2Output(u, None)), rules,
      FuzzyInference.Mamdani(DefuzzMethod.Centroid, 5000), tight)
    assert(twice == Left(Type2Failure.Structure(FuzzyFailure.DuplicateName("e"))), twice)
  }

  "A step" should "refuse an input where a lower curve rises above its upper one" in {
    val crossing = e.copy(terms = e.terms.updated(1, e.terms(1).copy(lower = Gaussian(0, 6))))
    val two = type2Controller(Vector(crossing, de), Vector(Type2Output(u, None)), rules,
      FuzzyInference.Mamdani(DefuzzMethod.Centroid), env).fold(f => fail(f.message), identity)
    assert(two.step(Vector(4.0, 0.0)).left.exists(_.isInstanceOf[Type2Failure.NotNested]))
    assert(two.step(Vector(0.0, 0.0)).isRight)     // at the centre both are 1
  }

  it should "answer an output's default when nothing fired, and decline without one" in {
    val only = Vector(FuzzyRule(Is("e", "neg"), Consequent.Term("u", "neg")))
    val narrow = e.copy(terms = e.terms.updated(0, crisp("neg", Triangular(-10, -10, -9))))
    def at(default: Option[Double]) =
      type2Controller(Vector(narrow, de), Vector(Type2Output(u, default)), only,
        FuzzyInference.Mamdani(DefuzzMethod.Centroid), env).fold(f => fail(f.message), identity).step(Vector(5.0, 0.0))
    assert(at(Some(0.25)) == Right(Vector(0.25)))
    assert(at(None) == Left(Type2Failure.Structure(FuzzyFailure.NoRuleFired("u"))))
  }
