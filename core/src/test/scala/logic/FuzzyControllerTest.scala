package it.grypho.scala.leonardo
package logic

import core.*
import org.scalatest.flatspec.AnyFlatSpec

/** F_0415: the fuzzy controller, checked against the prompt's own `defuzz` expression. */
class FuzzyControllerTest extends AnyFlatSpec:

  import MembershipFunction.*
  import Antecedent.*

  private val e  = LinguisticVariable("e", -10, 10, Vector(
    FuzzyTerm("neg", Triangular(-10, -10, 0)), FuzzyTerm("zero", Gaussian(0, 3)), FuzzyTerm("pos", Trapezoidal(0, 5, 10, 10))))
  private val de = LinguisticVariable("de", -5, 5, Vector(
    FuzzyTerm("neg", Sigmoid(-2, -1)), FuzzyTerm("zero", Triangular(-3, 0, 3)), FuzzyTerm("pos", Sigmoid(2, 1))))
  private val u  = LinguisticVariable("u", -1, 1, Vector(
    FuzzyTerm("neg", Triangular(-1, -1, 0)), FuzzyTerm("zero", Gaussian(0, 0.25)), FuzzyTerm("pos", Trapezoidal(0, 0.5, 1, 1))))

  private val rules = Vector(
    FuzzyRule(Conjunction(Is("e", "neg"), Is("de", "neg")), Consequent.Term("u", "neg"), 0.8),
    FuzzyRule(Disjunction(Is("e", "pos"), Concentrated(Is("de", "zero"))), Consequent.Term("u", "pos")),
    FuzzyRule(Conjunction(Dilated(Is("e", "zero")), Negation(Is("de", "pos"))), Consequent.Term("u", "zero"), 0.5))

  private def controller(sem: LogicSemantics, method: DefuzzMethod, rs: Vector[FuzzyRule] = rules,
                         default: Option[Double] = None): FuzzyController =
    fuzzyController(Vector(e, de), Vector(FuzzyOutput(u, default)), rs, FuzzyInference.Mamdani(method),
      sem, Limits.Default) match
      case Right(c) => c
      case Left(f)  => fail(f.message)

  // The prompt's nodes for a term at `x`, so the oracle runs through `_Membership`'s own `eval`.
  private def node(mf: MembershipFunction, x: _Expression): _Expression =
    def n(d: Double) = _Number(d)
    mf match
      case Triangular(a, b, c)     => TriMF(x, n(a), n(b), n(c))
      case Trapezoidal(a, b, c, d) => TrapMF(x, n(a), n(b), n(c), n(d))
      case Gaussian(m, s)          => GaussMF(x, n(m), n(s))
      case Sigmoid(a, c)           => SigMF(x, n(a), n(c))

  private def termOf(v: LinguisticVariable, t: String) = v.terms.find(_.name == t).map(_.function).getOrElse(fail(t))

  private def antecedentExpr(a: Antecedent, xs: Map[String, Double]): _Expression = a match
    case Is("e", t)         => node(termOf(e, t), _Number(xs("e")))
    case Is(_, t)           => node(termOf(de, t), _Number(xs("de")))
    case Negation(x)        => Not(antecedentExpr(x, xs))
    case Conjunction(x, y)  => And(antecedentExpr(x, xs), antecedentExpr(y, xs))
    case Disjunction(x, y)  => Or(antecedentExpr(x, xs), antecedentExpr(y, xs))
    case Concentrated(x)    => Very(antecedentExpr(x, xs))
    case Dilated(x)         => Somewhat(antecedentExpr(x, xs))

  private def degree(r: Either[_Expression, _Value]): Double = r match
    case Right(v) => asDegree(v).getOrElse(fail(s"not a degree: $v"))
    case Left(x)  => fail(s"unevaluated: $x")

  /** The `defuzz` expression the prompt would evaluate for these inputs. */
  private def oracle(sem: LogicSemantics, method: DefuzzMethod, xe: Double, xde: Double,
                     rs: Vector[FuzzyRule] = rules): Option[Double] =
    val env = new Environment(semantics = sem)
    val v   = _Variable("v")
    val clipped = rs.map { r =>
      val alpha = degree(antecedentExpr(r.antecedent, Map("e" -> xe, "de" -> xde)).eval(env)) * r.weight
      val term  = r.consequent match
        case Consequent.Term(_, t) => termOf(u, t)
        case other                 => fail(other.toString)
      And(node(term, v), _TruthOf(_Number(alpha))): _Expression
    }
    _DefuzzifyBy(method, clipped.reduce(Or(_, _)), v, _Number(u.lo), _Number(u.hi)).eval(env) match
      case Right(_Number(d)) => Some(d)
      case _                 => None

  private val inputs = List((-6.0, -2.5), (3.0, 0.4), (-1.0, 1.7), (8.0, -4.0), (0.0, 0.0), (-10.0, 5.0))

  "A Mamdani step" should "equal the prompt's defuzz expression to the bit, every semantics and defuzzifier" in {
    for sem <- LogicSemantics.values; method <- DefuzzMethod.values; (xe, xde) <- inputs do
      val expected = oracle(sem, method, xe, xde)
      assert(expected.isDefined, s"$sem $method ($xe, $xde)")
      assert(controller(sem, method).step(Vector(xe, xde)).toOption == expected.map(Vector(_)),
        s"$sem $method ($xe, $xde)")
  }

  it should "implement by the semantics' t-norm, not by clipping" in {
    // under Product the implication scales, so a hand-written min would answer differently
    val c = controller(LogicSemantics.Product, DefuzzMethod.Centroid)
    val m = controller(LogicSemantics.MinMax, DefuzzMethod.Centroid)
    assert(c.step(Vector(-6.0, -2.5)) != m.step(Vector(-6.0, -2.5)))
  }

  it should "report each rule's strength times its weight" in {
    val c = controller(LogicSemantics.MinMax, DefuzzMethod.Centroid)
    val strengths = c.firingStrengths(Vector(-5.0, 0.0)).getOrElse(fail())
    // e is neg: 0.5; de is neg: sigmoid(-2(0 + 1)) = 1/(1 + e^2); weight 0.8
    assert(strengths(0) == math.min(0.5, 1.0 / (1.0 + math.exp(2.0))) * 0.8)
    // very(de is zero) at 0 is 1, so the disjunction is 1
    assert(strengths(1) == 1.0)
  }

  "No rule firing" should "answer the declared default, else decline NoRuleFired" in {
    val only = Vector(FuzzyRule(Is("e", "pos"), Consequent.Term("u", "pos")))
    assert(controller(LogicSemantics.MinMax, DefuzzMethod.Centroid, only).step(Vector(-5.0, 0.0))
      == Left(FuzzyFailure.NoRuleFired("u")))
    assert(controller(LogicSemantics.MinMax, DefuzzMethod.Centroid, only, Some(0.25)).step(Vector(-5.0, 0.0))
      == Right(Vector(0.25)))
  }

  "A Sugeno step" should "be the firing-weighted average of the rules' conclusions" in {
    val rs = Vector(
      FuzzyRule(Is("e", "neg"), Consequent.Constant("u", -1.0)),
      FuzzyRule(Is("e", "pos"), Consequent.Linear("u", Vector(0.1, -0.2), 0.5), 0.5))
    val c = fuzzyController(Vector(e, de), Vector(FuzzyOutput(u)), rs, FuzzyInference.Sugeno,
      new Environment()).getOrElse(fail())
    assert(c.step(Vector(-4.0, 1.0)) == Right(Vector(-1.0)))           // only the first fires
    val (a1, a2) = (0.0, 0.4 * 0.5)                                    // e = 2: neg 0, pos 2/5, weight 1/2
    val z2 = 0.1 * 2.0 - 0.2 * 1.0 + 0.5
    assert(c.step(Vector(2.0, 1.0)) == Right(Vector((a1 * -1.0 + a2 * z2) / (a1 + a2))))
    val (b1, b2) = (0.1, 0.0)                                          // e = -9: neg 9/10, pos 0
    assert(c.step(Vector(-9.0, 0.0)).map(_.head).exists(d => math.abs(d - -1.0) < 1e-15), (b1, b2))
  }

  "Construction" should "refuse every malformed description" in {
    def build(ins: Vector[LinguisticVariable] = Vector(e, de), outs: Vector[FuzzyOutput] = Vector(FuzzyOutput(u)),
              rs: Vector[FuzzyRule] = rules, inf: FuzzyInference = FuzzyInference.Mamdani(DefuzzMethod.Centroid),
              limits: Limits = Limits.Default) =
      fuzzyController(ins, outs, rs, inf, LogicSemantics.MinMax, limits).left.toOption
    import FuzzyFailure.*
    assert(build(rs = Vector.empty).contains(Empty("rules")))
    assert(build(ins = Vector.empty).contains(Empty("inputs")))
    assert(build(ins = Vector(e, e)).contains(DuplicateName("e")))
    assert(build(ins = Vector(e, de.copy(lo = 5, hi = -5))).contains(InvalidUniverse("de", 5, -5)))
    assert(build(ins = Vector(e, de.copy(hi = Double.PositiveInfinity))).exists(_.isInstanceOf[InvalidUniverse]))
    assert(build(ins = Vector(e.copy(terms = Vector(FuzzyTerm("x", Triangular(1, 0, 2)))), de))
      .exists(_.isInstanceOf[InvalidCurve]))
    assert(build(ins = Vector(e.copy(terms = Vector(FuzzyTerm("x", Gaussian(0, 0)))), de))
      .exists(_.isInstanceOf[InvalidCurve]))
    assert(build(rs = Vector(FuzzyRule(Is("t", "neg"), Consequent.Term("u", "neg")))).contains(UnknownVariable(0, "t")))
    assert(build(rs = Vector(FuzzyRule(Is("e", "big"), Consequent.Term("u", "neg")))).contains(UnknownTerm(0, "e", "big")))
    assert(build(rs = Vector(FuzzyRule(Is("e", "neg"), Consequent.Term("y", "neg")))).contains(UnknownVariable(0, "y")))
    assert(build(rs = Vector(FuzzyRule(Is("e", "neg"), Consequent.Term("u", "neg"), 0.0))).contains(InvalidWeight(0, 0.0)))
    assert(build(rs = Vector(FuzzyRule(Is("e", "neg"), Consequent.Term("u", "neg"), 1.5))).contains(InvalidWeight(0, 1.5)))
    assert(build(rs = Vector(FuzzyRule(Is("e", "neg"), Consequent.Constant("u", 1)))).contains(WrongConsequent(0, "Mamdani")))
    assert(build(inf = FuzzyInference.Sugeno).contains(WrongConsequent(0, "Sugeno")))
    assert(build(inf = FuzzyInference.Sugeno, rs = Vector(FuzzyRule(Is("e", "neg"), Consequent.Linear("u", Vector(1), 0))))
      .contains(WrongCoefficientCount(0, 2, 1)))
    assert(build(inf = FuzzyInference.Sugeno, rs = Vector(FuzzyRule(Is("e", "neg"), Consequent.Constant("u", Double.NaN))))
      .exists(_.isInstanceOf[NonFinite]))
    assert(build(outs = Vector(FuzzyOutput(u, Some(Double.NaN)))).exists(_.isInstanceOf[NonFinite]))
    assert(build(inf = FuzzyInference.Mamdani(DefuzzMethod.Centroid, 1)).contains(InvalidSamples(1)))
    val deep = (1 to 300).foldLeft(Is("e", "neg"): Antecedent)((a, _) => Negation(a))
    assert(build(rs = Vector(FuzzyRule(deep, Consequent.Term("u", "neg")))).contains(TooDeep(0)))
    assert(build(limits = Limits.Default.withLimit(Limit.MaxFuzzyWork, 100)).exists(_.isInstanceOf[TooLarge]))
    // F_0442: sixty doublings of a shared subtree are 2^60 nodes; refused by the budget at once, not walked
    val doubled = (1 to 60).foldLeft(Is("e", "neg"): Antecedent)((a, _) => Conjunction(a, a))
    val t0 = System.nanoTime()
    assert(build(rs = Vector(FuzzyRule(doubled, Consequent.Term("u", "neg")))).exists(_.isInstanceOf[TooLarge]))
    assert((System.nanoTime() - t0) / 1e9 < 5.0)
  }

  "A step" should "refuse the wrong number of inputs or a non-finite one, and read an input outside its universe" in {
    val c = controller(LogicSemantics.MinMax, DefuzzMethod.Centroid)
    assert(c.step(Vector(1.0)) == Left(FuzzyFailure.WrongInputCount(2, 1)))
    assert(c.step(Vector(1.0, Double.NaN)) == Left(FuzzyFailure.NonFiniteInput(1)))
    assert(c.step(Vector(25.0, 0.0)) == Right(Vector(oracle(LogicSemantics.MinMax, DefuzzMethod.Centroid, 25.0, 0.0)
      .getOrElse(fail()))))
  }

  "A controller" should "close the loop on an integrating plant to its setpoint" in {
    val err = LinguisticVariable("err", -2, 2, Vector(
      FuzzyTerm("neg", Trapezoidal(-2, -2, -1, 0)), FuzzyTerm("zero", Triangular(-1, 0, 1)),
      FuzzyTerm("pos", Trapezoidal(0, 1, 2, 2))))
    val act = LinguisticVariable("act", -1, 1, Vector(
      FuzzyTerm("neg", Triangular(-1, -1, 0)), FuzzyTerm("zero", Triangular(-0.5, 0, 0.5)),
      FuzzyTerm("pos", Triangular(0, 1, 1))))
    val rs = Vector("neg", "zero", "pos").map(t => FuzzyRule(Is("err", t), Consequent.Term("act", t)))
    val c  = fuzzyController(Vector(err), Vector(FuzzyOutput(act)), rs, FuzzyInference.Mamdani(DefuzzMethod.Centroid),
      new Environment()).getOrElse(fail())
    val setpoint = 1.3
    val y = (1 to 300).foldLeft(0.0) { (y, _) =>
      y + 0.2 * c.step(Vector(setpoint - y)).map(_.head).getOrElse(fail())
    }
    assert(math.abs(setpoint - y) < 1e-6)
  }

  "A step at the budget's cap" should "stay fast enough to run every sample" in {
    // the 3 rules, of sizes 3, 4 and 5, cost 615 units on a 201-point grid; repeat them to just under the cap
    val cap  = Limits.Default(Limit.MaxFuzzyWork)
    val many = Vector.fill((cap / 615).toInt)(rules).flatten
    val c    = controller(LogicSemantics.Product, DefuzzMethod.Centroid, many)
    (1 to 20).foreach(i => c.step(Vector(-6.0 + i * 0.1, -2.5)))          // warm up
    val t0 = System.nanoTime()
    (1 to 50).foreach(i => c.step(Vector(-6.0 + i * 0.1, -2.5)))
    val perStep = (System.nanoTime() - t0) / 50 / 1e6
    info(f"${many.size} rules, $perStep%.3f ms per step")
    assert(perStep < 100.0)
  }

  "The prompt's curves and defuzzifiers" should "answer as before the move into the shared cores" in {
    val env = new Environment()
    val v   = _Variable("v")
    assert(TriMF(_Number(2.5), _Number(0), _Number(5), _Number(10)).eval(env) == Right(_Truth.of(0.5)))
    assert(TrapMF(_Number(7.5), _Number(0), _Number(2), _Number(5), _Number(10)).eval(env) == Right(_Truth.of(0.5)))
    assert(GaussMF(_Number(1), _Number(0), _Number(-1)).eval(env).isLeft)
    assert(centroid(TriMF(v, _Number(0), _Number(5), _Number(10)), v, 0, 10).exists(d => math.abs(d - 5) < 1e-12))
  }
