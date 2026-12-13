package it.grypho.scala.leonardo
package logic

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0463: a fuzzy system refuses a rule that would overflow the stack, charges its type-2 nesting check before
 *  running it, declines a non-finite Sugeno answer, and prints as text that reads back as itself. */
class FuzzyRobustnessTest extends AnyFlatSpec:

  import MembershipFunction.*
  import Antecedent.*

  private val env = new Environment()

  private def parsed(text: String): _Expression =
    val r = Parser.parse(text)
    assert(r.successful, r.toString)
    r.get

  private val q        = '"'.toString
  private val inputs   = "[[err, -10, 10, neg, trimf(-10, -10, 0), pos, trimf(0, 10, 10)]]"
  private val outputs  = "[[u, -1, 1, neg, trimf(-1, -1, 0), pos, trimf(0, 1, 1)]]"
  private val twoRules = s"[${q}if err is neg then u is neg$q, ${q}if err is pos then u is pos$q]"

  private def fis(rules: String, inference: String) = s"fis($inputs, $outputs, $rules, $inference)"

  "a rule nested past the depth bound" should "be refused, not overflow the stack" in {
    val brackets = "if " + "(" * 5000 + "err is neg" + ")" * 5000 + " then u is neg"
    assert(FuzzyRuleText.read(brackets, Seq("err")).isLeft)
    val nots = "if " + "not " * 5000 + "err is neg then u is neg"
    assert(FuzzyRuleText.read(nots, Seq("err")).isLeft)
    // within the bound it still reads
    assert(FuzzyRuleText.read("if " + "not " * 50 + "(err is neg) then u is neg", Seq("err")).isRight)
  }

  "a type-2 controller" should "charge its nesting check against the budget, before running it" in {
    def crisp(name: String, mf: MembershipFunction) = Type2Term(name, mf, mf, 1.0)
    val e  = Type2Variable("e", -10, 10, Vector(
      crisp("neg", Triangular(-10, -10, 0)), crisp("zero", Gaussian(0, 3)), crisp("pos", Trapezoidal(0, 5, 10, 10))))
    val de = Type2Variable("de", -5, 5, Vector(
      crisp("neg", Sigmoid(-2, -1)), crisp("zero", Triangular(-3, 0, 3)), crisp("pos", Sigmoid(2, 1))))
    val u  = Type2Variable("u", -1, 1, Vector(
      crisp("neg", Triangular(-1, -1, 0)), crisp("zero", Gaussian(0, 0.25)), crisp("pos", Trapezoidal(0, 0.5, 1, 1))))
    val rules = Vector(
      FuzzyRule(Conjunction(Is("e", "neg"), Is("de", "neg")), Consequent.Term("u", "neg"), 0.8),
      FuzzyRule(Disjunction(Is("e", "pos"), Concentrated(Is("de", "zero"))), Consequent.Term("u", "pos")),
      FuzzyRule(Conjunction(Dilated(Is("e", "zero")), Negation(Is("de", "pos"))), Consequent.Term("u", "zero"), 0.5))
    def built(samples: Int) =
      type2Controller(Vector(e, de), Vector(Type2Output(u, None)), rules, FuzzyInference.Mamdani(DefuzzMethod.Centroid, samples), env)
    // 2000 samples: the type-1 work (three rules, each its antecedent plus 2000) twice fits 15000; with the nesting
    // walk, three terms times 2000, it does not
    built(2000) match
      case Left(Type2Failure.Structure(FuzzyFailure.TooLarge(work, limit))) => assert(work > limit && limit == 15000L, s"$work")
      case other                                                           => fail(s"$other")
    assert(built(201).isRight)
  }

  "a Sugeno conclusion that overflows" should "be declined, in both controllers" in {
    val sys = s"fis([[x, 0, 1000, a, trimf(0, 500, 1000)]], [[y, 0, 1]], [${q}if x is a then y = 1e308*x$q], sugeno)"
    assert(parsed(s"evalfis($sys, 500)").eval(env).isLeft)
    assert(parsed(s"evalfis($sys, 1)").eval(env).isRight)
    val x = Type2Variable("x", 0, 1000, Vector(Type2Term("a", Triangular(0, 500, 1000), Triangular(0, 500, 1000), 1.0)))
    val c = type2Controller(Vector(x), Vector(Type2Output(Type2Variable("y", 0, 1, Vector.empty), None)),
      Vector(FuzzyRule(Is("x", "a"), Consequent.Linear("y", Vector(1e308), 0.0))), FuzzyInference.Sugeno, env)
    c.flatMap(_.step(Vector(500.0))) match
      case Left(Type2Failure.Structure(FuzzyFailure.NonFinite(_))) => succeed
      case other                                                   => fail(s"$other")
  }

  "a system's printed form" should "read back as the same system" in {
    val sys = parsed(fis(twoRules, "mamdani, bisector, 401"))
    sys match
      case f: _FuzzySystem => assert(f.inference == FuzzyInference.Mamdani(DefuzzMethod.Bisector, 401))
      case other           => fail(s"$other")
    assert(parsed(sys.toString) == sys)
    parsed(fis(twoRules, "mamdani, 51")) match
      case f: _FuzzySystem =>
        assert(f.inference == FuzzyInference.Mamdani(DefuzzMethod.Centroid, 51))
        assert(parsed(f.toString) == f)
      case other => fail(s"$other")
    assert(parsed(fis(twoRules, "mamdani")).toString.endsWith("mamdani)"))
    // a line break inside a rule: refused at the prompt, printed as a space when built through the API
    assert(!Parser.parse(fis(s"[${q}if err is neg\nthen u is neg$q]", "mamdani")).successful)
    sys match
      case f: _FuzzySystem =>
        val broken = f.copy(rules = List("if err is neg\nthen u is neg"))
        assert(!broken.toString.contains('\n'))
        assert(Parser.parse(broken.toString).successful)
      case other => fail(s"$other")
  }
