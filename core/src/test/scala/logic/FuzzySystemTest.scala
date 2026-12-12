package it.grypho.scala.leonardo
package logic

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0417: `fis(...)` and `evalfis(...)`, checked against F_0415's controller built in Scala. */
class FuzzySystemTest extends AnyFlatSpec:

  import MembershipFunction.*
  import Antecedent.*

  private val env = new Environment()

  private val inputs =
    // `err` and `rate`, not FuzzyControllerTest's `e` and `de`: `e` is the constant, and a fis name is a
    // grammar name
    "[[err, -10, 10, neg, trimf(-10, -10, 0), zero, gaussmf(0, 3), pos, trapmf(0, 5, 10, 10)], " +
      "[rate, -5, 5, neg, sigmf(-2, -1), zero, trimf(-3, 0, 3), pos, sigmf(2, 1)]]"
  private val outputs = "[[u, -1, 1, neg, trimf(-1, -1, 0), zero, gaussmf(0, 0.25), pos, trapmf(0, 0.5, 1, 1)]]"
  private val rules =
    """["if err is neg and rate is neg then u is neg (0.8)", "if err is pos or rate is very zero then u is pos", """ +
      """"if err is somewhat zero and rate is not pos then u is zero (0.5)"]"""

  private def fis(inference: String) = s"fis($inputs, $outputs, $rules, $inference)"

  private def parsed(text: String): _Expression =
    val r = Parser.parse(text)
    assert(r.successful, r.toString)
    r.get

  private def controller(method: DefuzzMethod): FuzzyController =
    val e  = LinguisticVariable("err", -10, 10, Vector(
      FuzzyTerm("neg", Triangular(-10, -10, 0)), FuzzyTerm("zero", Gaussian(0, 3)), FuzzyTerm("pos", Trapezoidal(0, 5, 10, 10))))
    val de = LinguisticVariable("rate", -5, 5, Vector(
      FuzzyTerm("neg", Sigmoid(-2, -1)), FuzzyTerm("zero", Triangular(-3, 0, 3)), FuzzyTerm("pos", Sigmoid(2, 1))))
    val u  = LinguisticVariable("u", -1, 1, Vector(
      FuzzyTerm("neg", Triangular(-1, -1, 0)), FuzzyTerm("zero", Gaussian(0, 0.25)), FuzzyTerm("pos", Trapezoidal(0, 0.5, 1, 1))))
    val rs = Vector(
      FuzzyRule(Conjunction(Is("err", "neg"), Is("rate", "neg")), Consequent.Term("u", "neg"), 0.8),
      FuzzyRule(Disjunction(Is("err", "pos"), Concentrated(Is("rate", "zero"))), Consequent.Term("u", "pos")),
      FuzzyRule(Conjunction(Dilated(Is("err", "zero")), Negation(Is("rate", "pos"))), Consequent.Term("u", "zero"), 0.5))
    fuzzyController(Vector(e, de), Vector(FuzzyOutput(u)), rs, FuzzyInference.Mamdani(method), env) match
      case Right(c) => c
      case Left(f)  => fail(f.message)

  "evalfis" should "agree with the controller built in Scala to the bit" in {
    for
      (word, method) <- List("mamdani" -> DefuzzMethod.Centroid, "mamdani, bisector" -> DefuzzMethod.Bisector)
      (xe, xde)      <- List((-6.0, -2.0), (3.5, 0.5), (8.0, 4.0))
    do
      val expected = controller(method).step(Vector(xe, xde)).fold(f => fail(f.message), _.head)
      parsed(s"evalfis(${fis(word)}, [[$xe], [$xde]])").eval(env) match
        case Right(_Number(d)) => assert(d == expected, s"$word at ($xe, $xde)")
        case other             => fail(other.toString)
  }

  it should "read a Sugeno system's constant and affine conclusions" in {
    val sugeno = """fis([[x, 0, 10, low, trimf(0, 0, 10), high, trimf(0, 10, 10)]], [[y, 0, 100]], """ +
      """["if x is low then y = 2", "if x is high then y = 3 x + 1"], sugeno)"""
    // at 4: low 0.6, high 0.4, so (0.6 * 2 + 0.4 * 13) / 1
    parsed(s"evalfis($sugeno, 4)").eval(env) match
      case Right(_Number(d)) => assert(math.abs(d - 6.4) < 1e-12, d)
      case other             => fail(other.toString)
  }

  "fis" should "print as it parses" in {
    for word <- List("mamdani", "mamdani, mom", "sugeno") do
      val f = parsed(fis(word))
      assert(parsed(f.toString) == f, f.toString)
      assert(f.eval(env) == Left(f))
  }

  it should "refuse a rule that does not read, naming it" in {
    val r = Parser.parse(s"fis($inputs, $outputs, [\"if err is neg then\"], mamdani)")
    assert(!r.successful && r.toString.contains("fis rule 1"), r.toString)
    val s = Parser.parse("fis([[x, 0, 1, a, trimf(0, 0, 1)]], [[y, 0, 1]], [\"if x is a then y = 2 z\"], sugeno)")
    assert(!s.successful && s.toString.contains("'z' in the conclusion is not an input"), s.toString)
  }

  it should "refuse a curve with the wrong number of parameters" in {
    assert(!Parser.parse("fis([[x, 0, 1, a, trimf(0, 1)]], [[y, 0, 1, b, trimf(0, 0, 1)]], [\"if x is a then y is b\"], mamdani)").successful)
  }

  "A system that does not build" should "leave evalfis unevaluated, saying why" in {
    val unknown = parsed(s"evalfis(fis($inputs, $outputs, [\"if err is cold then u is pos\"], mamdani), [[0], [0]])")
    assert(unknown.eval(env) == Left(unknown))
    unknown match
      case f: _EvalFis => assert(f.detailed(env).left.exists(_.contains("cold")), f.detailed(env).toString)
      case other       => fail(other.toString)
    val short = parsed(s"evalfis(${fis("mamdani")}, 3)")
    assert(short.eval(env) == Left(short))
    val name = parsed("evalfis(tipper, 3)")
    assert(name.eval(env) == Left(name))
  }
