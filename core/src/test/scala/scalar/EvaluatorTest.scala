package it.grypho.scala.leonardo
package scalar

import org.scalatest.flatspec.AnyFlatSpec

import core.*
import ode.solveODE
import optimize.{minimize, MinimizeFailure, MinimizeMethod}
import parser.Parser

/** `evaluatorOf` (F_0511): the cells' values must be those of the tree, bit for bit, and it must
 *  decline wherever the tree does. */
class EvaluatorTest extends AnyFlatSpec:

  private val x    = _Variable("x")
  private val y    = _Variable("y")
  private val vars = Vector(x, y)
  private val env  = Environment()

  private def parse(s: String, exact: Boolean = false): _Expression =
    Parser.parse(s, Option.when(exact)(Environment.DefaultWorkingPrecision)).get

  private def byTree(e: _Expression, a: Double, b: Double): Option[Double] =
    e.eval(env.withBinding("x", _Number(a)).withBinding("y", _Number(b))) match
      case Right(_Number(d)) if d.isFinite => Some(d)
      case _                               => None

  private def compiled(e: _Expression, a: Double, b: Double): Option[Double] =
    evaluatorOf(Vector(e), vars, env)(Array(a, b)).map(_.head)

  private def assertAgree(e: _Expression, a: Double, b: Double): Unit =
    val (tree, fast) = (byTree(e, a, b), compiled(e, a, b))
    assert(tree == fast, s"$e at ($a, $b): tree $tree, compiled $fast")

  "evaluatorOf" should "give the tree's values for random expressions in both tiers" in
  {
    val random = scala.util.Random(511)
    def constant(exact: Boolean): _Expression =
      val n = random.nextInt(9) - 4
      if exact then parse(s"($n)/${random.nextInt(6) + 1}", exact = true).eval(env).toExpression else _Number(n / 2.0)
    def tree(depth: Int, exact: Boolean): _Expression =
      if depth == 0 then random.nextInt(3) match
        case 0 => x
        case 1 => y
        case _ => constant(exact)
      else
        def sub = tree(depth - 1, exact)
        random.nextInt(13) match
          case 0 | 1 => Sum(sub, sub)
          case 2 | 3 => Product(sub, sub)
          case 4     => Ratio(sub, sub)
          case 5     => Power(sub, constant(exact))
          case 6     => Exp(sub)
          case 7     => Ln(sub)
          case 8     => Sin(sub)
          case 9     => Atan(sub)
          case 10    => Abs(sub)
          case 11    => Tanh(sub)
          case _     => Power(sub, sub)
    val points = Vector(0.0 -> 0.0, 1.0 -> -1.0, -2.5 -> 0.75, 1e200 -> 3.0)
    for k <- 1 to 1500; (a, b) <- points do assertAgree(tree(1 + k % 4, exact = k % 2 == 0), a, b)
  }

  it should "decline where an undefined part would vanish into a finite value" in
  {
    for s <- List("exp(-1/x^2)", "atan(1/x)", "1/(1/x)", "(1/x)^0", "tanh(1/x)", "erf(1/x)", "1/(1 + exp(1/x))") do
      assert(compiled(parse(s), 0, 0).isEmpty, s)
      assertAgree(parse(s), 0, 0)
  }

  it should "answer through the tree where a closure has no real number" in
  {
    assert(compiled(parse("abs(ln(x))"), -1, 0).exists(v => math.abs(v - math.Pi) < 1e-15))
    assert(compiled(parse("x*ln(x)"), 0, 0).contains(0.0))
  }

  it should "hand an undefined argument on through every function of the table" in
  {
    val u                     = Ratio(_Number(1), x)
    val (one, two, three)     = (_Number(1), _Number(2), _Number(3))
    val table: List[_Expression] = List(
      Exp(u), Ln(u), Abs(u), Floor(u), Ceil(u), Round(u), Sin(u), Cos(u), Tg(u), Asin(u), Acos(u), Atan(u),
      Sinh(u), Cosh(u), Tanh(u), Factorial(u), Gamma(u), LogGamma(u), Erf(u), Erfc(u), Digamma(u), _Heaviside(u),
      LogBase(u, two), LogBase(two, u), Mod(u, two), Mod(two, u), MultiFactorial(u, two), MultiFactorial(two, u),
      Beta(u, two), Beta(two, u), GammaP(u, two), GammaP(two, u), GammaQ(u, two), GammaQ(two, u),
      BetaI(u, two, three), BetaI(_Number(0.5), u, three), BetaI(_Number(0.5), two, u),
      _Clamp(u, one, two), _Clamp(two, u, three), _Clamp(two, one, u), _Softplus(u, two), _Softplus(two, u),
      _Join(Extreme.Max, List(u, two)), _Join(Extreme.Min, List(two, u)), Power(u, _Number(0)), Power(two, u))
    for e <- table do
      assert(compiled(e, 0, 0).isEmpty, e)
      assertAgree(e, 0, 0)
      // and where the argument is defined, the same value
      assertAgree(e, 2.5, 0)
      assertAgree(e, -0.4, 0)
  }

  it should "keep an exact part without variables exact" in
  {
    val e = parse("x*(10^20 + 1 - 10^20)", exact = true)
    assert(compiled(e, 3, 0).contains(3.0))
    assertAgree(e, 3, 0)
  }

  it should "mix compiled cells with one the table does not cover" in
  {
    val cells = Vector(parse("x + y"), parse("re(x)*y"), parse("integral(exp(-t^2), t, 0, 1)*x"))
    assert(compile(cells(1), vars, env).isEmpty)
    val got = evaluatorOf(cells, vars, env)(Array(2.0, 3.0))
    assert(got.exists(_.toVector == cells.flatMap(byTree(_, 2, 3))))
  }

  it should "read the last of a repeated name, as a later binding shadows an earlier one" in
  {
    assert(evaluatorOf(Vector(x), Vector(x, x), env)(Array(1.0, 2.0)).exists(_.head == 2.0))
  }

  // --- the drivers that use it ---

  "minimize" should "still refuse a start where the objective is undefined" in
  {
    val got = minimize(parse("(x - 1)^2 + exp(-1/x^2)"), Vector(x), Vector(0.0), None, MinimizeMethod.BFGS, env)
    assert(got == Left(MinimizeFailure.NotEvaluable))
  }

  "solveODE" should "still decline a right-hand side undefined at the start" in
  {
    assert(solveODE(parse("exp(-1/t)"), y, _Variable("t"), 0, 1, 1, env).isEmpty)
  }
