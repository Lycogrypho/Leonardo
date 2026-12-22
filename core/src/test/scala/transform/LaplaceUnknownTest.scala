package it.grypho.scala.leonardo
package transform

import core.*
import equation._Equation
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0494 (Leonardo_Training/L_0137) -- `laplace(model, y, t, s[, initial values])` transforms a linear,
 *  constant-coefficient differential equation in a named unknown `y`, its derivatives written `y'`, `y''` inside
 *  the call, into an equation in `Y` that `solve` reads.  Every answer is checked numerically. */
class LaplaceUnknownTest extends AnyFlatSpec:

  private def parse(s: String, exact: Boolean = false): _Expression =
    val r = Parser.parse(s, Option.when(exact)(30))
    assert(r.successful, s"parse failed: $s: $r")
    r.get

  private def eval(s: String, bindings: Map[String, _Value] = Map.empty, exact: Boolean = false) =
    parse(s, exact).eval(new Environment(10, bindings, exactMode = exact))

  /** An answer as `(lhs, rhs)`: an equation's two sides, or an expression against `0`. */
  private def residual(e: Either[_Expression, _Value]): (_Expression, _Expression) = e match
    case Left(_Equation(l, r)) => (l, r)
    case Left(other)           => (other, _Number(0))
    case Right(v)              => (v, _Number(0))

  private def freeVarsOf(r: (_Expression, _Expression)): Set[String] = r._1.freeVars ++ r._2.freeVars

  /** `lhs − rhs` with every name in `at` bound. */
  private def valueAt(r: (_Expression, _Expression), at: (String, Double)*): Double =
    val env = new Environment(10, at.map((k, v) => k -> _Number(v)).toMap)
    def one(e: _Expression): Double = e.eval(env) match
      case Right(_Number(d)) => d
      case other             => fail(s"$e at $at: $other")
    one(r._1) - one(r._2)

  private def near(a: Double, b: Double) = assert(math.abs(a - b) <= 1e-9 * (1 + math.abs(b)), s"$a vs $b")

  "laplace of a model" should "give CT 01's transfer function equation with zero initial values" in {
    val r = residual(eval("laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0)"))
    assert(freeVarsOf(r) == Set("m", "c", "k", "s", "Y", "U"), r)
    near(valueAt(r, "m" -> 2, "c" -> 3, "k" -> 5, "s" -> 1.5, "Y" -> 0.7, "U" -> 0.4),
      (2 * 1.5 * 1.5 + 3 * 1.5 + 5) * 0.7 - 0.4)
  }

  it should "keep the initial values as symbols when none are given" in {
    val r = residual(eval("laplace(y'' + 3*y' + 2*y = 0, y, t, s)"))
    assert(freeVarsOf(r) == Set("s", "Y", "y0", "dy0"), r)
    val (s, y, y0, dy0) = (0.8, 1.3, -0.4, 2.1)
    near(valueAt(r, "s" -> s, "Y" -> y, "y0" -> y0, "dy0" -> dy0),
      s * s * y - s * y0 - dy0 + 3 * (s * y - y0) + 2 * y)
  }

  it should "read the initial values given as a row, and transform an expression as well as an equation" in {
    val r = residual(eval("laplace(y'' + y = 0, y, t, s, [[1, 2]])"))
    near(valueAt(r, "s" -> 0.6, "Y" -> 1.7), 0.36 * 1.7 - 0.6 - 2 + 1.7)
    val x = residual(eval("laplace(y'' + y, y, t, s)"))
    near(valueAt(x, "s" -> 0.6, "Y" -> 1.7, "y0" -> 1, "dy0" -> 2), 0.36 * 1.7 - 0.6 - 2 + 1.7)
  }

  it should "transform a known forcing term as laplace does" in {
    val r = residual(eval("laplace(y' + y = sin(t), y, t, s, 0)"))
    near(valueAt(r, "s" -> 2, "Y" -> 0.3), 2 * 0.3 + 0.3 - 1.0 / 5)
  }

  it should "capitalise a longer name, and name its initial values after it" in {
    val r = residual(eval("laplace(theta'' = -theta, theta, t, s)"))
    assert(freeVarsOf(r) == Set("s", "Theta", "theta0", "dtheta0"), r)
    near(valueAt(r, "s" -> 1.1, "Theta" -> 0.5, "theta0" -> 0.2, "dtheta0" -> -1),
      1.21 * 0.5 - 1.1 * 0.2 + 1 + 0.5)
  }

  it should "read a bound parameter, but never a binding of the unknown or of t" in {
    val r = residual(eval("laplace(m*y' + y = 0, y, t, s, 0)",
      Map("m" -> _Number(2), "y" -> _Number(9), "t" -> _Number(4))))
    assert(freeVarsOf(r) == Set("s", "Y"), r)
    near(valueAt(r, "Y" -> 0.25, "s" -> 5), 11 * 0.25)
  }

  it should "stay exact under exact on" in {
    def q(n: Int, d: Int): _Rational = _Rational.of(BigInt(n), BigInt(d)).get
    eval("laplace(2*y' + y = 0, y, t, s, [[1/2]])", exact = true) match
      case Left(_Equation(l, r)) =>
        val env = new Environment(10, Map("s" -> q(1, 3), "Y" -> q(1, 5)), exactMode = true)
        (l.eval(env), r.eval(env)) match
          // 2·(s·Y − 1/2) + Y at s = 1/3, Y = 1/5 is −2/3
          case (Right(a: _Rational), Right(b: _Rational)) => assert(a.subtract(b) == q(-2, 3), s"$l = $r")
          case other                                      => fail(s"not exact: $other")
      case other => fail(s"$other")
  }

  "a model laplace cannot transform" should "stay as written, saying why" in {
    for s <- List(
      "laplace(y' = u', y, t, s)",                      // u' is not the derivative of a named unknown
      "laplace(y*y' = 0, y, t, s)",                     // not linear
      "laplace(t*y' + y = 0, y, t, s)",                 // a coefficient that depends on t
      "laplace(y' + Y = 0, y, t, s)",                   // Y is already a name
      "laplace(y' + y0 = 0, y, t, s)",                  // so is y0
      "laplace(y' + y = 0, y, t, s, [[1, 2]])",         // one initial value for a first-order model
      "laplace(y' = u, [[y, u]], t, s, [[1]])",         // a row with several unknowns
      "laplace(y' = exp(t^2), y, t, s)",                // no transform for the rest
      "laplace(y'' + y = u, [[y, dy0]], t, s)") do       // y'(0)'s symbol dy0 names an unknown (F_0529)
      parse(s) match
        case n: _LaplaceUnknown =>
          assert(n.eval(new Environment()) == Left(n), s)
          assert(n.declineReason(new Environment()).nonEmpty, s)
        case other => fail(s"$s parsed as $other")
  }

  it should "decline a staircase of an unknown, which derive reads as flat (F_0522)" in {
    for s <- List("laplace(y' + floor(y) = 0, y, t, s)", "laplace(floor(y) = u, [[y, u]], t, s)",
                  "laplace(mod(y, 1) = u, [[y, u]], t, s)", "laplace(y' + round(y/1000) = 0, y, t, s)",
                  "laplace(ceil(y') + y = 0, y, t, s)") do
      parse(s) match
        case n: _LaplaceUnknown =>
          assert(n.eval(new Environment()) == Left(n), s)
          assert(n.declineReason(new Environment()).exists(_.contains("not linear")), s"$s: ${n.declineReason(new Environment())}")
        case other => fail(s"$s parsed as $other")
    // A staircase of t alone is a forcing term, read as before.
    assert(parse("laplace(y' + y = floor(t), y, t, s, 0)").asInstanceOf[_LaplaceUnknown].declineReason(new Environment())
      .forall(!_.contains("not linear")))
  }

  "the notation" should "round-trip, and the prime be read only inside the call" in {
    for s <- List("laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0)", "laplace(y'' + y = 0, y, t, s, [[1, 2]])",
                  "laplace(y' = u', y, t, s)") do
      val n = parse(s)
      assert(parse(n.toString) == n, s"$s printed ${n.toString}")
    for s <- List("y'", "y' + 1", "laplace(y', t, s)", "derive(y', t)") do
      assert(!Parser.parse(s).successful, s)
    assert(parse("laplace(sin(t), t, s)").isInstanceOf[_Laplace])
    // F_0529: a fourth argument that is not a variable names both forms, not a bare variable error
    val bad = Parser.parse("laplace(sin(t), t, s, 1)")
    assert(!bad.successful && bad.toString.contains("laplace(f, t, s)"), bad)
  }
