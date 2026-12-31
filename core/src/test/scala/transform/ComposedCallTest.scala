package it.grypho.scala.leonardo
package transform

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0548: a call left unevaluated inside another names a variable of its own answer (`t` in `invlaplace(F, s, t)`),
 *  which the outer call must see: it was read as a constant, so `laplace(invlaplace(F, s, t), t, s)` answered `f(t)/s`. */
class ComposedCallTest extends AnyFlatSpec:

  private def eval(s: String, exact: Boolean, env: Environment = new Environment()): _Expression =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(env.withExactMode(exact)).toExpression

  /** The value of `s` once `name` is `at`, the call itself evaluated with `name` free. */
  private def reading(s: String, name: String, at: Double, exact: Boolean): Double =
    eval(s, exact).eval(new Environment().withBinding(name, _Number(at))) match
      case Right(_Number(d)) => d
      case other             => fail(s"$s at $name = $at gave $other")

  private def close(a: Double, b: Double): Boolean = math.abs(a - b) <= 1e-9 * math.max(1.0, math.abs(b))

  for exact <- List(false, true) do
    val mode = if exact then "exact" else "decimal"

    "A transform of an inverse transform" should s"answer the original in $mode mode" in
    {
      def F(s: Double) = (2 * s + 1) / ((s + 1) * (s * s + 2 * s + 5))
      val f = "(2*s + 1)/((s + 1)*(s^2 + 2*s + 5))"
      assert(close(reading(s"laplace(invlaplace($f, s, t), t, s)", "s", 2.5, exact), F(2.5)))
      assert(close(reading("laplace(t*invlaplace(1/(s + 1), s, t), t, s)", "s", 2.0, exact), 1.0 / 9))
      assert(close(reading("invlaplace(laplace(exp(-t)*t, t, s), s, t)", "t", 0.7, exact), 0.7 * math.exp(-0.7)))
      assert(close(reading("ztrans(invztrans(z/(z - 1/2), z, n), n, z)", "z", 3.0, exact), 3.0 / 2.5))
      assert(close(reading("invztrans(ztrans(n, n, z), z, n)", "n", 4.0, exact), 4.0))
    }

    "Calculus on a transform" should s"read it as the function it names in $mode mode" in
    {
      val f = "invlaplace(1/(s + 1), s, t)"   // exp(-t)
      assert(close(reading(s"derive($f, t)", "t", 0.3, exact), -math.exp(-0.3)))
      val primitive = s"integral($f, t)"
      assert(close(reading(primitive, "t", 1.0, exact) - reading(primitive, "t", 0.0, exact), 1 - math.exp(-1.0)))
      assert(close(reading(s"taylor($f, t, 0, 2)", "t", 0.5, exact), 0.625))
      assert(close(reading("derive(laplace(t, t, s), s)", "s", 2.0, exact), -0.25))
    }

    "An integral of an integral" should s"see the variable a constant integrand does not name in $mode mode" in
    {
      assert(close(reading("integral(integral(1, t), t)", "t", 3.0, exact), 4.5))
      assert(close(reading("integral(integral(6, t), t)", "t", 2.0, exact), 12.0))
      eval("laplace(integral(1, t), t, s)", exact) match
        case _: _Laplace => succeed
        case e           => assert(close(e.eval(new Environment().withBinding("s", _Number(2.0))).toOption.collect {
          case _Number(d) => d }.get, 0.25))
    }

  "A control call" should "name the variable of the transfer function it answers" in
  {
    for s <- List("c2d(1/(s + 1), s, z, 1, zoh)" -> "z", "d2c(1/(z - 1/2), z, s, 1, tustin)" -> "s",
                  "ss2tf(M, s)" -> "s", "step(1/(s + 1), s, t)" -> "t", "arx2tf(a, b, 1, z)" -> "z") do
      assert(Parser.parse(s._1).get.freeVars.contains(s._2), s._1)
  }

  "The bindings of a session" should "not reach the variables of a composed transform" in
  {
    val env = new Environment().withBinding("t", _Number(3.0)).withBinding("a", _Number(2.0))
    val got = eval("laplace(invlaplace(1/(s + a), s, t), t, s)", exact = false, env)
    assert(got.eval(new Environment().withBinding("s", _Number(1.0))) == Right(_Number(1.0 / 3)))
    // Two calls deep: the session's `p` must not reach the `p` the inner transform hands to the middle one.
    val p    = new Environment().withBinding("p", _Number(5.0))
    val deep = eval("laplace(invlaplace(laplace(exp(-t), t, p), p, t), t, s)", exact = false, p)
    assert(deep.eval(new Environment().withBinding("s", _Number(1.0))) == Right(_Number(0.5)))
  }
