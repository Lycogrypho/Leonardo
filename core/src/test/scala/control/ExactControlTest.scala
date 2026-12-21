package it.grypho.scala.leonardo
package control

import core.*
import parser.Parser
import scalar.{Power, Ratio}
import matrix._Matrix
import org.scalatest.flatspec.AnyFlatSpec

/** F_0487 (Leonardo_Training/L_0130): under `exact on` the control commands answer in exact rationals, a built
 *  transfer function from the highest power down. */
class ExactControlTest extends AnyFlatSpec:

  private val exactEnv = new Environment(exactMode = true)

  private def eval(s: String, exact: Boolean = true): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(if exact then exactEnv else new Environment())

  private def expr(s: String, exact: Boolean = true): _Expression = eval(s, exact).toExpression

  /** Every leaf an exact rational or a variable: no `Double` anywhere. */
  private def allExact(e: _Expression): Boolean = e match
    case _: _Rational => true
    case _: _Number   => false
    case _            => e.children.forall(allExact)

  /** No exponent holds a `Double`: `z^2`, never `z^2.0`; a symbolic exponent such as `n` is fine. */
  private def exponentsExact(e: _Expression): Boolean = e match
    case Power(b, k) => allExact(k) && exponentsExact(b)
    case _           => e.children.forall(exponentsExact)

  private def ratios(e: _Expression): Int =
    (if e.isInstanceOf[Ratio] then 1 else 0) + e.children.map(ratios).sum

  private def at(e: _Expression, name: String, x: Double): Double =
    e.eval(new Environment(variables = Map(name -> _Number(x)))) match
      case Right(_Number(d)) => d
      case other             => fail(s"$e at $name = $x gave $other")

  /** The cells of an exact matrix answer as `(numerator, denominator)` pairs, row by row. */
  private def cells(s: String): Vector[Vector[(BigInt, BigInt)]] = eval(s) match
    case Left(m: _Matrix) =>
      Vector.tabulate(m.rows, m.cols)((i, j) => m.elems(i * m.cols + j) match
        case r: _Rational => (r.num, r.den)
        case other        => fail(s"$s: cell $other is not exact"))
    case other => fail(s"$s gave $other")

  private def agrees(exact: _Expression, written: String, name: String, points: List[Double]): Unit =
    val reference = expr(written, exact = false)
    for x <- points do
      val (a, b) = (at(exact, name, x), at(reference, name, x))
      assert(math.abs(a - b) <= 1e-12 * math.max(1.0, math.abs(b)), s"$exact against $written at $x")

  "feedback, series and parallel" should "answer exactly, from the highest power down" in {
    val fb = expr("feedback(1/(s*(s+2)), 1, s)")
    assert(allExact(fb) && exponentsExact(fb), fb)
    assert(fb.toString == "(1 / (((s ^ 2) + (2 * s)) + 1))", "the owner's decision: descending powers")
    agrees(fb, "1/(s^2 + 2*s + 1)", "s", List(0.5, 2.0, -3.0))
    val se = expr("series(1/(s+1), 2/(3*s+1), s)")
    assert(allExact(se) && ratios(se) == 1, se)
    agrees(se, "2/((s+1)*(3*s+1))", "s", List(0.5, 2.0))
    val pa = expr("parallel(1/(s+1), 1/(2*s), s)")
    assert(allExact(pa) && ratios(pa) == 1, pa)
    agrees(pa, "1/(s+1) + 1/(2*s)", "s", List(0.5, 2.0))
  }

  it should "keep the primitive form: integer coefficients, the denominator leading positive" in {
    val half = expr("feedback((1/2)/(s + 1/2), 1, s)")
    assert(allExact(half), half)
    agrees(half, "1/(2*s + 2)", "s", List(0.5, 3.0))
    assert(half.toString == "(1 / ((2 * s) + 2))", half)
  }

  "routhTable" should "have exact cells for exact coefficients" in {
    val two = (n: Int) => (BigInt(n), BigInt(1))
    assert(cells("routhTable(1/(s^3 + s^2 + 2*s + 2), s)") ==
      Vector(Vector(two(1), two(2)), Vector(two(1), two(2)), Vector(two(2), two(0)), Vector(two(2), two(0))))  // F_0490: the auxiliary row
    assert(cells("routhTable(1/(2*s^3 + 3*s^2 + s + 1), s)")(2)(0) == (BigInt(1), BigInt(3)))
  }

  "ctrb and obsv" should "be exact matrices for exact operands" in {
    val w = (n: Int, d: Int) => (BigInt(n), BigInt(d))
    assert(cells("ctrb([[0, 1], [-2, -3]], [[0], [1/3]])") == Vector(Vector(w(0, 1), w(1, 3)), Vector(w(1, 3), w(-1, 1))))
    assert(cells("obsv([[0, 1], [-2, -3]], [[1, 0]])") == Vector(Vector(w(1, 1), w(0, 1)), Vector(w(0, 1), w(1, 1))))
  }

  "acker" should "give the exact gain for exact operands and poles" in {
    val w = (n: Int) => (BigInt(n), BigInt(1))
    assert(cells("acker([[0, 1], [-2, -3]], [[0], [1]], [[-2, -3]])") == Vector(Vector(w(4), w(2))))
    assert(cells("acker([[0, 1], [-2, -3]], [[0], [1]], [[-1 + 2*i, -1 - 2*i]])") == Vector(Vector(w(3), w(-1))))
  }

  "c2d by substitution" should "answer exactly for an exact plant and period" in {
    val tustin = expr("c2d(1/(s+1), s, z, 1/10, tustin)")
    assert(allExact(tustin), tustin)
    agrees(tustin, "(z + 1)/(21*z - 19)", "z", List(2.0, -0.5))
    val forward = expr("c2d(1/(s+1), s, z, 1/5, forward)")
    assert(allExact(forward), forward)
    agrees(forward, "1/(5*z - 4)", "z", List(2.0, -0.5))
    val backward = expr("c2d(1/(s+1), s, z, 1/5, backward)")
    assert(allExact(backward), backward)
    agrees(backward, "z/(6*z - 5)", "z", List(2.0, -0.5))
  }

  "ztrans and invztrans" should "answer exactly on exact input" in {
    val geometric = expr("ztrans((1/2)^n, n, z)")
    assert(allExact(geometric) && exponentsExact(geometric), geometric)
    agrees(geometric, "z/(z - 0.5)", "z", List(2.0, -3.0))
    val ramp = expr("ztrans(n, n, z)")
    assert(allExact(ramp) && exponentsExact(ramp), ramp)
    agrees(ramp, "z/(z - 1)^2", "z", List(2.0, -3.0))
  }

  it should "invert an exact rational with rational poles exactly" in {
    val two = expr("invztrans(z/((z - 1/2)*(z - 1/3)), z, n)")
    assert(allExact(two) && exponentsExact(two), two)
    agrees(two, "6*0.5^n - 6*(1/3)^n", "n", List(0.0, 1.0, 4.0))
  }

  "a zoh discretisation" should "fold into a loop, and be read by limit" in {
    // Its coefficients hold exp(-T), so it is in the Double tier, exponents included (the exact-tier rule).
    val loop = expr("feedback(c2d(1/(s+1), s, z, 1/5, zoh), 1, z)")
    assert(ratios(loop) == 1, loop)
    eval("limit(c2d(1/((s+1)*(s+2)), s, z, 1/5, zoh), z, 1)") match
      case Right(_Number(d)) => assert(math.abs(d - 0.5) < 1e-9, d)
      case other             => fail(s"the DC gain, not $other")
  }

  // F_0497 (Leonardo_Training/L_0140): arx2tf read its coefficients as Doubles, so an exact model answered in decimals.
  "arx2tf" should "answer an exact model exactly, and a Double one as before" in {
    val g = expr("arx2tf([[1/2]], [[1/2]], 1, z)")
    assert(allExact(g) && exponentsExact(g), g)
    agrees(g, "0.5/(z - 0.5)", "z", List(2.0, 3.5, -1.5))
    // two autoregressive terms, two coefficients per input, two inputs: a 1x2 row of exact fractions
    eval("arx2tf([[3/4], [-1/8]], [[1, 2], [1/3, 0]], 1, z)") match
      case Left(m: _Matrix) =>
        assert(m.rows == 1 && m.cols == 2 && m.elems.forall(allExact), m)
        agrees(m.elems(0), "(z + 1/3)/(z^2 - 3/4*z + 1/8)", "z", List(2.0, 3.5, -1.5))
        agrees(m.elems(1), "2*z/(z^2 - 3/4*z + 1/8)", "z", List(2.0, 3.5, -1.5))
      case other => fail(s"gave $other")
    // no autoregressive part, no delay: a polynomial in 1/z, written over a power of z
    val fir = expr("arx2tf(0, [[1/2], [1/4]], 0, z)")
    assert(allExact(fir), fir)
    agrees(fir, "1/2 + 1/(4*z)", "z", List(2.0, 3.5, -1.5))
    // a decimal model keeps the Double route
    assert(!allExact(expr("arx2tf([[0.5]], [[0.5]], 1, z)", exact = false)))
  }

  // F_0506: the exact readers took a bare number as 1x1, which the Double readers refuse
  "the exact arx and arx2tf routes" should "decline a bare number, as the Double routes do" in {
    for call <- List("arx2tf(1/2, 1/2, 1, z)", "arx2tf([[1/2]], 1/2, 1, z)", "arx(2, 4, 0, 1, 0)",
                     "arx([[1, 0, 1, 1]], 4, 0, 1, 0)") do
      // both stay the unevaluated call (the literals print in each mode's own tier)
      val (exact, decimal) = (expr(call).toString, expr(call, exact = false).toString)
      assert(exact.startsWith("arx") && decimal.startsWith("arx"), s"$call: exact $exact, decimal $decimal")
  }

  // F_0512: nk + nb − 1 wrapped, and the exact route answered a transfer function with a zero numerator
  it should "decline an order that overflows an Int, as the Double route does" in {
    for call <- List("arx2tf([[1/2]], [[1/2], [1/3]], 2147483647, z)", "arx2tf([[1/2]], [[1/2]], 2147483647, z)") do
      val (exact, decimal) = (expr(call).toString, expr(call, exact = false).toString)
      assert(exact.startsWith("arx2tf") && decimal.startsWith("arx2tf"), s"$call: exact $exact, decimal $decimal")
  }

  // F_0498 (Leonardo_Training/L_0140): kalmanStep and arx answered exact data in decimals.

  /** The exact matrices of a `[[X, Y]]` row answer, each as `(numerator, denominator)` cells, row by row. */
  private def rowCells(s: String, env: Environment = exactEnv): Vector[Vector[Vector[(BigInt, BigInt)]]] =
    val r = Parser.parse(s, Some(30))
    assert(r.successful, s"parse failed: $s")
    r.get.eval(env) match
      case Left(row: _Matrix) if row.rows == 1 =>
        row.elems.map {
          case m: _Matrix =>
            Vector.tabulate(m.rows, m.cols)((i, j) => m.elems(i * m.cols + j) match
              case q: _Rational => (q.num, q.den)
              case other        => fail(s"$s: cell $other is not exact"))
          case q: _Rational => Vector(Vector((q.num, q.den)))
          case other        => fail(s"$s: $other is not an exact matrix")
        }
      case other => fail(s"$s gave $other")

  private val lt0140Step =
    "kalmanStep([[0], [0]], eye(2), [[0]], [[1]], stateSpace([[1, 1/10], [0, 1]], [[1/200], [1/10]], [[1, 0]], [[0]]), " +
      "eye(2)/100, [[1/10]])"

  "kalmanStep" should "take an exact step on an exact model" in {
    // S = C·P·Cᵀ + Rv = 11/10, M = [10/11, 0]ᵀ; the Joseph posterior is diag(1/11, 1), predicted through A plus Qw.
    val step   = rowCells(lt0140Step)
    val (x, p) = (step(0), step(1))
    assert(x == Vector(Vector((BigInt(10), BigInt(11))), Vector((BigInt(0), BigInt(1)))), x)
    assert(p == Vector(Vector((BigInt(61), BigInt(550)), (BigInt(1), BigInt(10))),
                       Vector((BigInt(1), BigInt(10)), (BigInt(101), BigInt(100)))), p)
  }

  it should "keep the Double route past its work cap, and for a decimal model" in {
    val capped = new Environment(exactMode = true, limits = Limits.Default.withLimit(Limit.MaxExactMatrixWork, 1))
    assert(Parser.parse(lt0140Step, Some(30)).get.eval(capped).toExpression.toString.contains("0.9090"))
    // a dense Double matrix has no leaves for allExact to read, so the decimal point is the evidence
    val decimal = expr("kalmanStep(0, 1, 0, 2, stateSpace(1, 0, 1, 0), 0, 1)", exact = false).toString
    assert(decimal.contains("1.0"), decimal)
  }

  "arx" should "give back the exact model that made noise-free exact data" in {
    // y[k] = 1/2·y[k-1] + 1/2·u[k-1]
    val call = "arx([[1, 0, 1, 1, 0, 0, 1, 0]], [[0, 1/2, 1/4, 5/8, 13/16, 13/32, 13/64, 77/128]], 1, 1, 1)"
    assert(rowCells(call) == Vector(Vector(Vector((BigInt(1), BigInt(2)))), Vector(Vector((BigInt(1), BigInt(2))))))
    // two inputs, nb = 2, na = 0: a is the exact 0 and b the 2×2 matrix of the generating coefficients,
    // y[k] = 1/2·u1[k-1] + 1/3·u1[k-2] + 1/3·u2[k-1] + 1/2·u2[k-2] (the first two samples are not fitted)
    val two = "arx([[1, 0, 2, 1, 0, 3, 1, 1, 0, 2], [0, 1, 1, 0, 2, 1, 0, 1, 3, 0]], " +
      "[[0, 0, 2/3, 11/6, 5/3, 1, 17/6, 2, 7/6, 11/6]], 0, 2, 1)"
    val model  = rowCells(two)
    val (a, b) = (model(0), model(1))
    assert(a == Vector(Vector((BigInt(0), BigInt(1)))), a)
    assert(b == Vector(Vector((BigInt(1), BigInt(2)), (BigInt(1), BigInt(3))),
                       Vector((BigInt(1), BigInt(3)), (BigInt(1), BigInt(2)))), b)
  }

  it should "decline, never crash, when a lag count overflows an Int" in {
    // F_0504: nk + nb − 1 wrapped to a negative Int, so the sample count looked long enough
    assert(eval("arx([[1, 2, 3]], [[1, 2, 3]], 0, 2, 2147483647)").isLeft)
    assert(eval("arx([[1, 2, 3]], [[1, 2, 3]], 2147483647, 1, 0)").isLeft)
  }
