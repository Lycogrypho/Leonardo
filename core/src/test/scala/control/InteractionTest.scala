package it.grypho.scala.leonardo
package control

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec


/** F_0402: the relative gain array, Niederlinski's index and the static decoupler (AIACE L_0122). */
class InteractionTest extends AnyFlatSpec:

  private val env = new Environment()
  private def ok[A](x: Either[InteractionFailure, A]): A = x.fold(f => fail(s"declined: $f"), identity)
  private def dense(rows: Int, cells: Double*): _MatrixValue = _MatrixValue(rows, cells.size / rows, cells.toArray)
  private def exact(src: String): _Expression =
    val r = Parser.parse(src, Some(30))
    if r.successful then r.get else fail(s"$src did not parse")

  private val woodBerry = dense(2, 12.8, -18.9, 6.6, -19.4)

  "the Wood-Berry gains" should "give lambda11 = 2.009387 and Niederlinski 0.497664 on the diagonal, -0.990701 off it" in
  {
    val l = ok(rga(woodBerry, env))
    assert(math.abs(l(0, 0) - 2.009387) < 1e-6 && math.abs(l(0, 1) + 1.009387) < 1e-6, s"$l")
    assert(math.abs(ok(niederlinski(woodBerry, Vector(0, 1), env)) - 0.497664) < 1e-6)
    // the anti-diagonal: the permuted determinant's sign is the permutation's, so the verdict is negative
    assert(math.abs(ok(niederlinski(woodBerry, Vector(1, 0), env)) + 0.990701) < 1e-6)
    assert(l(0, 1) < 0 && l(1, 0) < 0)
  }

  "rga" should "sum to 1 along every row and column" in
  {
    val g = dense(3, 2.0, -1.0, 0.5, 1.5, 3.0, -2.0, 0.25, 1.0, 4.0)
    val l = ok(rga(g, env))
    for i <- 0 until 3 do
      assert(math.abs((0 until 3).map(j => l(i, j)).sum - 1) < 1e-12)
      assert(math.abs((0 until 3).map(j => l(j, i)).sum - 1) < 1e-12)
  }

  it should "be exact on exact cells: lambda11 of Wood-Berry is 12416/6179" in
  {
    ok(rga(exact("[[12.8, -18.9], [6.6, -19.4]]"), env)) match
      case m: matrix._Matrix => assert(_Rational.of(12416, 6179).contains(m.children.head), s"$m")
      case other             => fail(s"not an exact matrix: $other")
    assert(_Rational.of(6179, 12416).contains(ok(niederlinski(exact("[[12.8, -18.9], [6.6, -19.4]]"), Vector(0, 1), env))))
  }

  "niederlinski" should "be det(G P) over the paired gains for a 3x3 pairing" in
  {
    val g = dense(3, 2.0, -1.0, 0.5, 1.5, 3.0, -2.0, 0.25, 1.0, 4.0)
    val p = Vector(1, 2, 0)
    val permuted = dense(3, (0 until 9).map(k => g(k / 3, p(k % 3)))*)
    val expected = permuted.determinant.getOrElse(fail("no determinant")) / (g(0, 1) * g(1, 2) * g(2, 0))
    assert(math.abs(ok(niederlinski(g, p, env)) - expected) < 1e-12 * math.abs(expected))
  }

  "staticDecoupler" should "make G D diagonal with the paired gains on it, dense and exact" in
  {
    for p <- List(Vector(0, 1), Vector(1, 0)) do
      val d  = ok(staticDecoupler(woodBerry, p, env))
      val gd = woodBerry.multiply(d)
      for i <- 0 until 2; j <- 0 until 2 do
        val want = if i == j then woodBerry(i, p(i)) else 0.0
        assert(math.abs(gd(i, j) - want) < 1e-12 * 20, s"$p: $gd")
    val g = exact("[[12.8, -18.9], [6.6, -19.4]]")
    ok(staticDecoupler(g, Vector(0, 1), env)) match
      case d: matrix._Matrix =>
        val product = matrix.MatProduct(g, d).eval(env)
        assert(product.toExpression == exact("[[12.8, 0], [0, -19.4]]").eval(env).toExpression, s"$product")
      case other => fail(s"not an exact matrix: $other")
  }

  "the measures" should "decline a singular, non-square or non-numeric G, a bad pairing and a zero paired gain" in
  {
    import InteractionFailure.*
    assert(rga(dense(2, 1, 2, 2, 4), env).left.exists(_.isInstanceOf[Singular]))
    assert(rga(exact("[[1, 2], [2, 4]]"), env) == Left(Singular("G is singular, exactly")))
    assert(rga(dense(1, 1, 2), env) == Left(NotSquare(1, 2)))
    assert(rga(Parser.parse("[[1, a], [2, 3]]").get, env).left.exists(_.isInstanceOf[InvalidInput]))
    assert(niederlinski(woodBerry, Vector(0), env).left.exists(_.isInstanceOf[InvalidPairing]))
    assert(niederlinski(woodBerry, Vector(1, 1), env).left.exists(_.isInstanceOf[InvalidPairing]))
    assert(staticDecoupler(dense(2, 0, 1, 1, 1), Vector(0, 1), env) == Left(ZeroPairedGain(0, 0)))
    // a gain matrix in units 1e-12 is as regular as in units 1: the rank test is relative
    assert(rga(dense(2, 12.8e-12, -18.9e-12, 6.6e-12, -19.4e-12), env).isRight)
  }
