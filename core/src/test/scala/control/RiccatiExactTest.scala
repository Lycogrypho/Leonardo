package it.grypho.scala.leonardo
package control

import core.*
import parser.Parser
import matrix._Matrix
import org.scalatest.flatspec.AnyFlatSpec

/** F_0500 (Leonardo_Training/L_0140) -- under `exact on`, `dlqr` and `dare` with a rational stabilising solution
 *  answer it exactly: the `Double` solution recognised cell by cell, then certified in the rationals (an exact zero
 *  residual, and `A − B·K` Schur-stable by an exact test).  An irrational solution stays in decimals. */
class RiccatiExactTest extends AnyFlatSpec:

  private val exactEnv = new Environment(exactMode = true)

  private def eval(s: String, exact: Boolean = true): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(if exact then exactEnv else new Environment())

  /** An exact matrix's cells as `(numerator, denominator)` pairs, row by row. */
  private def exactCells(e: _Expression): Vector[Vector[(BigInt, BigInt)]] = e match
    case m: _Matrix =>
      Vector.tabulate(m.rows, m.cols)((i, j) => m.elems(i * m.cols + j) match
        case r: _Rational => (r.num, r.den)
        case other        => fail(s"cell $other of $m is not exact"))
    case other => fail(s"not an exact matrix: $other")

  private def w(n: Int, d: Int = 1) = (BigInt(n), BigInt(d))

  private val lt = "[[1, 1/10], [0, 1]], [[1/200], [1/10]], [[1, 0], [0, 0]], [[1/10000]]"

  "dlqr" should "answer LT's double integrator exactly" in
  {
    eval(s"dlqr($lt)") match
      case Left(row: _Matrix) if row.rows == 1 && row.cols == 2 =>
        assert(exactCells(row.elems(0)) == Vector(Vector(w(50), w(10))), row)
        assert(exactCells(row.elems(1)) == Vector(Vector(w(2), w(1, 10)), Vector(w(1, 10), w(3, 200))), row)
      case other => fail(s"dlqr: $other")
  }

  "dare" should "answer the stabilising rational root, not the other one" in
  {
    // p² − (19/5)p − 4/5 = 0 has the roots 4 and −1/5; only p = 4 stabilises (2 − 8/5 = 2/5).
    eval("dare(2, 1, 4/5, 1)") match
      case Left(m: _Matrix) => assert(exactCells(m) == Vector(Vector(w(4))), m)
      case other            => fail(s"dare: $other")
    eval(s"dare($lt)") match
      case Left(m: _Matrix) => assert(exactCells(m) == Vector(Vector(w(2), w(1, 10)), Vector(w(1, 10), w(3, 200))), m)
      case other            => fail(s"dare: $other")
  }

  it should "keep an irrational solution in decimals" in
  {
    // p² − p − 1 = 0: the golden ratio.
    eval("dare(1, 1, 1, 1)") match
      case Right(m: _MatrixValue) => assert(math.abs(m(0, 0) - (1 + math.sqrt(5)) / 2) < 1e-12, m)
      case other                  => fail(s"expected the decimal solution: $other")
  }

  it should "recognise a solution whatever the units of the weights" in
  {
    // Q and R scaled by 10⁶: P scales with them, K does not.
    val scaled = "[[1, 1/10], [0, 1]], [[1/200], [1/10]], [[1000000, 0], [0, 0]], [[100]]"
    eval(s"dlqr($scaled)") match
      case Left(row: _Matrix) =>
        assert(exactCells(row.elems(0)) == Vector(Vector(w(50), w(10))), row)
        assert(exactCells(row.elems(1)) == Vector(Vector(w(2000000), w(100000)), Vector(w(100000), w(15000))), row)
      case other => fail(s"dlqr scaled: $other")
  }

  it should "leave the decimal route unchanged under exact off" in
  {
    eval(s"dlqr($lt)", exact = false) match
      case Left(row: _Matrix) => assert(row.elems.forall(_.isInstanceOf[_MatrixValue]), row)
      case other              => fail(s"dlqr: $other")
  }

  "the exact Schur-Cohn test" should "tell a polynomial with every root inside the unit circle" in
  {
    import spire.math.Rational as Q
    // (z − 1/2)(z + 1/3) = z² − z/6 − 1/6: stable.  (z − 2)(z − 1/2): not.  z − 1: on the circle, not.
    assert(riccatiSchurStable(Vector(Q(-1, 6), Q(-1, 6), Q.one)))
    assert(!riccatiSchurStable(Vector(Q.one, Q(-5, 2), Q.one)))
    assert(!riccatiSchurStable(Vector(-Q.one, Q.one)))
    // z² + 81/100, a complex pair at radius 9/10: stable.  z² + 121/100, at 11/10: not.
    assert(riccatiSchurStable(Vector(Q(81, 100), Q.zero, Q.one)))
    assert(!riccatiSchurStable(Vector(Q(121, 100), Q.zero, Q.one)))
  }
