package it.grypho.scala.leonardo
package optimize

import core.*
import parser.Parser
import matrix._Matrix
import org.scalatest.flatspec.AnyFlatSpec

/** F_0499 (Leonardo_Training/L_0140): on exact data `qp` answers the minimiser in exact rationals, its active set's
 *  KKT system solved and certified over the rationals; anything else keeps the decimal answer. */
class ExactQpTest extends AnyFlatSpec:

  private val exactEnv = new Environment(exactMode = true)

  private def eval(s: String, env: Environment = exactEnv): Either[_Expression, _Value] =
    val r = Parser.parse(s, if env.exactMode then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(env)

  /** The cells of an exact column answer as `(numerator, denominator)` pairs. */
  private def exactColumn(s: String): Vector[(BigInt, BigInt)] = eval(s) match
    case Left(m: _Matrix) if m.cols == 1 => m.elems.map {
      case q: _Rational => (q.num, q.den)
      case other        => fail(s"$s: cell $other is not exact")
    }
    case other => fail(s"$s gave $other")

  private def pair(n: Int, d: Int): (BigInt, BigInt) = (BigInt(n), BigInt(d))

  // LT's call: min z1² + z2² − 2·z1 − 5·z2 with z1 + 2·z2 ≤ 3 and 0 ≤ z ≤ 10.  The unconstrained minimum (1, 5/2)
  // violates the row, whose multiplier is 6/5, so z = (1 − 3/5, 5/2 − 6/5).
  private val lt0140 = "qp([[2, 0], [0, 2]], [[-2], [-5]], [[1, 2]], [[3]], [[0], [0]], [[10], [10]])"

  "qp on exact data" should "answer the exact minimiser through an active row" in {
    assert(exactColumn(lt0140) == Vector(pair(2, 5), pair(13, 10)))
  }

  it should "answer through an active bound, and through an equality with infinite bounds" in {
    // min z² − 6z on [−1, 1]: the upper bound binds
    assert(exactColumn("qp([[2]], [[-6]], 0, 0, [[-1]], [[1]])") == Vector(pair(1, 1)))
    // min z1² + z2² with z1 + z2 = 1: the equality's multiplier has either sign
    assert(exactColumn("qp([[2, 0], [0, 2]], [[0], [0]], 0, 0, [[1, 1]], [[1]], -inf, inf)") == Vector(pair(1, 2), pair(1, 2)))
    // nothing binds: the unconstrained minimum (1/3, 1/4)
    assert(exactColumn("qp([[3, 0], [0, 4]], [[-1], [-1]], 0, 0, -inf, inf)") == Vector(pair(1, 3), pair(1, 4)))
  }

  it should "keep the decimal answer past the work cap, and for decimal data" in {
    val capped = new Environment(exactMode = true, limits = Limits.Default.withLimit(Limit.MaxExactMatrixWork, 1))
    eval(lt0140, capped) match
      case Right(m: _MatrixValue) => assert(math.abs(m(0, 0) - 0.4) < 1e-9 && math.abs(m(1, 0) - 1.3) < 1e-9, m)
      case other                  => fail(s"the decimal answer, not $other")
    assert(eval(lt0140, new Environment()).isInstanceOf[Right[?, ?]])
  }
