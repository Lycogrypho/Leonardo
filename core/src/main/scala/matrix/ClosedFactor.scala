package it.grypho.scala.leonardo
package matrix

import core.*
import scalar.{Sum, Product, Ratio, Power, simplifyFullyInTier}


/* `lu` and `chol` of a matrix holding a named constant, factored symbolically (F_0404, the owner's
 *  Decision A1).
 *
 *  Under `exact on` a named constant stays a symbol (F_0289), so `[[pi, 1], [1, 2]]` is neither a
 *  matrix of exact values nor of numbers.  `det` and `inv` already answer such a matrix by cofactors
 *  (`det` is `2π − 1`); `lu` and `chol` answer it too, with `π` kept on the page:
 *  `U = [[pi, 1], [0, 2 − 1/pi]]`.  Every other closed cell of an exact session is already a value.
 *
 *  **The decisions on the way are made on the cells' readings**: a pivot is zero, `chol`'s diagonal
 *  positive, a pair of cells symmetric, by the reading at the working precision ([[evalNumeric]]),
 *  which is exact for a closed cell -- every rational function of the readings is computed exactly,
 *  so a cell that cancels to zero (`pi − pi`, `2 − 1/pi − (2·pi − 1)/pi`) reads exactly `0`.  The
 *  pivot is chosen by the `Double` magnitude, as the exact kernel chooses it, so `P` is the one the
 *  dense kernel picks.  LU is written once, [[fieldLu]], over the [[EliminationField]] of closed
 *  expressions below.
 */

/** Whether a literal is factored here: square, every cell closed, one holding a named constant, and
 *  every cell a value or readable as a number.
 *
 *  @param lit the evaluated literal
 *  @return true for such a matrix
 */
private[matrix] def closedSymbolic(lit: _Matrix): Boolean =
  lit.rows == lit.cols && lit.elems.exists(containsConstant) &&
    lit.elems.forall(c => c.freeVars.isEmpty && (_Surd.isExact(c) || doubleReading(c).isDefined))

/** The field of closed expressions: each operation builds the node, evaluates it in `env` and
 *  simplifies it in the exact tier, so `pi·1` is `pi` and no `Double` constant is invented.
 *
 *  @param env the bindings, whose working precision decides the readings
 */
private final class ClosedField(env: Environment) extends EliminationField[_Expression]:
  def zero: _Expression = _Rational.Zero
  def one: _Expression  = _Rational.One
  def sub(a: _Expression, b: _Expression): _Expression = cell(Sum(a, Product(_Rational(BigInt(-1)), b)))
  def mul(a: _Expression, b: _Expression): _Expression = cell(Product(a, b))
  def div(a: _Expression, b: _Expression): Option[_Expression] = Option.when(!isZero(b))(cell(Ratio(a, b)))
  def isZero(a: _Expression): Boolean = sign(a).contains(0)
  def magnitude(a: _Expression): Double = a match
    case _Number(d) => math.abs(d)
    case e          => doubleReading(e).collect { case _Number(d) => math.abs(d) }.getOrElse(0.0)

  /** The sign of `a`'s reading at the working precision, or `None` when it has none. */
  def sign(a: _Expression): Option[Int] = evalNumeric(a, env).toOption.flatMap {
    case v if _Surd.isExact(v) => _Surd.exactOf(v, env.workingPrecision).map(_.signum)
    case _Number(d)            => Some(math.signum(d).toInt)
    case _                     => None
  }

  /** `e` evaluated and simplified in the exact tier. */
  def cell(e: _Expression): _Expression = simplifyFullyInTier(e.eval(env).toExpression, exact = true)

/** `P·A = L·U` of a [[closedSymbolic]] matrix: the row `[[L, U, P]]`, a singular matrix included.
 *
 *  @param lit the matrix
 *  @param env the bindings
 *  @return the row of factors
 */
private[matrix] def closedLu(lit: _Matrix, env: Environment): _Matrix =
  val n = lit.rows
  val (l, u, p) = fieldLu(ClosedField(env), lit.elems, n)
  _Matrix(1, 3, Vector(_Matrix(n, n, l), _Matrix(n, n, u), _Matrix(n, n, p)))

/** `L` with `A = L·Lᵀ` of a [[closedSymbolic]] matrix, or `None` when it is not symmetric or not
 *  positive definite, by the readings.  `L`'s diagonal is the square root of each pivot, a surd when
 *  the pivot is exact.
 *
 *  @param lit the matrix
 *  @param env the bindings
 *  @return the factor
 */
private[matrix] def closedCholesky(lit: _Matrix, env: Environment): Option[_Matrix] =
  val f = ClosedField(env)
  val n = lit.rows
  val a = (i: Int, j: Int) => lit.elems(i * n + j)
  val symmetric = (0 until n).forall(i => (0 until i).forall(j => f.isZero(f.sub(a(i, j), a(j, i)))))
  val half = _Rational.of(BigInt(1), BigInt(2))
  if !symmetric then None
  else half.flatMap { h =>
    // Column by column; a column with a non-positive pivot ends the factorisation.
    (0 until n).foldLeft(Option(Vector.fill(n * n)(f.zero))) { (acc, j) =>
      acc.flatMap { l =>
        val dot  = (i: Int) => (0 until j).foldLeft(f.zero)((s, k) => f.cell(Sum(s, Product(l(i * n + k), l(j * n + k)))))
        val d    = f.sub(a(j, j), dot(j))
        Option.when(f.sign(d).contains(1)) {
          val root = f.cell(Power(d, h))
          (j + 1 until n).foldLeft(l.updated(j * n + j, root)) { (m, i) =>
            m.updated(i * n + j, f.cell(Ratio(f.sub(a(i, j), dot(i)), root)))
          }
        }
      }
    }.map(cells => _Matrix(n, n, cells))
  }
