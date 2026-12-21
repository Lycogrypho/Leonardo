package it.grypho.scala.leonardo
package matrix

import core.*
import scalar.*
import spire.math.Rational as Q


/** A real matrix read over the rationals (F_0492): exact cells as themselves, `Double` cells by their exact binary
 *  values, so arithmetic on it decides "zero" exactly.  `exact` says whether every cell was exact, which is the
 *  tier an answer computed from it is written in.
 *  @param rows  the row count
 *  @param cols  the column count
 *  @param cells the row-major cells
 *  @param exact whether every cell was an exact rational */
private[leonardo] final case class QMatrix(rows: Int, cols: Int, cells: Vector[Q], exact: Boolean):
  /** The cell at row `i`, column `j`, from zero. */
  def apply(i: Int, j: Int): Q = cells(i * cols + j)

/** One evaluated cell over the rationals, and whether it was exact; `None` for a cell that is not a finite real. */
private def resolventCell(r: Either[_Expression, _Value]): Option[(Q, Boolean)] = r match
  case Right(q: _Rational) => Some((Q(q.num, q.den), true))
  case Right(_Number(d))   => _Rational.fromDouble(d).map(q => (Q(q.num, q.den), false))
  case _                   => None

/** An evaluated operand as a [[QMatrix]] (F_0492): a dense matrix, a literal of numeric cells, or a number as a
 *  `1×1` matrix.
 *  @param r the evaluated operand
 *  @return the matrix, or `None` when a cell is not a finite real number */
private[leonardo] def qMatrixOf(r: Either[_Expression, _Value]): Option[QMatrix] = r match
  case Right(m: _MatrixValue) =>
    val cells = m.toVector.map(d => resolventCell(Right(_Number(d))))
    Option.when(cells.forall(_.isDefined))(QMatrix(m.rows, m.cols, cells.flatten.map(_._1), exact = false))
  case Left(m: _Matrix) =>
    val cells = m.elems.map(c => resolventCell(c.eval(new Environment())))
    Option.when(cells.forall(_.isDefined))(QMatrix(m.rows, m.cols, cells.flatten.map(_._1), cells.flatten.forall(_._2)))
  case other => resolventCell(other).map((q, exact) => QMatrix(1, 1, Vector(q), exact))

/** The resolvent of a square `A` over the rationals (F_0492), by the
 *  [[https://en.wikipedia.org/wiki/Faddeev%E2%80%93LeVerrier_algorithm Faddeev–LeVerrier]] recurrence:
 *  `(sI − A)⁻¹ = adj(sI − A) / det(sI − A)`.  `M₀ = 0`, `Mₖ = A·Mₖ₋₁ + cₙ₋ₖ₊₁·I`, `cₙ₋ₖ = −tr(A·Mₖ)/k`, and
 *  `adj(sI − A) = Σₖ Mₖ·sⁿ⁻ᵏ`.  Exact, so a common factor of a cell and the determinant is found exactly by the
 *  caller's `qLowestTerms`; `O(n⁴)` rational operations.
 *  @param a the square matrix
 *  @return the row-major cells of `adj(sI − A)` and `det(sI − A)`, coefficient `i` of `sⁱ` at index `i` */
private[leonardo] def exactResolvent(a: QMatrix): (Vector[QPoly], QPoly) =
  val n = a.rows
  val identity = Vector.tabulate(n * n)(k => if k / n == k % n then Q.one else Q.zero)
  def times(x: Vector[Q], y: Vector[Q]): Vector[Q] =
    Vector.tabulate(n * n)(k => (0 until n).foldLeft(Q.zero)((acc, l) => acc + x(k / n * n + l) * y(l * n + k % n)))
  def trace(x: Vector[Q]): Q = (0 until n).foldLeft(Q.zero)((acc, i) => acc + x(i * n + i))
  // State: the matrices M₁ … Mₖ so far, and the coefficients cₙ … cₙ₋ₖ, highest first.
  val (ms, cs) = (1 to n).foldLeft((Vector.empty[Vector[Q]], Vector(Q.one))) { case ((ms, cs), k) =>
    val previous = ms.lastOption.getOrElse(Vector.fill(n * n)(Q.zero))
    val mk       = times(a.cells, previous).zip(identity).map((x, e) => x + cs.last * e)
    (ms :+ mk, cs :+ -trace(times(a.cells, mk)) / k)
  }
  // ms(k − 1) multiplies s^(n − k); cs(k) is the coefficient of s^(n − k).
  val adjugate = Vector.tabulate(n * n)(cell => Vector.tabulate(n)(power => ms(n - 1 - power)(cell)))
  (adjugate, cs.reverse)
