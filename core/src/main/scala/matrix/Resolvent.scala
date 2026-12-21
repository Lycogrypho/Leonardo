package it.grypho.scala.leonardo
package matrix

import core.*
import scalar.*
import spire.math.Rational as Q


/** One evaluated cell over the rationals, and whether it was exact; `None` for a cell that is not a finite real. */
private def resolventCell(r: Either[_Expression, _Value]): Option[(Q, Boolean)] = r match
  case Right(q: _Rational) => Some((Q(q.num, q.den), true))
  case Right(_Number(d))   => _Rational.fromDouble(d).map(q => (Q(q.num, q.den), false))
  case _                   => None

/** An evaluated operand as a rational matrix (F_0492, on [[QMat]] since F_0517), and whether every cell was exact,
 *  the tier an answer computed from it is written in.  Exact cells enter as themselves and `Double` cells by their
 *  exact binary values, so arithmetic on it decides "zero" exactly.  A dense matrix, a literal of numeric cells,
 *  or a number as a `1×1` matrix.
 *  @param r the evaluated operand
 *  @return the matrix and its exactness, or `None` when a cell is not a finite real number */
private[leonardo] def qMatrixOf(r: Either[_Expression, _Value]): Option[(QMat, Boolean)] =
  def grid(rows: Int, cols: Int, cells: Vector[Option[(Q, Boolean)]]): Option[(QMat, Boolean)] =
    Option.when(cells.forall(_.isDefined))(
      (Vector.tabulate(rows, cols)((i, j) => cells(i * cols + j).get._1), cells.forall(_.exists(_._2))))
  r match
    case Right(m: _MatrixValue) => grid(m.rows, m.cols, m.toVector.map(d => resolventCell(Right(_Number(d)))))
    case Left(m: _Matrix)       => grid(m.rows, m.cols, m.elems.map(c => resolventCell(c.eval(new Environment()))))
    case other                  => resolventCell(other).map((q, exact) => (Vector(Vector(q)), exact))

/** The resolvent of a square `A` over the rationals (F_0492), by the
 *  [[https://en.wikipedia.org/wiki/Faddeev%E2%80%93LeVerrier_algorithm Faddeev–LeVerrier]] recurrence:
 *  `(sI − A)⁻¹ = adj(sI − A) / det(sI − A)`.  `M₀ = 0`, `Mₖ = A·Mₖ₋₁ + cₙ₋ₖ₊₁·I`, `cₙ₋ₖ = −tr(A·Mₖ)/k`, and
 *  `adj(sI − A) = Σₖ Mₖ·sⁿ⁻ᵏ`.  Exact, so a common factor of a cell and the determinant is found exactly by the
 *  caller's `qLowestTerms`; `O(n⁴)` rational operations.
 *  @param a the square matrix
 *  @return the row-major cells of `adj(sI − A)` and `det(sI − A)`, coefficient `i` of `sⁱ` at index `i` */
private[leonardo] def exactResolvent(a: QMat): (Vector[QPoly], QPoly) =
  val n        = a.size
  val identity = qIdentity(n)
  def trace(x: QMat): Q = (0 until n).foldLeft(Q.zero)((acc, i) => acc + x(i)(i))
  // State: the matrices M₁ … Mₖ so far, and the coefficients cₙ … cₙ₋ₖ, highest first.
  val (ms, cs) = (1 to n).foldLeft((Vector.empty[QMat], Vector(Q.one))) { case ((ms, cs), k) =>
    val previous = ms.lastOption.getOrElse(Vector.fill(n, n)(Q.zero))
    val product  = qMatMul(a, previous)
    val mk       = Vector.tabulate(n, n)((i, j) => product(i)(j) + cs.last * identity(i)(j))
    (ms :+ mk, cs :+ -trace(qMatMul(a, mk)) / k)
  }
  // ms(k − 1) multiplies s^(n − k); cs(k) is the coefficient of s^(n − k).
  val adjugate = Vector.tabulate(n * n)(cell => Vector.tabulate(n)(power => ms(n - 1 - power)(cell / n)(cell % n)))
  (adjugate, cs.reverse)
