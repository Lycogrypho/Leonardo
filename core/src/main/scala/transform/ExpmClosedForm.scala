package it.grypho.scala.leonardo
package transform

import core.*
import scalar.*
import matrix.{MatScale, QMatrix, _Matrix, qMatrixOf, exactResolvent}
import spire.math.Rational as Q


/** `e^(A·t)` in closed form (F_0492): cell `(i, j)` is `L⁻¹{adj(sI − A)ᵢⱼ / det(sI − A)}`, the resolvent read
 *  over the rationals by `matrix.exactResolvent` and inverted by [[inverseLaplaceOf]].  An exact `A` therefore
 *  gets an exact answer (F_0489's exact route), a complex pair its `cos`/`sin` form, and a repeated eigenvalue its
 *  polynomial factors, with no eigenvector basis to go wrong on a defective matrix.  Each cell is put in lowest
 *  terms exactly first, so a pole the cell does not have never appears in it.
 *
 *  @param a the constant matrix, numeric
 *  @param t the time variable
 *  @return the `n×n` matrix of closed forms, or `None` when `A` is not a square numeric matrix of at most
 *          [[core.Limit.MaxSymbolicDim]] rows, or a cell has no closed-form inverse */
def expmAt(a: _Expression, t: _Variable): Option[_Expression] =
  val env = new Environment()
  a.eval(env) match
    case r @ (Right(_: _MatrixValue) | Left(_: _Matrix)) =>
      qMatrixOf(r).flatMap(q => expmClosedOf(q, t, env.limits(Limit.MaxSymbolicDim)).toOption)
    case _ => None

/** [[expmAt]] with its reason (F_0492).
 *  @param a      the matrix over the rationals
 *  @param t      the time variable
 *  @param maxDim the largest order written in closed form
 *  @return the closed form or why there is none */
private[transform] def expmClosedOf(a: QMatrix, t: _Variable, maxDim: Long): Either[String, _Expression] =
  val n = a.rows
  if a.cols != n then Left(s"A must be square, and it is ${a.rows}×${a.cols}")
  else if n > maxDim then Left(s"the closed form is written for at most $maxDim states (Limit.MaxSymbolicDim), and A has $n")
  else
    // The frequency variable only lives inside the transform: any name but t's.
    val s              = _Variable(if t.variable == "s" then "p" else "s")
    val (adj, det)     = exactResolvent(a)
    val zero           = if a.exact then exactQ(Q.zero) else _Number(0)
    def poly(p: QPoly) = if a.exact then qPolyToExpr(p, s) else expmDoublePoly(p, s)
    val cells = adj.zipWithIndex.map { (num, k) =>
      if num.forall(_.isZero) then Right(zero)
      else
        val (lowNum, lowDen) = qLowestTerms(num, det)
        val inverse          = inverseLaplaceOf(Ratio(poly(lowNum), poly(lowDen)), s, t)
        if inverse.isInstanceOf[_InverseLaplace] then
          Left(s"cell (${k / n + 1}, ${k % n + 1}) of (sI - A)^-1 has no closed-form inverse Laplace transform")
        else Right(inverse)
    }
    cells.collectFirst { case Left(why) => why }.toLeft(_Matrix(n, n, cells.collect { case Right(c) => c }))

/** A rational polynomial written with `Double` coefficients, from the highest power down: the tier of a `Double`
 *  `A`, whose binary values were read exactly only so the cancellation could be exact. */
private def expmDoublePoly(p: QPoly, s: _Variable): _Expression =
  val terms = p.zipWithIndex.reverse.collect {
    case (c, 0) if !c.isZero => _Number(spireToDouble(c))
    case (c, 1) if !c.isZero => if c == Q.one then s else Product(_Number(spireToDouble(c)), s)
    case (c, i) if !c.isZero =>
      val power = Power(s, _Number(i.toDouble))
      if c == Q.one then power else Product(_Number(spireToDouble(c)), power)
  }
  if terms.isEmpty then _Number(0) else terms.reduce(Sum.apply)

/** The factors of an operand that reads as `A·t` (F_0492), in product order and free of `t`: `A·t`, `t·A`, a factor
 *  free of `t` on either side (a scalar product, a matrix product or a scaling), a quotient by a scalar, or a
 *  literal whose every cell is a multiple of `t`, which is one factor, its matrix of multipliers.  The order is
 *  kept, since a matrix product does not commute.
 *  @param x the evaluated operand
 *  @param t the time variable
 *  @return the factors, or `None` when the operand is not linear in `t` with no constant part */
private[transform] def expmFactors(x: _Expression, t: _Variable): Option[Vector[_Expression]] = x match
  case v: _Variable if v.variable == t.variable          => Some(Vector.empty)
  case Product(a, b) if !dependsOn(a, t)                 => expmFactors(b, t).map(a +: _)
  case Product(a, b) if !dependsOn(b, t)                 => expmFactors(a, t).map(_ :+ b)
  case p: _MatrixProductShaped if !dependsOn(p.left, t)  => expmFactors(p.right, t).map(p.left +: _)
  case p: _MatrixProductShaped if !dependsOn(p.right, t) => expmFactors(p.left, t).map(_ :+ p.right)
  case MatScale(k, m) if !dependsOn(k, t)                => expmFactors(m, t).map(k +: _)
  case Ratio(a, b) if !dependsOn(b, t)                   => expmFactors(a, t).map(_ :+ Ratio(_Rational(1), b))
  case m: _Matrix =>
    val multipliers = m.elems.map(cell => collect(cell, t).flatMap {
      case Vector(c0) if isZeroLiteral(c0)                         => Some(c0)
      case Vector(c0, c1) if isZeroLiteral(c0) && !dependsOn(c1, t) => Some(c1)
      case _                                                       => None
    })
    Option.when(multipliers.forall(_.isDefined))(Vector(_Matrix(m.rows, m.cols, multipliers.flatten)))
  case _ => None

/** `A` from the factors [[expmFactors]] found (F_0492), multiplied over the rationals rather than by the evaluator,
 *  so an exact product stays exact: each matrix factor read by `qMatrixOf`, each scalar as a number.
 *  @param factors the factors, in product order
 *  @param env     the evaluation environment
 *  @return `A`, or `None` when a factor is not numeric, the matrices do not conform, or there is no matrix */
private[transform] def expmMatrixOf(factors: Vector[_Expression], env: Environment): Option[QMatrix] =
  val read = factors.map(f => f.eval(env) match
    case r @ (Right(_: _MatrixValue) | Left(_: _Matrix)) => qMatrixOf(r).map(Right(_))
    case r                                               => qMatrixOf(r).map(q => Left((q.cells.head, q.exact))))
  if read.exists(_.isEmpty) then None
  else
    val items    = read.flatten
    val matrices = items.collect { case Right(m) => m }
    val scalars  = items.collect { case Left(k) => k }
    val product  = matrices.headOption.flatMap(first =>
      matrices.tail.foldLeft(Option(first))((acc, m) => acc.filter(_.cols == m.rows).map(expmTimes(_, m))))
    product.map { m =>
      val k = scalars.foldLeft(Q.one)(_ * _._1)
      QMatrix(m.rows, m.cols, m.cells.map(_ * k), m.exact && scalars.forall(_._2))
    }

/** The product of two conforming rational matrices. */
private def expmTimes(a: QMatrix, b: QMatrix): QMatrix =
  QMatrix(a.rows, b.cols, Vector.tabulate(a.rows * b.cols)(k =>
    (0 until a.cols).foldLeft(Q.zero)((acc, l) => acc + a(k / b.cols, l) * b(l, k % b.cols))), a.exact && b.exact)
