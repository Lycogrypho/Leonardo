package it.grypho.scala.leonardo
package control

import core.*
import scalar.*
import matrix.{_Matrix, QMat, qMatrixOf, exactResolventWithin, qWords}
import spire.math.Rational as Q


/** The transfer function of a model row `[[A, B, C, D]]` (F_0492): `G(s) = C·adj(sI − A)·B / det(sI − A) + D`,
 *  the resolvent read over the rationals by `matrix.exactResolvent`, each cell in lowest terms found exactly, so a
 *  mode the input does not reach or the output does not see cancels without a threshold.  An exact model gets
 *  the exact fraction from the highest power down, as `feedback` writes it; a `Double` one a monic denominator.
 *  One input and one output answer the expression itself, so `step(ss2tf(sys, s), s, t)` composes; otherwise the
 *  matrix of transfer functions, an output per row.
 *
 *  @param sys the model row, as `stateSpace` builds it
 *  @param s   the frequency variable
 *  @return the transfer function, or `None` when `sys` is not a numeric model whose shapes conform */
def ss2tf(sys: _Expression, s: _Variable): Option[_Expression] = ss2tfOf(sys, s, new Environment()).toOption

/** The controllable canonical realisation of `G` (F_0492), as the model row `[[A, B, C, D]]`: with `G` in lowest
 *  terms and its denominator monic, `sⁿ + aₙ₋₁sⁿ⁻¹ + … + a₀`, `A` is the companion matrix whose last row is
 *  `−a₀ … −aₙ₋₁`, `B = [0 … 0 1]ᵀ`, `C` the numerator's coefficients less the direct term's share, lowest power
 *  first, and `D` the direct term of a biproper `G`.  Minimal, since the fraction was reduced first.  MATLAB's
 *  `tf2ss` numbers the states the other way round; the transfer function is the same.
 *
 *  @param g the transfer function
 *  @param s the frequency variable
 *  @return the model row, or `None` for an improper, constant or non-rational `G` */
def tf2ss(g: _Expression, s: _Variable): Option[_Expression] = tf2ssOf(g, s).toOption

/** A polynomial without its zero top coefficients. */
private def realisationTrim(p: QPoly): QPoly = p.reverse.dropWhile(_.isZero).reverse

/** The sum of two rational polynomials, untrimmed. */
private def realisationAdd(p: QPoly, q: QPoly): QPoly =
  Vector.tabulate(math.max(p.size, q.size))(i => p.lift(i).getOrElse(Q.zero) + q.lift(i).getOrElse(Q.zero))

/** A `Double` fraction from its exact lowest terms: the denominator made monic, the coefficients rounded once. */
private def realisationDoubleFraction(num: QPoly, den: QPoly, s: _Variable): _Expression =
  val lead = den.last
  val (n, d) = (num.map(c => spireToDouble(c / lead)), den.map(c => spireToDouble(c / lead)))
  if d.size == 1 then polyToExpr(n, s) else Ratio(polyToExpr(n, s), polyToExpr(d, s))

/** [[ss2tf]] with its reason (F_0492).
 *  @param sys the model row
 *  @param s   the frequency variable
 *  @param env the evaluation environment
 *  @return the transfer function or why there is none */
private[control] def ss2tfOf(sys: _Expression, s: _Variable, env: Environment): Either[String, _Expression] =
  for
    cells <- modelRow(sys, env).toRight("the model must be the [[A, B, C, D]] row stateSpace builds")
    aq    <- qMatrixOf(cells(0)).filter((m, _) => m.size == m.head.size).toRight("A must be a square numeric matrix")
    bq    <- qMatrixOf(cells(1)).filter((m, _) => m.size == aq._1.size).toRight("B must be a numeric matrix with as many rows as A")
    cq    <- qMatrixOf(cells(2)).filter((m, _) => m.head.size == aq._1.size).toRight("C must be a numeric matrix with as many columns as A")
    dq    <- qMatrixOf(cells(3)).map((d, e) =>
               // A bare 0 is the zero block of whatever shape C and B give it.
               if d.size == 1 && d.head.size == 1 && d.head.head.isZero then (Vector.fill(cq._1.size, bq._1.head.size)(Q.zero), e)
               else (d, e)).filter((d, _) => d.size == cq._1.size && d.head.size == bq._1.head.size)
               .toRight("D must be a numeric matrix with as many rows as C and as many columns as B")
    ((a, aExact), (b, bExact), (c, cExact), (d, dExact)) = (aq, bq, cq, dq)
    n        = a.size
    maxWork  = env.limits(Limit.MaxExactResolventWork)
    over     = s"the exact transfer function of this $n-state model passes Limit.MaxExactResolventWork ($maxWork word " +
               "products); a model of decimal cells is charged for their binary values"
    resolved <- exactResolventWithin(a, maxWork).toRight(over)
    (adj, det, spent) = resolved
    numerators <- ss2tfNumerators(adj, det, b, c, d, maxWork - spent).toRight(over)
  yield
    val exact = aExact && bExact && cExact && dExact
    val zero  = if exact then exactQ(Q.zero) else _Number(0)
    val transfer = numerators.map { num =>
      if num.isEmpty then zero
      else if exact then qTfFraction(num, det, s)
      else
        val (lowNum, lowDen) = qLowestTerms(num, det)
        realisationDoubleFraction(lowNum, lowDen, s)
    }
    if transfer.size == 1 then transfer.head else _Matrix(c.size, b.head.size, transfer)

/** The numerators `C·adj(sI − A)·B + D·det(sI − A)`, output by output, within `maxWork` word products (F_0526): each
 *  cell is charged its combination, `n²` scaled polynomials of degree below `n`, and the lowest terms the caller
 *  takes, a Euclidean gcd of degree `n` charged `(n + 1)³` products of the largest coefficients.
 *  @return the numerators row-major, or `None` past the budget */
private def ss2tfNumerators(adj: Vector[QPoly], det: QPoly, b: QMat, c: QMat, d: QMat, maxWork: Long): Option[Vector[QPoly]] =
  val n = det.size - 1
  def widest(qs: Iterable[Q]): Long = qs.iterator.map(qWords).maxOption.getOrElse(1L)
  val (wAdj, wDet, wB, wC) = (widest(adj.flatten), widest(det), widest(b.flatten), widest(c.flatten))
  val cells = for i <- c.indices; j <- b.head.indices yield (i, j)
  val m       = (n + 1).toLong
  val combine = m * m * m * wAdj * (wB + wC)
  cells.foldLeft(Option((Vector.empty[QPoly], 0L))) { case (acc, (i, j)) =>
    // charged before the work: the combination from the sizes known, the lowest terms once the numerator is
    acc.filter(_._2 + combine <= maxWork).flatMap { (done, spent) =>
      val viaStates = (for k <- 0 until n; l <- 0 until n yield adj(k * n + l).map(_ * c(i)(k) * b(l)(j)))
        .foldLeft(Vector.empty[Q])(realisationAdd)
      val num   = realisationTrim(realisationAdd(viaStates, det.map(_ * d(i)(j))))
      val total = spent + combine + m * m * m * widest(num) * wDet
      Option.when(total <= maxWork)((done :+ num, total))
    }
  }.map(_._1)

/** [[tf2ss]] with its reason (F_0492).
 *  @param g the transfer function, its session bindings already substituted
 *  @param s the frequency variable
 *  @return the model row or why there is none */
private[control] def tf2ssOf(g: _Expression, s: _Variable): Either[String, _Expression] =
  def binary(p: Vector[Double]): Option[QPoly] =
    val qs = p.map(x => _Rational.fromDouble(x).map(r => Q(r.num, r.den)))
    Option.when(qs.forall(_.isDefined))(qs.flatten)
  val read = qRationalCoeffs(g, s).map((n, d) => (n, d, true))
    .orElse(coeffsOf(g, s).flatMap((n, d) => for qn <- binary(n); qd <- binary(d) yield (qn, qd, false)))
  read.toRight(s"G is not a rational function of ${s.variable} with numeric coefficients").flatMap { (n0, d0, exact) =>
    val (num, den) = qLowestTerms(realisationTrim(n0), realisationTrim(d0))
    val (rawNum, rawDen) = (realisationTrim(num), realisationTrim(den))
    val order = rawDen.size - 1
    if order < 1 then Left("G is a constant gain: its realisation has no state")
    else if rawNum.size - 1 > order then
      Left(s"G is improper (numerator degree ${rawNum.size - 1} above the denominator's $order): no state-space model realises it")
    else
      val lead   = rawDen.last
      val a      = rawDen.map(_ / lead)
      val b      = rawNum.padTo(order + 1, Q.zero).map(_ / lead)
      val direct = b(order)
      val cRow   = Vector.tabulate(order)(i => b(i) - direct * a(i))
      val aCells = Vector.tabulate(order * order)(k =>
        val (i, j) = (k / order, k % order)
        if i == order - 1 then -a(j) else if j == i + 1 then Q.one else Q.zero)
      val bCells = Vector.tabulate(order)(i => if i == order - 1 then Q.one else Q.zero)
      def block(rows: Int, cols: Int, cells: Vector[Q]): _Expression =
        if exact then _Matrix(rows, cols, cells.map(exactQ))
        else _MatrixValue(rows, cols, cells.map(spireToDouble).toArray)
      Right(_Matrix(1, 4, Vector(block(order, order, aCells), block(order, 1, bCells), block(1, order, cRow),
        block(1, 1, Vector(direct)))))
  }
