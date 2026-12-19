package it.grypho.scala.leonardo
package optimize

import core.*
import matrix.{_Matrix, QMat, exactCells, qSolve}
import scalar.exactQ
import spire.math.Rational as Q


/** `qp` over the rationals (F_0499).
 *
 *  The `Double` solver finds the active set; on exact data that set's KKT system
 *  `[H Nᵀ; N 0]·[z; m] = [−f; c]` is then solved over the rationals.  The answer is certified exactly before it
 *  replaces the decimal one: `H` symmetric positive definite (so the KKT point is the unique minimiser), every
 *  inequality multiplier `≥ 0`, and every constraint satisfied.  A step that fails gives `None`, and the
 *  decimal answer stands: a wrong active set can never become a confident exact answer.
 */

private def qpQ(r: _Rational): Q = Q(r.num, r.den)

/** An evaluated operand as exact rows: a matrix of exact cells, or an exact number as `1×1`. */
private def qpRows(r: Either[_Expression, _Value]): Option[QMat] = r match
  case Left(m: _Matrix)    => exactCells(m).map(cs => Vector.tabulate(m.rows, m.cols)((i, j) => qpQ(cs(i * m.cols + j))))
  case Right(q: _Rational) => Some(Vector(Vector(qpQ(q))))
  case _                   => None

/** An exact column of `n` entries: `n×1`, `1×n`, or a number when `n = 1`. */
private def qpColumn(e: _Expression, n: Int, env: Environment): Option[Vector[Q]] =
  qpRows(e.eval(env)).filter(m => (m.size == n && m.forall(_.size == 1)) || (m.size == 1 && m.head.size == n)).map(_.flatten)

/** A constraint group `M z ≤ c` (or `= c`) read exactly: `Some(None)` for the absent group `0, 0`. */
private def qpGroup(a: _Expression, b: _Expression, n: Int, env: Environment): Option[Option[(QMat, Vector[Q])]] =
  (a.eval(env), b.eval(env)) match
    case (Right(x: _Rational), Right(y: _Rational)) if qpQ(x).isZero && qpQ(y).isZero => Some(None)
    case (ra, _) =>
      for
        am <- qpRows(ra) if am.head.size == n
        bv <- qpColumn(b, am.size, env)
      yield Some((am, bv))

/** Exact bounds, a number for every variable or a column of `n`; an infinite entry is no bound (`None`). */
private def qpBounds(e: _Expression, n: Int, env: Environment): Option[Vector[Option[Q]]] =
  def cell(x: _Expression): Option[Option[Q]] = x match
    case r: _Rational                => Some(Some(qpQ(r)))
    case _Number(d) if d.isInfinite  => Some(None)
    case _                           => None
  e.eval(env) match
    case Left(m: _Matrix) if (m.rows == n && m.cols == 1) || (m.rows == 1 && m.cols == n) =>
      val cells = m.elems.map(c => cell(c.eval(env).toExpression))
      Option.when(cells.forall(_.isDefined))(cells.map(_.get))
    case other => cell(other.toExpression).map(Vector.fill(n)(_))

/** `H` symmetric with every pivot of its elimination positive: positive definite, decided exactly. */
private def qPositiveDefinite(h: QMat): Boolean =
  val n = h.size
  h.indices.forall(i => h(i).size == n && h.indices.forall(j => h(i)(j) == h(j)(i))) && {
    val a = h.map(_.toArray).toArray
    (0 until n).forall { k =>
      a(k)(k).signum > 0 && {
        for i <- k + 1 until n do
          val f = a(i)(k) / a(k)(k)
          for j <- k until n do a(i)(j) = a(i)(j) - f * a(k)(j)
        true
      }
    }
  }

/** The active rows `nⱼ·z = cⱼ`, equalities first, each flagged when its multiplier must be `≥ 0`; `None` when
 *  an active constraint names data that is not there. */
private def qpActiveRows(n: Int, in: Option[(QMat, Vector[Q])], eg: Option[(QMat, Vector[Q])],
                         lo: Vector[Option[Q]], hi: Vector[Option[Q]],
                         active: Vector[QpConstraint]): Option[Vector[(Vector[Q], Q, Boolean)]] =
  def unit(i: Int, s: Q): Vector[Q] = Vector.tabulate(n)(j => if j == i then s else Q.zero)
  val equalities = eg.toVector.flatMap((am, bv) => am.zip(bv).map((row, c) => (row, c, false)))
  val bound = active.map {
    case QpConstraint.Row(k)   => in.filter(_._1.indices.contains(k)).map((am, bv) => (am(k), bv(k), true))
    case QpConstraint.Lower(i) => lo.lift(i).flatten.map(l => (unit(i, -Q.one), -l, true))
    case QpConstraint.Upper(i) => hi.lift(i).flatten.map(u => (unit(i, Q.one), u, true))
  }
  Option.when(bound.forall(_.isDefined))(equalities ++ bound.map(_.get))

/** The exact minimiser of a `qp` node whose `Double` solve answered with the active set `active`, or `None` for
 *  the decimal answer.  Charged `s³ + n³ + (m + 2n)·n` products for a KKT system of size `s`, against
 *  [[core.Limit.MaxExactMatrixWork]].
 *  @return the `n×1` column of exact cells */
private[optimize] def qpExact(h: _Expression, f: _Expression, a: _Expression, b: _Expression,
                              eq: Option[(_Expression, _Expression)], lb: _Expression, ub: _Expression,
                              active: Vector[QpConstraint], env: Environment): Option[_Expression] =
  for
    hm   <- qpRows(h.eval(env))
    n     = hm.size
    fv   <- qpColumn(f, n, env)
    in   <- qpGroup(a, b, n, env)
    eg   <- eq.fold(Option(Option.empty[(QMat, Vector[Q])]))((p, q) => qpGroup(p, q, n, env))
    lo   <- qpBounds(lb, n, env)
    hi   <- qpBounds(ub, n, env)
    rows <- qpActiveRows(n, in, eg, lo, hi, active)
    s     = n + rows.size
    m     = in.fold(0)(_._1.size)
    if s.toLong * s * s + n.toLong * n * n + (m + 2L * n) * n <= env.limits(Limit.MaxExactMatrixWork)
    if qPositiveDefinite(hm)
    kkt   = Array.tabulate(s, s) { (i, j) =>
              if i < n && j < n then hm(i)(j)
              else if i < n then rows(j - n)._1(i)
              else if j < n then rows(i - n)._1(j)
              else Q.zero
            }
    sol  <- qSolve(kkt, Array.tabulate(s)(i => if i < n then -fv(i) else rows(i - n)._2))
    z     = sol.take(n)
    dot   = (row: Vector[Q]) => row.indices.foldLeft(Q.zero)((acc, j) => acc + row(j) * z(j))
    if rows.indices.forall(j => !rows(j)._3 || sol(n + j).signum >= 0)
    if in.forall((am, bv) => am.indices.forall(k => dot(am(k)) <= bv(k)))
    if eg.forall((am, bv) => am.indices.forall(k => dot(am(k)) == bv(k)))
    if z.indices.forall(i => lo(i).forall(_ <= z(i)) && hi(i).forall(z(i) <= _))
  yield _Matrix(n, 1, z.map(exactQ))
