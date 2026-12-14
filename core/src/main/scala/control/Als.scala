package it.grypho.scala.leonardo
package control

import core.*
import matrix.{numericalRank, rankTolerance}
import optimize.{qpSolve, QpFailure}


// Autocovariance least squares (F_0414, AIACE F_0182).
//
// A Kalman filter's noise covariances `Qw` and `Rv` are usually engineered by hand.  ALS estimates them
// from data (Odelson, Rajamani and Rawlings 2006; Rajamani and Rawlings 2009): run any stable filter over
// the record, and the autocovariances of its innovations are LINEAR in the unknown entries of `Qw` and `Rv`,
// so their sample estimates give a linear least-squares problem.  One-step residuals alone cannot separate
// the two, since they mix the measurement noise with the process noise the filter passes through.

/** How a covariance is parametrised in an ALS estimate (F_0414).  The fewer unknowns, the better the
 *  estimate is identified; AIACE's case is [[CovarianceStructure.Scaled]] for both. */
enum CovarianceStructure:
  /** `q·M₀` for a given symmetric positive semidefinite shape `M₀`: one unknown, `q ≥ 0`.
   *  @param shape `M₀` */
  case Scaled(shape: _MatrixValue)
  /** A diagonal matrix: one unknown per entry, each `≥ 0`. */
  case Diagonal
  /** A full symmetric matrix: one unknown per entry on or above the diagonal, held positive semidefinite: the
   *  unconstrained estimate when it is, otherwise the least squares over the cone, certified (F_0416). */
  case Full

/** An ALS estimate of a filter's noise covariances (F_0414).  **A statistical estimate, not a
 *  certified answer**: it is as good as the record is long, which is why the fit's residual is reported
 *  rather than held to a tolerance.
 *
 *  @param qw       the process noise covariance, `nw×nw` (the columns of `G`)
 *  @param rv       the measurement noise covariance, `p×p`
 *  @param residual `‖A_ls·θ − b‖ / ‖b‖`, how well the model's autocovariances fit the sample ones
 *  @param lags     the autocovariance lags fitted, `0 … lags`
 *  @param samples  the innovations used, after the burn-in
 */
final case class AlsEstimate(qw: _MatrixValue, rv: _MatrixValue, residual: Double, lags: Int, samples: Int)

/** Why [[alsEstimate]] gave no estimate (F_0414). */
enum AlsFailure:
  /** The operands do not conform, or an argument is out of range; `detail` says how. */
  case InvalidInput(detail: String)
  /** The filter's error dynamics `A − A·M·C` are not stable, so the innovations are not stationary and
   *  their autocovariances describe nothing: choose a stabilising gain `M` (`kalmanGain` gives one). */
  case UnstableFilter
  /** A Stein equation of the model side, `X = Ā·X·Āᵀ + Q`, was solved with a relative residual above
   *  `0.5·10⁻ᵖ`.
   *  @param residual `‖Ā·X·Āᵀ − X + Q‖ / (‖Ā‖²‖X‖ + ‖X‖ + ‖Q‖)`, Frobenius norms */
  case Uncertified(residual: Double)
  /** Fewer equations, `p²·(lags + 1)`, than unknowns: more lags, or a coarser structure.
   *  @param equations the equations
   *  @param unknowns  the unknowns */
  case TooFewEquations(equations: Int, unknowns: Int)
  /** The autocovariances do not determine every unknown: the least-squares matrix, each column
   *  normalised, has rank below the unknowns' count at the library's rank tolerance.  A coarser structure,
   *  a different `G`, or more lags.
   *  @param rank     its numerical rank
   *  @param unknowns the unknowns */
  case NotIdentifiable(rank: Int, unknowns: Int)
  /** A [[CovarianceStructure.Full]] estimate is not positive semidefinite and the least squares over the cone
   *  was not certified within the budget left of [[core.Limit.MaxAlsWork]] (F_0416); the unconstrained estimate
   *  is carried, so the caller can see how far it is.
   *  @param which    `Qw` or `Rv`
   *  @param estimate the unconstrained estimate */
  case NotSemidefinite(which: String, estimate: _MatrixValue)
  /** The non-negative least squares declined.
   *  @param failure why */
  case Qp(failure: QpFailure)
  /** The work is past [[core.Limit.MaxAlsWork]], or the fit's `k` unknowns make the `k×k` singular value
   *  decomposition that reads its rank pass [[core.Limit.MaxSvdWork]] (`k ≤ 215` by default).  The work,
   *  each term weighted by its measured cost: the filter `T·n·(n + p + m)`, the autocovariances
   *  `T'·p²·(lags + 1)`, the doubling `n³·(S + k·(2S + 2))` with `S` squarings, the model columns
   *  `k·(lags + 1)·(p·n² + p²·n)` and the fit `4·r·k² + 40·k³`, `r = p²·(lags + 1)`.
   *  @param work  the work, or the decomposition's
   *  @param limit the budget */
  case TooLarge(work: Double, limit: Long)
  /** The singular value decomposition that reads the fit's rank did not converge. */
  case Undecomposable

/** Estimates a Kalman filter's noise covariances `Qw` and `Rv` from data by **autocovariance least
 *  squares** (F_0414, AIACE F_0182).
 *
 *  The model is `x[k+1] = A·x + B·u + G·w`, `y = C·x + D·u + v`, `w ~ (0, Qw)`, `v ~ (0, Rv)`, uncorrelated.
 *  A filter with the measurement-update gain `M` (what [[kalmanGain]] answers and [[kalmanStep]] applies)
 *  runs over the record from `x̂ = 0`; its innovations `e = y − C·x̂ − D·u` have, in steady state,
 *  `C₀ = C·P·Cᵀ + Rv` and `Cⱼ = C·Āʲ·P·Cᵀ − C·Āʲ⁻¹·A·M·Rv` for `j ≥ 1`, with `Ā = A − A·M·C` and
 *  `P = Ā·P·Āᵀ + G·Qw·Gᵀ + A·M·Rv·Mᵀ·Aᵀ`.  Each is linear in the unknowns, one Stein equation per
 *  unknown, so the sample autocovariances up to `lags` give a least-squares problem.  The Stein equations
 *  are solved by Smith's doubling with the squares `Ā^(2^s)` formed once for all of them (one [[dlyap]]
 *  per unknown cost 5–8 ms each at any size), the squares shrinking being the proof that the filter is
 *  stable, and each solution certified by its residual.  **Any stable `M` serves**: the formulas hold for a suboptimal filter, which is the point —
 *  the covariances that would give the optimal one are what is unknown.
 *
 *  Solved with the least-squares matrix's columns normalised: [[CovarianceStructure.Scaled]] and
 *  [[CovarianceStructure.Diagonal]] unknowns kept non-negative through [[optimize.qpSolve]], a
 *  [[CovarianceStructure.Full]] one unconstrained, and when that estimate is not positive semidefinite, the
 *  least squares over the cone by a certified accelerated projected gradient (F_0416).  Declined when the unknowns
 *  are not identified (the normalised matrix's rank).
 *
 *  @param a           the state matrix, `n×n`
 *  @param b           the input matrix, `n×m`
 *  @param c           the output matrix, `p×n`
 *  @param d           the feedthrough, `p×m`
 *  @param g           the process noise's entry, `n×nw` (`I` when the noise enters every state)
 *  @param gain        the filter's measurement-update gain `M`, `n×p`, with `A − A·M·C` stable
 *  @param u           the inputs, `m×T`
 *  @param y           the outputs, `p×T`
 *  @param lags        the autocovariance lags to fit, `≥ 0`
 *  @param burnIn      the first innovations to discard (the transient of `x̂ = 0`), `≥ 0`
 *  @param qwStructure how `Qw` (`nw×nw`) is parametrised
 *  @param rvStructure how `Rv` (`p×p`) is parametrised
 *  @param env         the precision of the Lyapunov certificates and of the rank tolerance, and the budgets
 *  @return the estimate, or why there is none
 */
def alsEstimate(a: _MatrixValue, b: _MatrixValue, c: _MatrixValue, d: _MatrixValue, g: _MatrixValue,
                gain: _MatrixValue, u: _MatrixValue, y: _MatrixValue, lags: Int, burnIn: Int,
                qwStructure: CovarianceStructure, rvStructure: CovarianceStructure,
                env: Environment): Either[AlsFailure, AlsEstimate] =
  import AlsFailure.*
  val (n, m, p, nw, t) = (a.rows, b.cols, c.rows, g.cols, y.cols)
  val shapes = List(
    (a, n, n, "A"), (b, n, m, "B"), (c, p, n, "C"), (d, p, m, "D"), (g, n, nw, "G"), (gain, n, p, "M"),
    (u, m, t, "u"), (y, p, t, "y"))
  val problem = shapes.collectFirst {
    case (x, r, k, what) if x.rows != r || x.cols != k => s"$what must be ${r}x$k: it is ${x.rows}x${x.cols}"
  }.orElse {
    if n < 1 || p < 1 || m < 1 || nw < 1 then Some("A, C, B and G need at least one row and column")
    else if !Seq(a, b, c, d, g, gain, u, y).forall(_.isFinite) then Some("every entry must be finite")
    else if lags < 0 then Some("lags must be 0 or more")
    else if burnIn < 0 then Some("burnIn must be 0 or more")
    else if t - burnIn < lags + 2 then Some(s"after the burn-in the record needs at least ${lags + 2} samples")
    else alsStructureProblem(qwStructure, nw, "Qw").orElse(alsStructureProblem(rvStructure, p, "Rv"))
  }
  problem match
    case Some(why) => Left(InvalidInput(why))
    case None =>
      val qBasis = alsBasis(qwStructure, nw)
      val rBasis = alsBasis(rvStructure, p)
      val k      = qBasis.size + rBasis.size
      val used   = t - burnIn
      val rows   = p * p * (lags + 1)
      val n3     = n.toDouble * n * n
      // every term but the doubling's, which depends on how many squarings Ā needs
      val fixed  = t.toDouble * n * (n + p + m) + used.toDouble * p * p * (lags + 1) +
                   k.toDouble * (lags + 1) * (p.toDouble * n * n + p.toDouble * p * n) +
                   4.0 * rows * k * k + 40.0 * k.toDouble * k * k
      def workAt(squares: Int): Double = fixed + n3 * (squares + k.toDouble * (2 * squares + 2))
      val limit  = env.limits(Limit.MaxAlsWork)
      val svdK   = _MatrixValue.svdWork(k, k)
      if workAt(1) > limit then Left(TooLarge(workAt(1), limit))
      else if svdK > env.limits(Limit.MaxSvdWork) then Left(TooLarge(svdK.toDouble, env.limits(Limit.MaxSvdWork)))
      else if rows < k then Left(TooFewEquations(rows, k))
      else
        val am   = a.multiply(gain)                       // the predictor gain A·M
        val abar = a.add(am.multiply(c).scale(-1.0))      // Ā = A − A·M·C
        // C·Āʲ for j = 0 … lags
        val cPow = Vector.iterate(c, lags + 1)(_.multiply(abar))
        val affordable = Iterator.from(1).takeWhile(s => s <= AlsMaxSquares && workAt(s) <= limit).foldLeft(0)((_, s) => s)
        alsSquares(abar, affordable) match
          case Left(true)  => Left(TooLarge(workAt(affordable + 1), limit))
          case Left(false) => Left(UnstableFilter)
          case Right(squares) => alsModelAndFit(squares, abar, am, cPow, a, b, c, d, g, gain, u, y, lags, burnIn,
                                                qBasis, rBasis, qwStructure, rvStructure, nw, p, used,
                                                limit - workAt(squares.size), env)

/** The most squarings of `Ā` tried: `‖Ā^(2^64)‖` has decayed for any `ρ(Ā) < 1` a `Double` can tell from 1. */
private val AlsMaxSquares = 64

/** `Ā, Ā², Ā⁴, …, Ā^(2^(S−1))`, stopping once `‖Ā^(2^S)‖_F² ≤ 2⁻⁵⁶`: Smith's doubling for
 *  `X = Ā·X·Āᵀ + Q` needs only these, and the sum it leaves out is below `2⁻⁵⁶·‖X‖`.  A square that
 *  shrank that far is the proof `ρ(Ā) < 1`.  `Left(true)` when `maxSquares` (the budget) ended first,
 *  `Left(false)` when `Ā` is not stable (a square overflows, or none shrinks within 64). */
private def alsSquares(abar: _MatrixValue, maxSquares: Int): Either[Boolean, Vector[_MatrixValue]] =
  def sq(x: _MatrixValue): Double = x.toVector.foldLeft(0.0)((s, v) => s + v * v)
  @annotation.tailrec
  def go(acc: Vector[_MatrixValue], cur: _MatrixValue): Either[Boolean, Vector[_MatrixValue]] =
    val norm2 = sq(cur)
    if !norm2.isFinite then Left(false)
    else if norm2 <= math.pow(2.0, -56) then Right(acc)
    else if acc.size >= AlsMaxSquares then Left(false)
    else if acc.size >= maxSquares then Left(true)
    else go(acc :+ cur, cur.multiply(cur))
  go(Vector.empty, abar)

/** `X = Ā·X·Āᵀ + Q` by Smith's doubling over the given squares, certified by its relative residual. */
private def alsStein(squares: Vector[_MatrixValue], abar: _MatrixValue, q: _MatrixValue,
                     env: Environment): Either[AlsFailure, _MatrixValue] =
  def frob(x: _MatrixValue): Double = math.sqrt(x.toVector.foldLeft(0.0)((s, v) => s + v * v))
  val x     = squares.foldLeft(q)((xs, s) => xs.add(s.multiply(xs).multiply(s.transpose)))
  val resid = frob(abar.multiply(x).multiply(abar.transpose).add(x.scale(-1.0)).add(q))
  val scale = frob(abar) * frob(abar) * frob(x) + frob(x) + frob(q)
  val rel   = if scale == 0.0 then 0.0 else resid / scale
  if rel <= 0.5 * math.pow(10.0, -env.precision) then Right(x) else Left(AlsFailure.Uncertified(rel))

/** The model's autocovariance columns, one Stein solution per unknown, then the fit to the record's. */
private def alsModelAndFit(squares: Vector[_MatrixValue], abar: _MatrixValue, am: _MatrixValue,
                           cPow: Vector[_MatrixValue], a: _MatrixValue, b: _MatrixValue, c: _MatrixValue,
                           d: _MatrixValue, g: _MatrixValue, gain: _MatrixValue, u: _MatrixValue, y: _MatrixValue,
                           lags: Int, burnIn: Int, qBasis: Vector[_MatrixValue], rBasis: Vector[_MatrixValue],
                           qwStructure: CovarianceStructure, rvStructure: CovarianceStructure, nw: Int, p: Int,
                           used: Int, budget: Double, env: Environment): Either[AlsFailure, AlsEstimate] =
        def lyap(rhs: _MatrixValue): Either[AlsFailure, _MatrixValue] = alsStein(squares, abar, rhs, env)
        def blocksOf(pe: _MatrixValue, rv: Option[_MatrixValue]): Vector[Double] =
          (0 to lags).toVector.flatMap { j =>
            val base = cPow(j).multiply(pe).multiply(c.transpose)
            val blk = rv match
              case None                => base
              case Some(f) if j == 0   => base.add(f)
              case Some(f)             => base.add(cPow(j - 1).multiply(am).multiply(f).scale(-1.0))
            blk.toVector
          }
        val qCols = alsSequence(qBasis.map(e => lyap(g.multiply(e).multiply(g.transpose)).map(pe => blocksOf(pe, None))))
        val rCols = alsSequence(rBasis.map(f => lyap(am.multiply(f).multiply(am.transpose)).map(pf => blocksOf(pf, Some(f)))))
        for
          qc <- qCols
          rc <- rCols
          est <- alsFit(qc ++ rc, alsSampleAutocovariances(a, b, c, d, gain, u, y, lags, burnIn), qBasis, rBasis,
                     qwStructure, rvStructure, nw, p, lags, used, budget, env)
        yield est

/** Whether a structure fits a `k×k` covariance; `None` when it does. */
private def alsStructureProblem(s: CovarianceStructure, k: Int, what: String): Option[String] = s match
  case CovarianceStructure.Scaled(m0) =>
    if m0.rows != k || m0.cols != k then Some(s"the shape of $what must be ${k}x$k: it is ${m0.rows}x${m0.cols}")
    else if !m0.isFinite then Some(s"the shape of $what must be finite")
    else if m0.toVector.forall(_ == 0.0) then Some(s"the shape of $what is zero")
    else if !alsSymmetric(m0) then Some(s"the shape of $what must be symmetric")
    else if !alsSemidefinite(m0) then Some(s"the shape of $what must be positive semidefinite")
    else None
  case _ => None

/** The basis a structure's unknowns multiply, each a symmetric `k×k` matrix. */
private def alsBasis(s: CovarianceStructure, k: Int): Vector[_MatrixValue] =
  def unit(i: Int, j: Int): _MatrixValue =
    val a = new Array[Double](k * k)
    a(i * k + j) = 1.0
    a(j * k + i) = 1.0
    _MatrixValue(k, k, a)
  s match
    case CovarianceStructure.Scaled(m0) => Vector(m0)
    case CovarianceStructure.Diagonal   => Vector.tabulate(k)(i => unit(i, i))
    case CovarianceStructure.Full       => (for i <- 0 until k; j <- i until k yield unit(i, j)).toVector

/** Symmetric relative to the largest entry, at the tolerance the Riccati family uses. */
private def alsSymmetric(x: _MatrixValue): Boolean =
  val k   = x.rows
  val big = x.toVector.foldLeft(0.0)((mx, v) => math.max(mx, math.abs(v)))
  (0 until k).forall(i => (0 until k).forall(j => math.abs(x(i, j) - x(j, i)) <= 1e-12 * big))

/** Positive semidefinite: a Cholesky of `X + 10⁻¹⁰·max|X|·I` exists (the Riccati family's test). */
private def alsSemidefinite(x: _MatrixValue): Boolean =
  val big = x.toVector.foldLeft(0.0)((mx, v) => math.max(mx, math.abs(v)))
  big == 0.0 || x.add(_MatrixValue.identity(x.rows).scale(1e-10 * big)).cholesky.isDefined

/** The first `Left`, else every `Right` in order. */
private def alsSequence[A](xs: Vector[Either[AlsFailure, A]]): Either[AlsFailure, Vector[A]] =
  xs.foldLeft[Either[AlsFailure, Vector[A]]](Right(Vector.empty))((acc, x) => acc.flatMap(v => x.map(v :+ _)))

/** The filter run over the record and its innovations' sample autocovariances `Ĉ₀ … Ĉ_lags`,
 *  each `p×p` row-major, concatenated: `Ĉⱼ = Σᵢ eᵢ₊ⱼ·eᵢᵀ / (T' − j)` over the innovations after the burn-in. */
private def alsSampleAutocovariances(a: _MatrixValue, b: _MatrixValue, c: _MatrixValue, d: _MatrixValue,
                                  gain: _MatrixValue, u: _MatrixValue, y: _MatrixValue,
                                  lags: Int, burnIn: Int): Vector[Double] =
  val (n, m, p, t) = (a.rows, b.cols, c.rows, y.cols)
  val used = t - burnIn
  val e    = new Array[Double](used * p)
  val x    = new Array[Double](n)
  val post = new Array[Double](n)
  val ek   = new Array[Double](p)
  var k = 0
  while k < t do
    var i = 0
    while i < p do
      var s = y(i, k)
      var j = 0
      while j < n do { s -= c(i, j) * x(j); j += 1 }
      j = 0
      while j < m do { s -= d(i, j) * u(j, k); j += 1 }
      ek(i) = s
      i += 1
    if k >= burnIn then System.arraycopy(ek, 0, e, (k - burnIn) * p, p)
    i = 0
    while i < n do
      var s = x(i)
      var j = 0
      while j < p do { s += gain(i, j) * ek(j); j += 1 }
      post(i) = s
      i += 1
    i = 0
    while i < n do
      var s = 0.0
      var j = 0
      while j < n do { s += a(i, j) * post(j); j += 1 }
      j = 0
      while j < m do { s += b(i, j) * u(j, k); j += 1 }
      x(i) = s
      i += 1
    k += 1
  // the record is read once, each innovation against the next `lags`: a loop per (lag, r, q) streamed
  // the whole record p²·(lags + 1) times and was bound by memory.  Each sum still runs over ascending i.
  val out = new Array[Double](p * p * (lags + 1))
  var i = 0
  while i < used do
    var lag = 0
    while lag <= lags && i + lag < used do
      val ahead = (i + lag) * p
      val here  = i * p
      val block = lag * p * p
      var r = 0
      while r < p do
        val er = e(ahead + r)
        var q = 0
        while q < p do { out(block + r * p + q) += er * e(here + q); q += 1 }
        r += 1
      lag += 1
    i += 1
  var lag = 0
  while lag <= lags do
    val count = used - lag
    var j = 0
    while j < p * p do { out(lag * p * p + j) /= count; j += 1 }
    lag += 1
  out.toVector

/** The least-squares fit of the model's autocovariance columns to the sample ones, the columns
 *  normalised; non-negative unknowns through `qpSolve`; a full estimate checked semidefinite. */
private def alsFit(cols: Vector[Vector[Double]], bVec: Vector[Double], qBasis: Vector[_MatrixValue],
                rBasis: Vector[_MatrixValue], qs: CovarianceStructure, rs: CovarianceStructure,
                nw: Int, p: Int, lags: Int, used: Int, budget: Double,
                env: Environment): Either[AlsFailure, AlsEstimate] =
  import AlsFailure.*
  val k     = cols.size
  val rows  = bVec.size
  val norms = cols.map(col => math.sqrt(col.map(v => v * v).sum))
  if norms.exists(_ == 0.0) then Left(NotIdentifiable(norms.count(_ > 0.0), k))
  else
    // the normalised matrix, rows x k
    val an = _MatrixValue(rows, k, Array.tabulate(rows * k)(idx => cols(idx % k)(idx / k) / norms(idx % k)))
    // the singular values off the k×k Householder R (F_0301's arrangement): the tall matrix's own SVD
    // passes MaxSvdWork long before the fit costs anything, and its decline once read as rank 0
    val sigmaOf = Dense.householderR(an).svd(env.limits).orElse(an.svd(env.limits)).map(_._2)
    sigmaOf match
      case None if _MatrixValue.svdWork(rows, k) > env.limits(Limit.MaxSvdWork) =>
        Left(TooLarge(_MatrixValue.svdWork(rows, k).toDouble, env.limits(Limit.MaxSvdWork)))
      case None => Left(Undecomposable)
      case Some(sigma) =>
        val rank = numericalRank(sigma, rankTolerance(env))
        if rank < k then Left(NotIdentifiable(rank, k)) else alsSolveFit(an, norms, cols, bVec, qBasis, rBasis, qs, rs,
                                                                          nw, p, lags, used, budget, env)

/** [[alsFit]] once the fit's matrix has full column rank: the QP, the estimate and its checks. */
private def alsSolveFit(an: _MatrixValue, norms: Vector[Double], cols: Vector[Vector[Double]], bVec: Vector[Double],
                        qBasis: Vector[_MatrixValue], rBasis: Vector[_MatrixValue], qs: CovarianceStructure,
                        rs: CovarianceStructure, nw: Int, p: Int, lags: Int, used: Int, budget: Double,
                        env: Environment): Either[AlsFailure, AlsEstimate] =
  import AlsFailure.*
  val k    = cols.size
  val rows = bVec.size
  locally {
      val bt = _MatrixValue(rows, 1, bVec.toArray)
      def nonNegative(s: CovarianceStructure) = s != CovarianceStructure.Full
      val lb = Vector.fill(qBasis.size)(if nonNegative(qs) then 0.0 else Double.NegativeInfinity) ++
               Vector.fill(rBasis.size)(if nonNegative(rs) then 0.0 else Double.NegativeInfinity)
      val ub = Vector.fill(k)(Double.PositiveInfinity)
      // F_0440: the unconstrained fit by QR first, never the normal equations (the conditioning rule); when it
      // keeps every bound it IS the constrained optimum (a convex problem whose minimiser is feasible).  Only a
      // bound it breaks sends the fit to `qpSolve`, which needs `anᵀan` and so squares the condition number there.
      val unconstrained = statistics.leastSquares(an, bt).map(_.toVector).filter(z => z.indices.forall(i => z(i) >= lb(i)))
      def viaQp: Either[AlsFailure, Vector[Double]] =
        val h = an.transpose.multiply(an)
        val f = an.transpose.multiply(bt).scale(-1.0).toVector
        qpSolve(h, f, None, None, lb, ub, Set.empty, env).left.map(Qp(_)).map(_.z)
      unconstrained.fold(viaQp)(Right(_)).flatMap { z =>
        // a bound unknown is non-negative exactly: the QP holds a bound only to its rounding (−10⁻¹⁹ was seen)
        val theta = Vector.tabulate(k)(i => if lb(i) == 0.0 then math.max(0.0, z(i) / norms(i)) else z(i) / norms(i))
        def combine(bs: Vector[_MatrixValue], th: Vector[Double], size: Int): _MatrixValue =
          bs.zip(th).foldLeft(_MatrixValue(size, size, new Array[Double](size * size)))((acc, bt) => acc.add(bt._1.scale(bt._2)))
        def estimateOf(th: Vector[Double]): AlsEstimate =
          val fitted = Vector.tabulate(rows)(row => (0 until k).map(j => cols(j)(row) * th(j)).sum)
          val bNorm  = math.sqrt(bVec.map(v => v * v).sum)
          val resid  = math.sqrt(fitted.zip(bVec).map((x, z) => (x - z) * (x - z)).sum)
          AlsEstimate(combine(qBasis, th.take(qBasis.size), nw), combine(rBasis, th.drop(qBasis.size), p),
                      if bNorm == 0.0 then 0.0 else resid / bNorm, lags, used)
        // the covariance a full structure leaves indefinite, if any
        def indefinite(e: AlsEstimate): Option[(String, _MatrixValue)] =
          if qs == CovarianceStructure.Full && !alsSemidefinite(e.qw) then Some(("Qw", e.qw))
          else if rs == CovarianceStructure.Full && !alsSemidefinite(e.rv) then Some(("Rv", e.rv))
          else None
        val free = estimateOf(theta)
        indefinite(free) match
          case None => Right(free)
          // F_0416: the fit held to the cone, certified, or the decline with the unconstrained estimate
          case Some((which, est)) =>
            alsConstrained(cols, bVec, qBasis.size, qs, rs, nw, p, theta, budget, env).map(estimateOf)
              .filter(indefinite(_).isEmpty).toRight(NotSemidefinite(which, est))
      }
  }

/** The fit with each [[CovarianceStructure.Full]] covariance held positive semidefinite and every other unknown
 *  non-negative (F_0416): the least squares over a product of cones, by an accelerated projected gradient (FISTA,
 *  restarted when the objective rises), certified by the optimality conditions of the convex problem.
 *
 *  A block's coordinates are scaled so that their Euclidean length is the covariance's Frobenius norm times one
 *  scale per block (an off-diagonal entry counted `sqrt 2`): the projection onto the cone is then the symmetric
 *  matrix's, `(Y + |Y|)/2` with `|Y|` from its certified SVD, and a block's scale leaves the cone unchanged.  A
 *  bound unknown is scaled by its column's norm and clipped at zero.  Certified when the gradient's part outside
 *  the dual cone (each block's negative part, the negative bound entries) is within `0.5*10^-p` of the gradient's
 *  length at zero, and each cone's complementarity `|<w, g>|` within that times `|w|`.
 */
private def alsConstrained(cols: Vector[Vector[Double]], bVec: Vector[Double], qSize: Int, qs: CovarianceStructure,
                           rs: CovarianceStructure, nw: Int, p: Int, start: Vector[Double], budget: Double,
                           env: Environment): Option[Vector[Double]] =
  val k    = cols.size
  val rows = bVec.size
  def pairs(size: Int) = (for i <- 0 until size; j <- i until size yield (i, j)).toVector
  // each full covariance's first unknown and size, its unknowns in alsBasis's order
  val blocks = List((qs, 0, nw), (rs, qSize, p)).collect { case (CovarianceStructure.Full, from, size) => (from, size) }
  val inBlock = Array.fill(k)(false)
  val root    = Array.fill(k)(1.0)
  for (from, size) <- blocks; ((i, j), o) <- pairs(size).zipWithIndex do
    inBlock(from + o) = true
    if i != j then root(from + o) = math.sqrt(2.0)
  val norms = cols.map(col => math.sqrt(col.map(v => v * v).sum))
  // theta(i) = w(i) * s(i)
  val s = Array.tabulate(k)(i => if inBlock(i) then 0.0 else 1.0 / norms(i))
  for (from, size) <- blocks do
    val idx   = from until from + pairs(size).size
    val scale = math.sqrt(idx.map(i => math.pow(norms(i) / root(i), 2)).sum / idx.size)
    for i <- idx do s(i) = 1.0 / (scale * root(i))
  val ap = _MatrixValue(rows, k, Array.tabulate(rows * k)(x => cols(x % k)(x / k) * s(x % k)))
  val bt = _MatrixValue(rows, 1, bVec.toArray)
  def gradient(w: Vector[Double]): Vector[Double] =
    ap.transpose.multiply(ap.multiply(_MatrixValue(k, 1, w.toArray)).add(bt.scale(-1.0))).scale(2.0).toVector
  def objective(w: Vector[Double]): Double =
    ap.multiply(_MatrixValue(k, 1, w.toArray)).add(bt.scale(-1.0)).toVector.map(v => v * v).sum
  // a block's coordinates as the symmetric matrix Y (|Y|_F = |w|) and back
  def toMatrix(w: Vector[Double], from: Int, size: Int): _MatrixValue =
    val a = new Array[Double](size * size)
    for ((i, j), o) <- pairs(size).zipWithIndex do
      val v = w(from + o) / root(from + o)
      a(i * size + j) = v
      a(j * size + i) = v
    _MatrixValue(size, size, a)
  def fromMatrix(y: _MatrixValue, size: Int): Vector[Double] =
    pairs(size).map((i, j) => if i == j then y(i, i) else 0.5 * (y(i, j) + y(j, i)) * math.sqrt(2.0))
  // the absolute value |Y| = V diag(sigma) V^T of a symmetric matrix, from its SVD
  def absOf(y: _MatrixValue): Option[_MatrixValue] = y.svd(env.limits).map { (_, sigma, v) =>
    v.multiply(_MatrixValue(sigma.size, sigma.size, Array.tabulate(sigma.size * sigma.size)(x =>
      if x / sigma.size == x % sigma.size then sigma(x / sigma.size) else 0.0))).multiply(v.transpose)
  }
  // the projection onto the cones; None when a decomposition declines
  def project(w: Vector[Double]): Option[Vector[Double]] =
    blocks.foldLeft(Option(Vector.tabulate(k)(i => if inBlock(i) then w(i) else math.max(0.0, w(i))))) {
      case (acc, (from, size)) => acc.flatMap { cur =>
        val y = toMatrix(cur, from, size)
        absOf(y).map(ay => cur.patch(from, fromMatrix(y.add(ay).scale(0.5), size), pairs(size).size))
      }
    }
  val tol = 0.5 * math.pow(10.0, -env.precision)
  def norm(v: Vector[Double]): Double = math.sqrt(v.map(x => x * x).sum)
  val g0 = norm(gradient(Vector.fill(k)(0.0)))
  // the optimality conditions at w; None when a decomposition declines
  def certified(w: Vector[Double]): Option[Boolean] =
    val g  = gradient(w)
    val wn = norm(w)
    val bound = (0 until k).filterNot(inBlock).forall(i => g(i) >= -tol * g0 && math.abs(w(i) * g(i)) <= tol * g0 * wn)
    blocks.foldLeft(Option(bound)) { case (acc, (from, size)) => acc.flatMap { ok =>
      val gm = toMatrix(g, from, size)
      absOf(gm).map { ag =>
        val outside = norm(ag.add(gm.scale(-1.0)).scale(0.5).toVector)
        val comp    = math.abs((from until from + pairs(size).size).map(i => w(i) * g(i)).sum)
        ok && outside <= tol * g0 && comp <= tol * g0 * wn
      }
    }}
  if g0 == 0.0 then Some(Vector.fill(k)(0.0))
  else (for
    sigma <- Dense.householderR(ap).svd(env.limits).orElse(ap.svd(env.limits)).map(_._2)
    w0    <- project(Vector.tabulate(k)(i => start(i) / s(i)))
  yield (2.0 * sigma.max * sigma.max, w0)).flatMap { (lip, w0) =>
    // each step: two products with the k-column matrix, a projection; a check, every tenth step and once at the
    // end: a gradient and each block's decomposition; the set-up: the Householder R and its SVD, the start's
    // projection and objective, the gradient at zero.  All charged to the budget (F_0458).
    val blockWork = blocks.map((_, n) => 2.0 * _MatrixValue.svdWork(n, n)).sum
    val perStep   = 4.0 * rows * k + blockWork
    val perCheck  = 4.0 * rows * k + blockWork
    val setUp     = 2.0 * rows * k * k + _MatrixValue.svdWork(k, k) + 8.0 * rows * k + blockWork
    val steps     = math.max(0.0, (budget - setUp - perCheck) / (perStep + perCheck / 10.0)).toLong
    var w    = w0
    var prev = w0
    var t    = 1.0
    var fw   = objective(w0)
    var answer: Option[Vector[Double]] = None
    var failed = false
    var n = 0L
    while answer.isEmpty && !failed && n < steps do
      if n % 10 == 0 then certified(w) match
        case Some(true)  => answer = Some(w)
        case Some(false) => ()
        case None        => failed = true
      if answer.isEmpty && !failed then
        val tNext = (1.0 + math.sqrt(1.0 + 4.0 * t * t)) / 2.0
        val y     = Vector.tabulate(k)(i => w(i) + (t - 1.0) / tNext * (w(i) - prev(i)))
        val gy    = gradient(y)
        project(Vector.tabulate(k)(i => y(i) - gy(i) / lip)) match
          case None => failed = true
          case Some(next) =>
            val fn = objective(next)
            // a rise restarts the momentum (O'Donoghue and Candes)
            if fn > fw then { prev = next; t = 1.0 } else { prev = w; t = tNext }
            w = next
            fw = fn
      n += 1
    // the last iterate is checked too, rather than declined unseen when the steps run out (F_0458)
    if answer.isEmpty && !failed && certified(w).contains(true) then answer = Some(w)
    answer.map(wv => Vector.tabulate(k)(i => wv(i) * s(i)))
  }
