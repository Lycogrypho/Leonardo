package it.grypho.scala.leonardo
package control

import core.*
import scalar.*
import matrix.{_Matrix, numericalRank, rankTolerance, QMat, qMatMul, qSolve}
import statistics.leastSquares
import spire.math.Rational as Q


/** Why an ARX call declined (F_0052 Decision A: the reason travels as data, and the REPL turns
 *  it into a note). */
enum ArxFailure:
  /** An order is not a whole number in range: `na ≥ 0`, `nb ≥ 1`, `nk ≥ 0`. */
  case InvalidOrders(detail: String)
  /** The operands do not have the shapes the model needs: an output that is not a vector, an
   *  input with no side as long as the output, a `b` that is not `nb×m`. */
  case ShapeMismatch(detail: String)
  /** An operand is not numeric — symbolic, or holding a non-finite sample. */
  case NotNumeric(what: String)
  /** The series gives fewer equations than there are coefficients to fit.
   *  @param samples      the number of output samples
   *  @param equations    the regressor rows they give, `N − max(na, nk + nb − 1)`
   *  @param coefficients the columns, `na + m·nb` */
  case TooShort(samples: Int, equations: Int, coefficients: Int)
  /** The data does not excite the model: the regressor matrix has numerical rank below its
   *  column count, so a least-squares fit would be an artefact of rounding, not of the plant.
   *  @param rank         the numerical rank at the session precision
   *  @param coefficients the column count */
  case NotExcited(rank: Int, coefficients: Int)
  /** The regressor matrix is past the size the library decomposes ([[matrix.MaxMatrixCells]],
   *  or the SVD's own work cap). */
  case TooLarge(rows: Int, cols: Int)
  /** A static gain (`na = 0`, `nk = 0`, `nb = 1`) has no state for [[arx2ss]] to realise. */
  case NoState

import ArxFailure.*


/** An identified ARX model in the **predictor form** (F_0060 Decision A):
 *  `y[k] = Σᵢ aᵢ·y[k−i] + Σⱼ Σₗ bₗⱼ·uⱼ[k−nk−l+1]`.
 *
 *  **The sign of `a` is stated because it cannot be inferred**: MATLAB's `arx`/`idpoly` write
 *  `A(q) = 1 + a₁q⁻¹ + …`, so their `a` is the negative of this one (`a_MATLAB = −a`). The
 *  predictor sign is the one every recurrence and regression in this library already uses.
 *
 *  @param a the `na` autoregressive coefficients, `a₁` first; empty for a finite impulse response
 *  @param b per input `j`, its `nb` coefficients `b₁ⱼ … b_nb,j`, applied from lag `nk` on
 */
final case class ArxModel(a: Vector[Double], b: Vector[Vector[Double]])


/** An identified **MIMO** ARX model (F_0093), in the predictor form
 *  `y[k] = Σᵢ Aᵢ·y[k−i] + Σₗ Bₗ·u[k−nk−l+1]`, the `Aᵢ` coupling the outputs.
 *
 *  A record of its own rather than a widened [[ArxModel]], which is published API. At the
 *  prompt the blocks are **stacked** (F_0093 Decision A): `a` is `(na·p)×p` = `[A₁; A₂; …]` and
 *  `b` is `(nb·p)×m` = `[B₁; B₂; …]`, which at `p = 1` are exactly [[ArxModel]]'s `na×1` and
 *  `nb×m`. The sign of the `Aᵢ` is [[ArxModel]]'s predictor sign.
 *
 *  @param a the `na` autoregressive blocks `A₁ … A_na`, each `p×p`; empty for a finite impulse
 *           response
 *  @param b the `nb` input blocks `B₁ … B_nb`, each `p×m`, applied from lag `nk` on
 */
final case class ArxMimoModel(a: Vector[_MatrixValue], b: Vector[_MatrixValue])


/** The regressor matrix and target of an ARX fit (F_0060; several outputs since F_0093).
 *
 *  For `k = k₀ … N−1` with `k₀ = max(na, nk + nb − 1)`, row `k` is
 *  `[y[k−1]ᵀ … y[k−na]ᵀ, u₁[k−nk] … u₁[k−nk−nb+1], u₂[…] …]` — every output's past lag by lag,
 *  then each input's lags — and the target row is `y[k]ᵀ`. The outputs are `p×N` (a row per
 *  output) or `N×p`, the samples running along the longer side and rows-per-output on a tie, so
 *  a row or a column is one output exactly as before; the inputs are `m×N` (a row per input)
 *  or `N×m`, read by which side matches `N` — `m×N` when both do. It needs only one row; a
 *  short experiment's rows can be stacked with another's before fitting, which is why the
 *  rows-per-coefficient requirement belongs to [[arx]], not here.
 *
 *  @param u  the inputs
 *  @param y  the outputs
 *  @param na the autoregressive order, `≥ 0`
 *  @param nb the number of coefficients per input, `≥ 1`
 *  @param nk the input delay, `≥ 0`; `nk = 0` is direct feedthrough
 *  @return `(X, Y)`, `Y` with a column per output, or the reason they cannot be built
 */
def arxRegressors(u: _MatrixValue, y: _MatrixValue, na: Int, nb: Int, nk: Int): Either[ArxFailure, (_MatrixValue, _MatrixValue)] =
  arxRegressors(u, y, na, nb, nk, Limits.Default)

/** [[arxRegressors]] under `limits` (F_0124): the regressor matrix may have at most
 *  [[core.Limit.MaxMatrixCells]] cells. An overload rather than a defaulted parameter, which
 *  would be a binary break.
 *
 *  @param u      the inputs
 *  @param y      the output
 *  @param na     the autoregressive order, `≥ 0`
 *  @param nb     the number of coefficients per input, `≥ 1`
 *  @param nk     the input delay, `≥ 0`
 *  @param limits the budgets
 *  @return `(X, Y)`, or the reason they cannot be built
 */
def arxRegressors(u: _MatrixValue, y: _MatrixValue, na: Int, nb: Int, nk: Int,
                  limits: Limits): Either[ArxFailure, (_MatrixValue, _MatrixValue)] =
  for
    _  <- checkOrders(na, nb, nk)
    ys  = outputsOf(y)
    us <- inputsOf(u, ys.head.size)
    _  <- Either.cond((ys ++ us).forall(_.forall(_.isFinite)), (), NotNumeric("a sample is not a finite number"))
    xy <- layout(us, ys, na, nb, nk, limits(Limit.MaxMatrixCells))
  yield xy

/** Identifies an ARX model by least squares (F_0060), in the predictor form of [[ArxModel]].
 *
 *  **Declines data that does not excite the model** rather than fitting it: the regressor
 *  matrix must have full numerical rank at the session precision — `svd` and the relative
 *  tolerance `rank` uses (F_0061 Decision B) — before `leastSquares` is asked. QR alone would
 *  return numbers on an unexcited data set, meaningless ones. The fit is QR, never the normal
 *  equations. One output (MISO, Decision C); a model whose outputs are coupled is [[arxMimo]].
 *
 *  @param u   the inputs, `m×N` or `N×m`
 *  @param y   the output, `1×N` or `N×1`
 *  @param na  the autoregressive order
 *  @param nb  the coefficients per input
 *  @param nk  the input delay
 *  @param env the environment, whose precision sets the rank tolerance and whose limits the
 *             regressor size and the SVD's work
 *  @return the model, or the reason it was declined
 */
def arx(u: _MatrixValue, y: _MatrixValue, na: Int, nb: Int, nk: Int, env: Environment): Either[ArxFailure, ArxModel] =
  for
    _     <- Either.cond(y.rows == 1 || y.cols == 1, (), ShapeMismatch(
               s"y must be one output, a 1xN row or an Nx1 column: it is ${y.rows}x${y.cols} (several outputs are arxMimo)"))
    model <- arxMimo(u, y, na, nb, nk, env)
  yield ArxModel(model.a.map(_(0, 0)), Vector.tabulate(model.b.headOption.fold(0)(_.cols))(j => model.b.map(_(0, j))))

/** Identifies a **MIMO** ARX model by least squares (F_0093), the outputs coupled through
 *  `p×p` blocks `Aᵢ` (see [[ArxMimoModel]]).
 *
 *  Every output is regressed on the **same** regressor matrix — the stacked past of every output
 *  and the inputs ([[arxRegressors]]) — so the excitation test runs once and the fit is one QR
 *  solve per output column. Declines exactly as [[arx]] does; at `p = 1` it *is* [[arx]].
 *
 *  @param u   the inputs, `m×N` or `N×m`
 *  @param y   the outputs, `p×N` or `N×p`
 *  @param na  the autoregressive order
 *  @param nb  the coefficients per input
 *  @param nk  the input delay
 *  @param env the environment, whose precision sets the rank tolerance and whose limits the
 *             regressor size and the SVD's work
 *  @return the model, or the reason it was declined
 */
def arxMimo(u: _MatrixValue, y: _MatrixValue, na: Int, nb: Int, nk: Int, env: Environment): Either[ArxFailure, ArxMimoModel] =
  for
    xy     <- arxRegressors(u, y, na, nb, nk, env.limits)
    (x, t)  = xy
    // Building the regressors needs one row; fitting them needs one per coefficient.
    _      <- Either.cond(x.rows >= x.cols, (), TooShort(x.rows + math.max(na, nk + nb - 1), x.rows, x.cols))
    _      <- excited(x, env)
    thetas <- sequence(Vector.tabulate(t.cols)(r => leastSquares(x, _MatrixValue(t.rows, 1, Array.tabulate(t.rows)(t(_, r))))))
                .toRight(NotExcited(x.cols - 1, x.cols))
  yield
    val p = t.cols
    val m = (x.cols - p * na) / nb
    // theta(r)(c): output r's coefficient on regressor column c.
    val theta = thetas.map(_.toVector)
    ArxMimoModel(
      Vector.tabulate(na)(i => _MatrixValue(p, p, Array.tabulate(p * p)(idx => theta(idx / p)(i * p + idx % p)))),
      Vector.tabulate(nb)(l => _MatrixValue(p, m, Array.tabulate(p * m)(idx => theta(idx / m)(p * na + (idx % m) * nb + l)))))

/** The discrete transfer functions of an ARX model, one per input (F_0060).
 *
 *  `Gⱼ(z) = Bⱼ(z)/A(z)` written in positive powers of `z`: with `n = max(na, nk + nb − 1)`,
 *  `A(z) = zⁿ − Σ aᵢ·zⁿ⁻ⁱ` and `Bⱼ(z) = Σ bₗⱼ·zⁿ⁻ⁿᵏ⁻ˡ⁺¹`, folded to lowest terms by the
 *  same `normaliseTf` [[feedback]] uses — so its poles are what [[poles]] reports. **The delay
 *  is an argument** (Decision B), visible where it acts, so `b` holds exactly what was estimated.
 *
 *  @param a  the autoregressive coefficients, predictor sign; empty for none
 *  @param b  per input, its `nb` coefficients
 *  @param nk the input delay
 *  @param z  the discrete frequency variable to write the result in
 *  @return one rational in `z` per input, or the reason the model is malformed
 */
def arx2tf(a: Vector[Double], b: Vector[Vector[Double]], nk: Int, z: _Variable): Either[ArxFailure, Vector[_Expression]] =
  arx2tf(a, b, nk, z, Limits.Default)

/** [[arx2tf]] under `limits` (F_0512): the order `max(na, nk + nb − 1)` is held to
 *  [[core.Limit.MaxArxModelOrder]].  An overload rather than a defaulted parameter, which would be a binary break.
 *
 *  @param a      the autoregressive coefficients, predictor sign; empty for none
 *  @param b      per input, its `nb` coefficients
 *  @param nk     the input delay
 *  @param z      the discrete frequency variable to write the result in
 *  @param limits the budgets
 *  @return one rational in `z` per input, or the reason the model is malformed or too large
 */
def arx2tf(a: Vector[Double], b: Vector[Vector[Double]], nk: Int, z: _Variable,
           limits: Limits): Either[ArxFailure, Vector[_Expression]] =
  realisedModel(a, b, nk, limits).flatMap { nb =>
    val n   = math.max(a.size, nk + nb - 1)
    val den = Vector.tabulate(n + 1)(p => if p == n then 1.0 else coeff(a, n - p).fold(0.0)(-_))
    arxTraverse(b)(bj => arxTf(Vector.tabulate(n + 1)(p => coeff(bj, n - nk - p + 1).getOrElse(0.0)), den, z))
  }

/** A state-space realisation `[A, B, C, D]` of an ARX model (F_0060), discrete-time.
 *
 *  The **observer canonical form** of [[arx2tf]]'s common denominator: with
 *  `n = max(na, nk + nb − 1)` states, `A` carries `a₁ … aₙ` down its first column and ones on
 *  its superdiagonal, `C = [1, 0, …, 0]`, `D` the direct feedthrough (`b₁ⱼ` when `nk = 0`, else
 *  `0`), and `B` the numerator less that feedthrough times the denominator. From rest, its
 *  recursion `x[k+1] = A·x[k] + B·u[k]`, `y[k] = C·x[k] + D·u[k]` reproduces the ARX output
 *  sample for sample — which is the test, rather than a transcribed matrix.
 *
 *  @param a  the autoregressive coefficients, predictor sign; empty for none
 *  @param b  per input, its `nb` coefficients
 *  @param nk the input delay
 *  @return `(A, B, C, D)`, or the reason — [[ArxFailure.NoState]] for a static gain
 */
def arx2ss(a: Vector[Double], b: Vector[Vector[Double]], nk: Int): Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  arx2ss(a, b, nk, Limits.Default)

/** [[arx2ss]] under `limits` (F_0512): at most [[core.Limit.MaxArxModelOrder]] states.  An overload rather than a
 *  defaulted parameter, which would be a binary break.
 *
 *  @param a      the autoregressive coefficients, predictor sign; empty for none
 *  @param b      per input, its `nb` coefficients
 *  @param nk     the input delay
 *  @param limits the budgets
 *  @return `(A, B, C, D)`, or the reason — [[ArxFailure.NoState]] for a static gain
 */
def arx2ss(a: Vector[Double], b: Vector[Vector[Double]], nk: Int,
           limits: Limits): Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  realisedModel(a, b, nk, limits).flatMap { nb =>
    val n = math.max(a.size, nk + nb - 1)
    val m = b.size
    if n == 0 then Left(NoState)
    else
      // The numerator of input j as coefficients of z^(n - k), k = 0 .. n.
      def num(j: Int, k: Int): Double = coeff(b(j), k - nk + 1).getOrElse(0.0)
      def ai(i: Int): Double          = coeff(a, i).getOrElse(0.0)    // a_i, 0 past na
      val am = _MatrixValue(n, n, Array.tabulate(n * n) { idx =>
        val (r, c) = (idx / n, idx % n)
        if c == 0 then ai(r + 1) else if c == r + 1 then 1.0 else 0.0
      })
      // The denominator is z^n - sum a_i z^(n-i), so the strictly proper part's numerator is
      // num(k) + a_k * num(0): the feedthrough num(0) taken out.
      val bm = _MatrixValue(n, m, Array.tabulate(n * m)(idx => num(idx % m, idx / m + 1) + ai(idx / m + 1) * num(idx % m, 0)))
      val cm = _MatrixValue(1, n, Array.tabulate(n)(i => if i == 0 then 1.0 else 0.0))
      val dm = _MatrixValue(1, m, Array.tabulate(m)(num(_, 0)))
      Right((am, bm, cm, dm))
  }

/** The `p×m` discrete transfer matrix of a MIMO ARX model (F_0093), `G(z) = A(z)⁻¹B(z)`.
 *
 *  With `n = max(na, nk + nb − 1)`, `A(z) = zⁿI − Σ Aᵢzⁿ⁻ⁱ` and `B(z) = Σ Bₗzⁿ⁻ⁿᵏ⁻ˡ⁺¹`, so
 *  `G = adj(A)·B / det(A)`, the determinant and adjugate by cofactor expansion over coefficient
 *  vectors and every entry folded to lowest terms by `normaliseTf` — a common factor of
 *  `det(A)` that an entry does not carry cancels there. The cofactor expansion is held to
 *  [[core.Limit.MaxSymbolicDim]] outputs, the rule the symbolic determinant follows; past it
 *  the model is still realised by [[arx2ss]].
 *
 *  @param model the identified model
 *  @param nk    the input delay
 *  @param z     the discrete frequency variable to write the result in
 *  @return the transfer matrix as `p` rows of `m` rationals, or the reason it is malformed
 */
def arx2tf(model: ArxMimoModel, nk: Int, z: _Variable): Either[ArxFailure, Vector[Vector[_Expression]]] =
  arx2tf(model, nk, z, Limits.Default)

/** [[arx2tf]] under `limits` (F_0124): at most [[core.Limit.MaxSymbolicDim]] outputs. An overload
 *  rather than a defaulted parameter, which would be a binary break.
 *
 *  @param model  the identified model
 *  @param nk     the input delay
 *  @param z      the discrete frequency variable
 *  @param limits the budgets
 *  @return the transfer matrix as `p` rows of `m` rationals, or the reason it is malformed
 */
def arx2tf(model: ArxMimoModel, nk: Int, z: _Variable, limits: Limits): Either[ArxFailure, Vector[Vector[_Expression]]] =
  realisedMimo(model, nk, limits).flatMap { (p, m, nb) =>
    val maxP = limits(Limit.MaxSymbolicDim)
    if p > maxP then Left(ShapeMismatch(
      s"arx2tf writes the transfer matrix for at most $maxP outputs, by cofactor expansion: this model has $p (arx2ss realises it)"))
    // det A(z) has degree p·n exactly (its leading coefficient is det I), a term per power: past MaxExpressionDepth
    // it is refused before the cofactor expansion is paid for (F_0512)
    else if p.toLong * math.max(model.a.size, nk + nb - 1) + 1 > MaxExpressionDepth then Left(arxTooDeep)
    else
      val n = math.max(model.a.size, nk + nb - 1)
      // A(z) and B(z) as matrices of coefficient vectors, ascending powers of z.
      val am = Vector.tabulate(p, p) { (r, s) =>
        Vector.tabulate(n + 1)(q => (if q == n && r == s then 1.0 else 0.0) - mimoA(model, n - q).fold(0.0)(_(r, s)))
      }
      val bm = Vector.tabulate(p, m)((r, j) => Vector.tabulate(n + 1)(q => mimoN(model, nk, n - q).fold(0.0)(_(r, j))))
      val det = polyDet(am)
      // adj(A)(r, k) = (-1)^(r + k) det(A without row k and column r).
      val adj = Vector.tabulate(p, p)((r, k) => polyScale(polyDet(minor(am, k, r)), if (r + k) % 2 == 0 then 1.0 else -1.0))
      arxTraverse(Vector.range(0, p))(r => arxTraverse(Vector.range(0, m)) { j =>
        arxTf((0 until p).map(k => polyMul(adj(r)(k), bm(k)(j))).foldLeft(Vector(0.0))(polySum), det, z)
      })
  }

/** One transfer function `num/den` in lowest terms, or the refusal of one deeper than [[core.MaxExpressionDepth]]
 *  (F_0512): a polynomial is a `Sum` spine one level per term, which any recursive walk would follow off the stack.
 *  Checked before [[normaliseTf]] walks the fraction, and on what it answers. */
private def arxTf(num: Vector[Double], den: Vector[Double], z: _Variable): Either[ArxFailure, _Expression] =
  val ratio = Ratio(polyToExpr(num, z), polyToExpr(den, z))
  if tooDeep(ratio) then Left(arxTooDeep)
  else Some(normaliseTf(ratio, z)).filterNot(tooDeep).toRight(arxTooDeep)

private def arxTooDeep: ArxFailure =
  InvalidOrders(s"the transfer function would be deeper than $MaxExpressionDepth levels, one per term: arx2ss realises the model")

/** `f` over `as`, or the first refusal. */
private def arxTraverse[A, B](as: Vector[A])(f: A => Either[ArxFailure, B]): Either[ArxFailure, Vector[B]] =
  as.foldLeft[Either[ArxFailure, Vector[B]]](Right(Vector.empty))((acc, a) => acc.flatMap(bs => f(a).map(bs :+ _)))

/** A state-space realisation `[A, B, C, D]` of a MIMO ARX model (F_0093), discrete-time.
 *
 *  The **block observer form** (the owner's decision): with `n = max(na, nk + nb − 1)` block
 *  states of `p` each, `A` carries `A₁ … Aₙ` down its first block column and identities on its
 *  block superdiagonal, `C = [I, 0, …, 0]`, `D` the feedthrough `N₀` (`B₁` when `nk = 0`, else
 *  `0`), and block `k` of `B` is `Nₖ + Aₖ·N₀`, `Nₖ` the input block at lag `k`. **Not minimal**:
 *  `p·n` states where the McMillan degree may be lower — exact and simple, a correct non-minimal
 *  model simulates identically, and `controllable` / `observable` show what is redundant. At
 *  `p = 1` it is [[arx2ss]]'s observer canonical form.
 *
 *  @param model the identified model
 *  @param nk    the input delay
 *  @return `(A, B, C, D)`, or the reason — [[ArxFailure.NoState]] for a static gain
 */
def arx2ss(model: ArxMimoModel, nk: Int): Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  arx2ss(model, nk, Limits.Default)

/** [[arx2ss]] for a MIMO model under `limits` (F_0512): at most [[core.Limit.MaxArxModelOrder]] states, `p` per
 *  step of the order.  An overload rather than a defaulted parameter, which would be a binary break.
 *
 *  @param model  the identified model
 *  @param nk     the input delay
 *  @param limits the budgets
 *  @return `(A, B, C, D)`, or the reason — [[ArxFailure.NoState]] for a static gain
 */
def arx2ss(model: ArxMimoModel, nk: Int,
           limits: Limits): Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  realisedMimo(model, nk, limits).flatMap { (p, m, nb) =>
    val n = math.max(model.a.size, nk + nb - 1)
    if n == 0 then Left(NoState)
    else
      val ns   = p * n
      val zero = _MatrixValue(p, m, Array.fill(p * m)(0.0))
      val n0   = mimoN(model, nk, 0).getOrElse(zero)
      val am = _MatrixValue(ns, ns, Array.tabulate(ns * ns) { idx =>
        val (r, c) = (idx / ns, idx % ns)
        if c < p then mimoA(model, r / p + 1).fold(0.0)(_(r % p, c))
        else if c / p == r / p + 1 && c % p == r % p then 1.0
        else 0.0
      })
      // Block k (0-based) of B is N_(k+1) + A_(k+1)·N_0: the feedthrough taken out of the numerator.
      val blocks = Vector.tabulate(n) { k =>
        val nk1 = mimoN(model, nk, k + 1).getOrElse(zero)
        mimoA(model, k + 1).fold(nk1)(ak => nk1.add(ak.multiply(n0)))
      }
      val bm = _MatrixValue(ns, m, Array.tabulate(ns * m)(idx => blocks((idx / m) / p)((idx / m) % p, idx % m)))
      val cm = _MatrixValue(p, ns, Array.tabulate(p * ns)(idx => if idx % ns == idx / ns then 1.0 else 0.0))
      Right((am, bm, cm, n0))
  }

/** The non-minimal state-space (NMSS) realisation of a MIMO ARX model (F_0306, AIACE L_0009), whose
 *  state is **measured**: `x(k) = [y(k), y(k−1), …, y(k−nᵧ+1), u(k−1), …, u(k−nᵤ)]` with
 *  `nᵧ = max(na, 1)` and `nᵤ = nk + nb − 2`, exactly the past the recursion reads (Wang and Young's
 *  count; an older input never enters it).  `C` reads `y(k)` off the state and `D = 0`, so a controller
 *  on this model needs no observer.  **`nk = 0` declines**: `y(k+1)` would then depend on `u(k+1)`, which
 *  no state at time `k` can hold.
 *
 *  @param model the identified model
 *  @param nk    the input delay, `≥ 1`
 *  @return `(A, B, C, D)`, `p·nᵧ + m·nᵤ` states, or the reason
 */
def arx2nmss(model: ArxMimoModel, nk: Int): Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  arx2nmss(model, nk, Limits.Default)

/** [[arx2nmss]] under `limits` (F_0512): at most [[core.Limit.MaxArxModelOrder]] states.  An overload rather than
 *  a defaulted parameter, which would be a binary break.
 *
 *  @param model  the identified model
 *  @param nk     the input delay, `≥ 1`
 *  @param limits the budgets
 *  @return `(A, B, C, D)`, `p·nᵧ + m·nᵤ` states, or the reason
 */
def arx2nmss(model: ArxMimoModel, nk: Int,
             limits: Limits): Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  nmssCore(model, nk, incremental = false, limits).map { core =>
    val ns = core.a.rows
    val cm = _MatrixValue(core.p, ns, Array.tabulate(core.p * ns)(idx => if idx % ns == idx / ns then 1.0 else 0.0))
    (core.a, core.b, cm, _MatrixValue(core.p, core.m, new Array[Double](core.p * core.m)))
  }

/** The incremental NMSS realisation (F_0306): the input is `Δu(k)` and the state
 *  `[Δy(k), …, Δy(k−nᵧ+1), Δu(k−1), …, Δu(k−nᵤ), y(k)]` — Wang and Young's incremental form with the
 *  output appended, so `y(k+1) = y(k) + Δy(k+1)` is a row of the model and `C` reads `y(k)` directly.
 *  Stated because the literature carries several incremental forms; this one has an integrator on
 *  every output, which is what makes a controller on it offset-free.  `nk = 0` declines as in
 *  [[arx2nmss]].
 *
 *  @param model the identified model
 *  @param nk    the input delay, `≥ 1`
 *  @return `(A, B, C, D)`, `p·nᵧ + m·nᵤ + p` states, or the reason
 */
def arx2nmssIncremental(model: ArxMimoModel, nk: Int)
    : Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  arx2nmssIncremental(model, nk, Limits.Default)

/** [[arx2nmssIncremental]] under `limits` (F_0512): at most [[core.Limit.MaxArxModelOrder]] states.  An overload
 *  rather than a defaulted parameter, which would be a binary break.
 *
 *  @param model  the identified model
 *  @param nk     the input delay, `≥ 1`
 *  @param limits the budgets
 *  @return `(A, B, C, D)`, `p·nᵧ + m·nᵤ + p` states, or the reason
 */
def arx2nmssIncremental(model: ArxMimoModel, nk: Int, limits: Limits)
    : Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
  nmssCore(model, nk, incremental = true, limits).map { core =>
    val (nd, p, m) = (core.a.rows, core.p, core.m)
    val ns = nd + p
    // the last block row is the first one plus y(k): y(k+1) = y(k) + Δy(k+1)
    val am = _MatrixValue(ns, ns, Array.tabulate(ns * ns) { idx =>
      val (r, c) = (idx / ns, idx % ns)
      if r < nd then (if c < nd then core.a(r, c) else 0.0)
      else if c < nd then core.a(r - nd, c)
      else if c - nd == r - nd then 1.0
      else 0.0
    })
    val bm = _MatrixValue(ns, m, Array.tabulate(ns * m)(idx =>
      val r = idx / m
      if r < nd then core.b(r, idx % m) else core.b(r - nd, idx % m)))
    val cm = _MatrixValue(p, ns, Array.tabulate(p * ns)(idx => if idx % ns == nd + idx / ns then 1.0 else 0.0))
    (am, bm, cm, _MatrixValue(p, m, new Array[Double](p * m)))
  }

/** The NMSS state matrix and input matrix over the measured past, before the output is chosen. */
private final case class NmssCore(a: _MatrixValue, b: _MatrixValue, p: Int, m: Int)

private def nmssCore(model: ArxMimoModel, nk: Int, incremental: Boolean, limits: Limits): Either[ArxFailure, NmssCore] =
  checkMimo(model, nk).flatMap { (p, m, nb) =>
    val (ny, nu) = (math.max(model.a.size, 1), nk + nb - 2)
    // counted in Long before any Int product (F_0512): the incremental form appends y(k), p more states
    val states   = p.toLong * ny + m.toLong * nu + (if incremental then p else 0)
    if nk < 1 then Left(InvalidOrders("nk must be >= 1 for an NMSS realisation: with nk = 0, y(k+1) depends on u(k+1)"))
    else if states > limits(Limit.MaxArxModelOrder) then Left(arxOrderPast(states, limits))
    else
      val ns = p * ny + m * nu
      val uAt = p * ny                       // the first u block's column
      val am = new Array[Double](ns * ns)
      // y(k+1) = Σ Aᵢ y(k+1−i) + Σ N_lag u(k+1−lag): u(k−1−j) has lag j + 2
      for i <- 0 until ny; mi <- mimoA(model, i + 1); r <- 0 until p; c <- 0 until p do am(r * ns + i * p + c) = mi(r, c)
      for j <- 0 until nu; nj <- mimoN(model, nk, j + 2); r <- 0 until p; c <- 0 until m do am(r * ns + uAt + j * m + c) = nj(r, c)
      // shifts: y(k−i) <- y(k−i+1), u(k−1−j) <- u(k−j)
      for i <- 1 until ny; r <- 0 until p do am((i * p + r) * ns + (i - 1) * p + r) = 1.0
      for j <- 1 until nu; r <- 0 until m do am((uAt + j * m + r) * ns + uAt + (j - 1) * m + r) = 1.0
      val bm = new Array[Double](ns * m)
      for n1 <- mimoN(model, nk, 1); r <- 0 until p; c <- 0 until m do bm(r * m + c) = n1(r, c)
      if nu > 0 then for r <- 0 until m do bm((uAt + r) * m + r) = 1.0
      Right(NmssCore(_MatrixValue(ns, ns, am), _MatrixValue(ns, m, bm), p, m))
  }

/** `Aᵢ` for `i` in `1 .. na`, else `None` (a zero block). */
private def mimoA(model: ArxMimoModel, i: Int): Option[_MatrixValue] =
  Option.when(i >= 1 && i <= model.a.size)(model.a(i - 1))

/** The input block at lag `k`: `Bₗ` with `l = k − nk + 1` in `1 .. nb`, else `None`. */
private def mimoN(model: ArxMimoModel, nk: Int, k: Int): Option[_MatrixValue] =
  val l = k - nk + 1
  Option.when(l >= 1 && l <= model.b.size)(model.b(l - 1))

/** A MIMO model's shape: `nb ≥ 1` input blocks all `p×m`, autoregressive blocks all `p×p`,
 *  `nk ≥ 0`, every entry finite.
 *  @return `(p, m, nb)` */
private def checkMimo(model: ArxMimoModel, nk: Int): Either[ArxFailure, (Int, Int, Int)] =
  val (p, m) = model.b.headOption.fold((0, 0))(b => (b.rows, b.cols))
  for
    _ <- Either.cond(model.b.nonEmpty && model.b.forall(b => b.rows == p && b.cols == m), (),
           ShapeMismatch("b must hold nb >= 1 blocks of the same p x m shape"))
    _ <- Either.cond(model.a.forall(a => a.rows == p && a.cols == p), (),
           ShapeMismatch(s"every autoregressive block must be p x p, $p x $p for this b"))
    _ <- checkOrders(model.a.size, model.b.size, nk)
    _ <- Either.cond((model.a ++ model.b).forall(_.toVector.forall(_.isFinite)), (),
           NotNumeric("a coefficient is not a finite number"))
  yield (p, m, model.b.size)

/** The determinant of a square matrix of polynomials, by cofactor expansion along the first row.
 *  Untrimmed sums: `polyAdd`'s absolute trim would erase a genuinely small coefficient (F_0119),
 *  and `normaliseTf` trims by magnitude afterwards. */
private def polyDet(m: Vector[Vector[Vector[Double]]]): Vector[Double] =
  if m.isEmpty then Vector(1.0)     // the 0x0 minor of a 1x1 matrix: adj = [1]
  else if m.size == 1 then m(0)(0)
  else m.indices.foldLeft(Vector(0.0)) { (acc, c) =>
    val term = polyMul(m(0)(c), polyDet(minor(m, 0, c)))
    polySum(acc, if c % 2 == 0 then term else polyScale(term, -1.0))
  }

/** `m` without row `r` and column `c`. */
private def minor[A](m: Vector[Vector[A]], r: Int, c: Int): Vector[Vector[A]] =
  m.patch(r, Nil, 1).map(_.patch(c, Nil, 1))

/** The untrimmed sum of two coefficient vectors. */
private def polySum(a: Vector[Double], b: Vector[Double]): Vector[Double] =
  Vector.tabulate(math.max(a.size, b.size))(i => a.lift(i).getOrElse(0.0) + b.lift(i).getOrElse(0.0))

private def polyScale(a: Vector[Double], k: Double): Vector[Double] = a.map(_ * k)

/** The 1-based coefficient `xs(i)`, or `None` outside `1 .. xs.size`. */
private def coeff(xs: Vector[Double], i: Int): Option[Double] =
  Option.when(i >= 1 && i <= xs.size)(xs(i - 1))

private def checkOrders(na: Int, nb: Int, nk: Int): Either[ArxFailure, Unit] =
  if na < 0 then Left(InvalidOrders(s"na must be a whole number >= 0, got $na"))
  else if nb < 1 then Left(InvalidOrders(s"nb must be a whole number >= 1, got $nb"))
  else if nk < 0 then Left(InvalidOrders(s"nk must be a whole number >= 0, got $nk"))
  // F_0512: every site counts the order max(na, nk + nb − 1) in Int, and one past it (n + 1 coefficients)
  else if math.max(na.toLong, nk.toLong + nb - 1) >= Int.MaxValue then
    Left(InvalidOrders(s"the order max(na, nk + nb - 1) = ${math.max(na.toLong, nk.toLong + nb - 1)} is too large"))
  else Right(())

/** The refusal of a realisation with `states` states, past [[core.Limit.MaxArxModelOrder]] (F_0512). */
private def arxOrderPast(states: Long, limits: Limits): ArxFailure =
  InvalidOrders(s"the realisation would have $states states, past the cap of ${limits(Limit.MaxArxModelOrder)}")

/** [[checkModel]], then the realisation's `max(na, nk + nb − 1)` states against [[core.Limit.MaxArxModelOrder]].
 *  @return `nb` */
private def realisedModel(a: Vector[Double], b: Vector[Vector[Double]], nk: Int, limits: Limits): Either[ArxFailure, Int] =
  checkModel(a, b, nk).flatMap { nb =>
    val states = math.max(a.size.toLong, nk.toLong + nb - 1)
    Either.cond(states <= limits(Limit.MaxArxModelOrder), nb, arxOrderPast(states, limits))
  }

/** [[checkMimo]], then the realisation's `p·max(na, nk + nb − 1)` states against [[core.Limit.MaxArxModelOrder]].
 *  @return `(p, m, nb)` */
private def realisedMimo(model: ArxMimoModel, nk: Int, limits: Limits): Either[ArxFailure, (Int, Int, Int)] =
  checkMimo(model, nk).flatMap { (p, m, nb) =>
    val states = p.toLong * math.max(model.a.size.toLong, nk.toLong + nb - 1)
    Either.cond(states <= limits(Limit.MaxArxModelOrder), (p, m, nb), arxOrderPast(states, limits))
  }

/** A model's shape: every input with the same `nb ≥ 1` coefficients, `nk ≥ 0`, all finite.
 *  @return `nb` */
private def checkModel(a: Vector[Double], b: Vector[Vector[Double]], nk: Int): Either[ArxFailure, Int] =
  val nb = b.headOption.fold(0)(_.size)
  for
    _ <- Either.cond(b.nonEmpty && nb >= 1 && b.forall(_.sizeIs == nb), (),
           ShapeMismatch("b must hold the same nb >= 1 coefficients for every input"))
    _ <- checkOrders(a.size, nb, nk)
    _ <- Either.cond((a +: b).forall(_.forall(_.isFinite)), (), NotNumeric("a coefficient is not a finite number"))
  yield nb

/** The outputs as one series each, the samples along the longer side, rows-per-output on a tie
 *  (F_0093): a row or a column is one output, as it always was. */
private def outputsOf(y: _MatrixValue): Vector[Vector[Double]] =
  if y.cols >= y.rows then Vector.tabulate(y.rows)(i => Vector.tabulate(y.cols)(y(i, _)))
  else Vector.tabulate(y.cols)(j => Vector.tabulate(y.rows)(y(_, j)))

/** The inputs as one series each: rows when a row is as long as the output, else columns. */
private def inputsOf(u: _MatrixValue, n: Int): Either[ArxFailure, Vector[Vector[Double]]] =
  if u.cols == n then Right(Vector.tabulate(u.rows)(i => Vector.tabulate(n)(u(i, _))))
  else if u.rows == n then Right(Vector.tabulate(u.cols)(j => Vector.tabulate(n)(u(_, j))))
  else Left(ShapeMismatch(s"u has no side as long as y's $n samples: it is ${u.rows}x${u.cols}"))

/** The regressor rows, after the length and size checks: every output's past lag by lag, then
 *  each input's lags, so at one output the columns are F_0060's. */
private def layout(us: Vector[Vector[Double]], ys: Vector[Vector[Double]], na: Int, nb: Int, nk: Int, maxCells: Long)
    : Either[ArxFailure, (_MatrixValue, _MatrixValue)] =
  val p    = ys.size
  val n    = ys.head.size
  val k0   = math.max(na.toLong, nk.toLong + nb - 1)
  val past = p.toLong * na
  val cols = past + us.size.toLong * nb
  val rows = n - k0
  if rows < 1 then Left(TooShort(n, 0, math.min(cols, Int.MaxValue.toLong).toInt))
  else if rows * cols > maxCells then Left(TooLarge(rows.toInt, cols.toInt))
  else
    val (r, c, start, pa) = (rows.toInt, cols.toInt, k0.toInt, past.toInt)
    val x = _MatrixValue(r, c, Array.tabulate(r * c) { idx =>
      val (k, col) = (start + idx / c, idx % c)
      if col < pa then ys(col % p)(k - 1 - col / p)
      else
        val q = col - pa
        us(q / nb)(k - nk - q % nb)
    })
    Right((x, _MatrixValue(r, p, Array.tabulate(r * p)(idx => ys(idx % p)(start + idx / p)))))

/** Full numerical column rank at the session precision, or the reason the data does not have it.
 *
 *  **The singular values are read off the triangular factor `R` of a Householder QR** (F_0301):
 *  they are `X`'s to its backward error, a rounding of `‖X‖` far below the rank tolerance, and `R`
 *  is `c×c`, where Jacobi on the tall `X` itself took 0.13–0.44 s at 1983×16 on the JVM and over a
 *  second on Node.  Householder rather than `qrDecompose`, whose Gram–Schmidt declines a
 *  rank-deficient matrix — the very case a decline must report the rank of.  An `R` whose SVD does
 *  not answer takes the SVD of `X`. */
private def excited(x: _MatrixValue, env: Environment): Either[ArxFailure, Unit] =
  Dense.householderR(x).svd(env.limits) match
    case Some((_, sigma, _)) =>
      val rk = numericalRank(sigma, rankTolerance(env))
      Either.cond(rk == x.cols, (), NotExcited(rk, x.cols))
    case None => excitedBySvd(x, env)

/** [[excited]] by the SVD of `X` itself, the reported rank's source. */
private def excitedBySvd(x: _MatrixValue, env: Environment): Either[ArxFailure, Unit] =
  x.svd(env.limits) match
    case Some((_, sigma, _)) =>
      val r = numericalRank(sigma, rankTolerance(env))
      Either.cond(r == x.cols, (), NotExcited(r, x.cols))
    case None if _MatrixValue.svdWork(x.rows, x.cols) > env.limits(Limit.MaxSvdWork) => Left(TooLarge(x.rows, x.cols))
    case None => Left(NotNumeric("the regressor matrix could not be decomposed"))


// --- the nodes ---

/** A matrix operand of an ARX node, evaluated; an exact matrix demotes (the `svd` precedent). */
private def arxMatrix(e: _Expression, what: String, env: Environment): Either[ArxFailure, _MatrixValue] =
  _MatrixValue.ofEvaluated(e.eval(env)).toRight(NotNumeric(s"$what is not a numeric matrix"))

/** A whole-number order of an ARX node, at least `min`. */
private def arxOrder(e: _Expression, name: String, min: Int, env: Environment): Either[ArxFailure, Int] =
  e.eval(env) match
    case Right(_Number(d)) if d == math.floor(d) && d >= min && d <= Int.MaxValue => Right(d.toInt)
    case Right(_Number(d)) => Left(InvalidOrders(s"$name must be a whole number >= $min, got ${_Number.render(d)}"))
    case _                 => Left(NotNumeric(s"$name is not a number"))

/** The `(u, y, na, nb, nk)` operands of `arx` and `arxRegressors`. */
private def arxOperands(u: _Expression, y: _Expression, na: _Expression, nb: _Expression, nk: _Expression,
                        env: Environment): Either[ArxFailure, (_MatrixValue, _MatrixValue, Int, Int, Int)] =
  for
    um <- arxMatrix(u, "u", env)
    ym <- arxMatrix(y, "y", env)
    a  <- arxOrder(na, "na", 0, env)
    b  <- arxOrder(nb, "nb", 1, env)
    k  <- arxOrder(nk, "nk", 0, env)
  yield (um, ym, a, b, k)

/** The `(a, b, nk)` operands of the converters: `a` a vector of coefficients or `0` for none (the
 *  absent-group convention of `qp`/`kkt`), `b` the `nb×m` matrix [[_Arx]] returns — read
 *  strictly, since a `1×2` `b` is one coefficient for two inputs, not two for one. */
private def modelOperands(a: _Expression, b: _Expression, nk: _Expression, env: Environment)
    : Either[ArxFailure, (Vector[Double], Vector[Vector[Double]], Int)] =
  val av = a.eval(env) match
    case Right(_Number(0.0)) => Right(Vector.empty[Double])
    case other => _MatrixValue.ofEvaluated(other) match
      case Some(m) if m.rows == 1 || m.cols == 1 => Right(m.toVector)
      case Some(m) => Left(ShapeMismatch(
        s"a is ${m.rows}x${m.cols}, the stacked p x p blocks of a model with several outputs, not one output's coefficients"))
      case None    => Left(NotNumeric("a is not a vector of coefficients, or 0 for none"))
  for
    as <- av
    bm <- arxMatrix(b, "b (the nb x m matrix arx returns)", env)
    k  <- arxOrder(nk, "nk", 0, env)
  yield (as, Vector.tabulate(bm.cols)(j => Vector.tabulate(bm.rows)(bm(_, j))), k)

/** `arx` over the rationals (F_0498): one output and every sample exact.  The coefficients solve the normal equations
 *  `XᵀX·θ = Xᵀy` exactly -- the conditioning rule that prefers QR is about rounding, which exact arithmetic has none
 *  of -- so noise-free data gives back the model that made it.  The regressors are [[layout]]'s at one output: the
 *  past outputs lag by lag, then each input's lags; the inputs are rows when a row is as long as the output, else
 *  columns.  Charged for its products, `r·c² + c³` for `r` equations in `c` coefficients, against
 *  [[core.Limit.MaxExactMatrixWork]].
 *  @return `a` (the `na×1` column, or `0` for none) and `b` (`nb×m`) as exact matrices, or `None` -- data not exact,
 *          several outputs, a shape, order or length the `Double` route refuses, a singular `XᵀX`, the work past its
 *          cap -- for the `Double` route, which words any refusal */
private def arxExact(u: _Expression, y: _Expression, na: _Expression, nb: _Expression, nk: _Expression,
                     env: Environment): Option[(_Expression, _Expression)] =
  for
    ym <- arxExactRows(y.eval(env)) if ym.size == 1 || ym.head.size == 1
    ys  = ym.flatten
    um <- arxExactRows(u.eval(env))
    us <- if um.head.size == ys.size then Some(um) else if um.size == ys.size then Some(qTransposed(um)) else None
    a  <- arxOrder(na, "na", 0, env).toOption
    b  <- arxOrder(nb, "nb", 1, env).toOption
    k  <- arxOrder(nk, "nk", 0, env).toOption
    // F_0504: counted in Long, as `layout` counts, so a lag past Int.MaxValue declines instead of wrapping; the
    // work is checked without overflow at any cap (F_0512)
    cap = env.limits(Limit.MaxExactMatrixWork)
    k0L = math.max(a.toLong, k.toLong + b - 1)
    cL  = a.toLong + us.size.toLong * b
    rL  = ys.size - k0L
    if rL >= cL && arxExactWorkFits(rL, cL, cap)
    k0  = k0L.toInt
    r   = rL.toInt
    x   = qRegressors(ys, us, a, b, k, k0, r)
    xt  = qTransposed(x)
    th <- qSolve(qMatMul(xt, x).map(_.toArray).toArray,
                 xt.map(row => row.indices.foldLeft(Q.zero)((s, i) => s + row(i) * ys(k0 + i))).toArray)
  yield
    val aExpr = if a == 0 then exactQ(Q.zero) else qMatrixExpr(Vector.tabulate(a, 1)((i, _) => th(i)))
    (aExpr, qMatrixExpr(Vector.tabulate(b, us.size)((i, j) => th(a + j * b + i))))

/** Whether `arxExact`'s `r·c² + c³` rational products fit `cap`, for any cap (F_0512): a product past `Long`
 *  does not fit, where it used to wrap and pass under a raised cap. */
private[control] def arxExactWorkFits(r: Long, c: Long, cap: Long): Boolean =
  try Math.addExact(Math.multiplyExact(Math.multiplyExact(r, c), c), Math.multiplyExact(Math.multiplyExact(c, c), c)) <= cap
  catch case _: ArithmeticException => false

/** Whether `arx2tf`'s exact route fits [[core.Limit.MaxExactTfWork]]: `inputs·(n + 1)⁴`, an overflow read as over
 *  budget (F_0527).  Unchecked, `(n + 1)⁴` wrapped negative from `n` about 55 000, reachable under a raised
 *  `MaxArxModelOrder`, and passed. */
private[control] def arxExactTfWorkFits(inputs: Long, n: Long, cap: Long): Boolean =
  try
    val m = Math.addExact(n, 1L)
    Math.multiplyExact(inputs, Math.multiplyExact(Math.multiplyExact(m, m), Math.multiplyExact(m, m))) <= cap
  catch case _: ArithmeticException => false

/** [[exactRows]] for the ARX operands (F_0506): a matrix only, as the `Double` readers take, never a bare number
 *  read as `1×1`, so the exact routes answer only what the `Double` routes answer. */
private def arxExactRows(r: Either[_Expression, _Value]): Option[QMat] = r match
  case Left(_: _Matrix) => exactRows(r)
  case _                => None

/** The exact regressor rows of one output, [[layout]]'s columns: row `t` (sample `k0 + t`) holds `y` at lags
 *  `1 … na`, then each input's samples at lags `nk … nk + nb − 1`. */
private def qRegressors(ys: Vector[Q], us: QMat, na: Int, nb: Int, nk: Int, k0: Int, rows: Int): QMat =
  Vector.tabulate(rows, na + us.size * nb) { (t, col) =>
    val s = k0 + t
    if col < na then ys(s - 1 - col) else us((col - na) / nb)(s - nk - (col - na) % nb)
  }

/** [[arx2tf]] over the rationals (F_0497): a single-output model whose coefficients are all exact -- `a` a vector,
 *  or an exact `0` for none, and `b` the `nb×m` matrix -- gives each transfer function in lowest terms, so under
 *  `exact on` `arx2tf([[1/2]], [[1/2]], 1, z)` is `1/(2*z - 1)`.  The same polynomials as the `Double` route, built
 *  in `Q`.  `None` sends the node to that route, which also words any refusal.
 *  @return one rational in `z` per input */
private def arx2tfExact(a: _Expression, b: _Expression, nk: _Expression, z: _Variable, env: Environment)
    : Option[Vector[_Expression]] =
  val exactA = a.eval(env) match
    case Right(q: _Rational) if Q(q.num, q.den).isZero => Some(Vector.empty[Q])
    case other => arxExactRows(other).filter(m => m.size == 1 || m.head.size == 1).map(_.flatten)
  val answer = for
    av <- exactA
    bm <- arxExactRows(b.eval(env))
    k  <- arxOrder(nk, "nk", 0, env).toOption
    nb  = bm.size
    // the Double route's order checks (F_0512), so a delay that would wrap declines there too; each fraction's
    // lowest terms, a Euclidean gcd over the rationals, is charged (n + 1)⁴ per input against MaxExactTfWork
    if checkOrders(av.size, nb, k).isRight
    nL  = math.max(av.size.toLong, k.toLong + nb - 1)
    if nL <= env.limits(Limit.MaxArxModelOrder) && arxExactTfWorkFits(bm.head.size, nL, env.limits(Limit.MaxExactTfWork))
  yield
    val n   = math.max(av.size, k + nb - 1)
    // a(i) and b(i) are 1-based in the Double route's `coeff`; `lift` is None past either end.
    val den = Vector.tabulate(n + 1)(p => if p == n then Q.one else av.lift(n - p - 1).fold(Q.zero)(-_))
    bm.head.indices.toVector.map { j =>
      qTfFraction(Vector.tabulate(n + 1)(p => bm.lift(n - k - p).fold(Q.zero)(_(j))), den, z)
    }
  // F_0512: a fraction deeper than MaxExpressionDepth goes to the Double route, which words the refusal
  answer.filterNot(_.exists(tooDeep))

/** The `(model, nk)` operands of the converters when `a` holds **stacked `p×p` blocks** — both
 *  sides at least 2, which no single-output `a` has (F_0093): the converters tell the two
 *  model classes apart by `a`, since a stacked `b` and an `nb×m` one cannot be told apart by
 *  shape. `zeros(p, p)`, what [[_Arx]] writes for `na = 0`, reads as one zero block (Decision B).
 *  @return `None` when `a` is a single-output `a`, else the operands or the reason */
private def mimoOperands(a: _Expression, b: _Expression, nk: _Expression, env: Environment)
    : Option[Either[ArxFailure, (ArxMimoModel, Int)]] =
  a.eval(env) match
    case Right(_Number(_)) => None
    case other => _MatrixValue.ofEvaluated(other).filter(m => m.rows >= 2 && m.cols >= 2).map { am =>
      val p = am.cols
      for
        _  <- Either.cond(am.rows % p == 0, (), ShapeMismatch(s"a must stack p x p blocks: it is ${am.rows}x$p"))
        bm <- arxMatrix(b, "b (the stacked p x m blocks arx returns)", env)
        _  <- Either.cond(bm.rows >= p && bm.rows % p == 0, (),
                ShapeMismatch(s"b must stack $p x m blocks, one per input lag: it is ${bm.rows}x${bm.cols}"))
        k  <- arxOrder(nk, "nk", 0, env)
      yield (ArxMimoModel(blocksOf(am, p), blocksOf(bm, p)), k)
    }

/** A matrix of stacked `p`-row blocks, split. */
private def blocksOf(m: _MatrixValue, p: Int): Vector[_MatrixValue] =
  Vector.tabulate(m.rows / p)(i => _MatrixValue(p, m.cols, Array.tabulate(p * m.cols)(idx => m(i * p + idx / m.cols, idx % m.cols))))

/** Blocks stacked into one matrix, the inverse of [[blocksOf]]. */
private def stacked(blocks: Vector[_MatrixValue]): _MatrixValue =
  val (p, c) = (blocks.head.rows, blocks.head.cols)
  _MatrixValue(p * blocks.size, c, Array.tabulate(p * blocks.size * c)(idx => blocks((idx / c) / p)((idx / c) % p, idx % c)))


/** `arxRegressors(u, y, na, nb, nk)` — [[arxRegressors]] as a node, the row `[[X, Y]]`.
 *  @param u  the inputs
 *  @param y  the output
 *  @param na the autoregressive order
 *  @param nb the coefficients per input
 *  @param nk the input delay */
case class _ArxRegressors(u: _Expression, y: _Expression, na: _Expression, nb: _Expression, nk: _Expression) extends _Expression:
  override def children: List[_Expression] = List(u, y, na, nb, nk)
  override def rebuild(c: List[_Expression]): _Expression = _ArxRegressors(c(0), c(1), c(2), c(3), c(4))
  override def toString: String = s"arxRegressors($u, $y, $na, $nb, $nk)"

  /** The regressors, or why they were declined.
   *  @param env the evaluation environment
   *  @return `(X, Y)` or the reason */
  def detailed(env: Environment): Either[ArxFailure, (_MatrixValue, _MatrixValue)] =
    arxOperands(u, y, na, nb, nk, env).flatMap((um, ym, a, b, k) => arxRegressors(um, ym, a, b, k, env.limits))

  override def eval(env: Environment): Either[_Expression, _Value] =
    detailed(env).fold(_ => Left(this), (x, t) => Left(_Matrix(1, 2, Vector(x, t))))


/** `arx(u, y, na, nb, nk)` — [[arx]] as a node, the row `[[a, b]]` (F_0060; several outputs
 *  since F_0093, through [[arxMimo]]).
 *
 *  `a` is the `na×1` column of autoregressive coefficients in the predictor sign, or `0` when
 *  `na = 0` — a matrix cannot have zero rows, and `0` for an absent group is the `qp`/`kkt`
 *  convention; `b` is `nb×m`, a column per input. Tuple assignment binds both:
 *  `a, b := arx(u, y, 2, 1, 1)`. **With `p ≥ 2` outputs the blocks are stacked** (Decision A):
 *  `a` is `(na·p)×p` = `[A₁; A₂; …]`, or `zeros(p, p)` when `na = 0` (Decision B), and `b` is
 *  `(nb·p)×m` = `[B₁; B₂; …]` — the single-output shapes at `p = 1`. A refusal leaves the call as
 *  written, and [[declineReason]] carries the reason the REPL prints.
 *
 *  @param u  the inputs
 *  @param y  the output
 *  @param na the autoregressive order
 *  @param nb the coefficients per input
 *  @param nk the input delay */
case class _Arx(u: _Expression, y: _Expression, na: _Expression, nb: _Expression, nk: _Expression) extends _Expression:
  override def children: List[_Expression] = List(u, y, na, nb, nk)
  override def rebuild(c: List[_Expression]): _Expression = _Arx(c(0), c(1), c(2), c(3), c(4))
  override def toString: String = s"arx($u, $y, $na, $nb, $nk)"

  /** The identified model, or why it was declined.
   *  @param env the evaluation environment
   *  @return the model or the reason */
  def detailed(env: Environment): Either[ArxFailure, ArxModel] =
    arxOperands(u, y, na, nb, nk, env).flatMap((um, ym, a, b, k) => arx(um, ym, a, b, k, env))

  /** Why the call stays as written, for one output or several (F_0093) — [[detailed]] keeps its
   *  single-output contract and so refuses a `p×N` output that this node answers.
   *  @param env the evaluation environment
   *  @return the reason, or `None` when it evaluates */
  def declineReason(env: Environment): Option[ArxFailure] = fitted(env).left.toOption

  override def eval(env: Environment): Either[_Expression, _Value] =
    arxExact(u, y, na, nb, nk, env) match
      case Some((ae, be)) => Left(_Matrix(1, 2, Vector(ae, be)))
      case None           => fitted(env).fold(_ => Left(this), model => Left(_Matrix(1, 2, Vector(aOf(model), stacked(model.b)))))

  /** The model at any number of outputs: at one, [[arx]] itself is [[arxMimo]]. */
  private def fitted(env: Environment): Either[ArxFailure, ArxMimoModel] =
    arxOperands(u, y, na, nb, nk, env).flatMap((um, ym, a, b, k) => arxMimo(um, ym, a, b, k, env))

  /** `a` stacked, or `0` for none at one output and `zeros(p, p)` at several. */
  private def aOf(m: ArxMimoModel): _Expression =
    val p = m.b.head.rows
    if m.a.nonEmpty then stacked(m.a)
    else if p == 1 then _Number(0)
    else _MatrixValue(p, p, Array.fill(p * p)(0.0))


/** `arx2tf(a, b, nk, z)` — [[arx2tf]] as a node: one rational in `z` for one input, a `1×m` row
 *  of them for several; for a model with several outputs (`a` stacked `p×p` blocks, F_0093) the
 *  `p×m` transfer matrix. `z` is excluded from `children` and carried through `rebuild`, the
 *  `_Series` convention.
 *  @param a  the autoregressive coefficients, or `0` for none
 *  @param b  the `nb×m` input coefficients
 *  @param nk the input delay
 *  @param z  the discrete frequency variable */
case class _Arx2Tf(a: _Expression, b: _Expression, nk: _Expression, z: _Variable) extends _Expression with _AnswersIn:
  override def answerVariable: _Variable = z
  override def children: List[_Expression] = List(a, b, nk)
  override def rebuild(c: List[_Expression]): _Expression = _Arx2Tf(c(0), c(1), c(2), z)
  override def toString: String = s"arx2tf($a, $b, $nk, $z)"

  /** The transfer functions, or why they were declined.
   *  @param env the evaluation environment
   *  @return one per input, or the reason */
  def detailed(env: Environment): Either[ArxFailure, Vector[_Expression]] =
    arx2tfExact(a, b, nk, z, env).map(Right(_))
      .getOrElse(modelOperands(a, b, nk, env).flatMap((as, bs, k) => arx2tf(as, bs, k, z, env.limits)))

  /** Why the call stays as written, for one output or several (F_0093) — [[detailed]] keeps its
   *  single-output contract.
   *  @param env the evaluation environment
   *  @return the reason, or `None` when it evaluates */
  def declineReason(env: Environment): Option[ArxFailure] =
    mimo(env).fold(detailed(env).left.toOption)(_.left.toOption)

  override def eval(env: Environment): Either[_Expression, _Value] =
    mimo(env) match
      case Some(table) => table.fold(_ => Left(this), g => Left(_Matrix(g.size, g.head.size, g.flatten)))
      case None =>
        detailed(env) match
          case Left(_)                  => Left(this)
          case Right(Vector(v: _Value)) => Right(v)
          case Right(Vector(g))         => Left(g)
          case Right(gs)                => Left(_Matrix(1, gs.size, gs))

  /** The transfer matrix, when `a` holds stacked blocks; `None` for a single-output model. */
  private def mimo(env: Environment): Option[Either[ArxFailure, Vector[Vector[_Expression]]]] =
    mimoOperands(a, b, nk, env).map(_.flatMap((m, k) => arx2tf(m, k, z, env.limits)))


/** `arx2ss(a, b, nk)` — [[arx2ss]] as a node, the state-space row `[[A, B, C, D]]`; for a model
 *  with several outputs (`a` stacked `p×p` blocks, F_0093) the block observer form.
 *  @param a  the autoregressive coefficients, or `0` for none
 *  @param b  the `nb×m` input coefficients
 *  @param nk the input delay */
case class _Arx2Ss(a: _Expression, b: _Expression, nk: _Expression) extends _Expression:
  override def children: List[_Expression] = List(a, b, nk)
  override def rebuild(c: List[_Expression]): _Expression = _Arx2Ss(c(0), c(1), c(2))
  override def toString: String = s"arx2ss($a, $b, $nk)"

  /** The realisation, or why it was declined.
   *  @param env the evaluation environment
   *  @return `(A, B, C, D)` or the reason */
  def detailed(env: Environment): Either[ArxFailure, (_MatrixValue, _MatrixValue, _MatrixValue, _MatrixValue)] =
    mimoOperands(a, b, nk, env) match
      case Some(ops) => ops.flatMap((m, k) => arx2ss(m, k, env.limits))
      case None      => modelOperands(a, b, nk, env).flatMap((as, bs, k) => arx2ss(as, bs, k, env.limits))

  override def eval(env: Environment): Either[_Expression, _Value] =
    detailed(env).fold(_ => Left(this), (am, bm, cm, dm) => Left(stateSpace(am, bm, cm, dm)))
