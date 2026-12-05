package it.grypho.scala.leonardo
package control

import core.*


// Steady-state interaction analysis of a square multivariable plant (F_0402, AIACE L_0122).  Library-only.

/** Why an interaction measure declined (F_0402). */
enum InteractionFailure:
  /** The gain matrix is not a matrix of real numbers; `detail` says how. */
  case InvalidInput(detail: String)
  /** The gain matrix is `rows x cols`, not square. */
  case NotSquare(rows: Int, cols: Int)
  /** The gain matrix is singular; `detail` says how that was read (its numerical rank, or exactly). */
  case Singular(detail: String)
  /** The pairing is not a permutation of the inputs; `detail` says why. */
  case InvalidPairing(detail: String)
  /** Output `output` is paired with input `input`, whose gain is zero (both 0-based). */
  case ZeroPairedGain(output: Int, input: Int)
  /** The exact arithmetic passed its budgets (`Limit.MaxExactOperandBits`, `Limit.MaxExactReductionWork`). */
  case OverBudget

/** A square gain matrix, read exactly or in floating point. */
private enum Gains:
  case Exact(n: Int, cells: Vector[_Rational])
  case Dense(m: _MatrixValue)

/** The relative gain array `G ∘ (G⁻¹)ᵀ` (Bristol; F_0402): `λᵢⱼ = gᵢⱼ·(G⁻¹)ⱼᵢ`, each row and column summing
 *  to 1.  **Exact on exact cells**, through the rational inverse; otherwise floating point, the
 *  singularity read from the singular values at the `=` tolerance (`rankTolerance`, relative: the 2.11
 *  rule), never from a fixed threshold on the determinant.
 *
 *  @param g   the steady-state gains, square, evaluated in `env`
 *  @param env the precision and the exact budgets
 *  @return the array, an exact `_Matrix` or a `_MatrixValue`, or why not */
def rga(g: _Expression, env: Environment): Either[InteractionFailure, _Expression] =
  gainsOf(g, env).flatMap {
    case Gains.Exact(n, cells) =>
      exactInverseOf(n, cells, env).flatMap { (field, inv) =>
        budgeted(exactMatrix(n, Vector.tabulate(n * n)(k => field.mul(cells(k), inv((k % n) * n + k / n)))))
      }
    case Gains.Dense(m) => denseRga(m, env)
  }

/** [[rga]] of a dense matrix, answered dense.
 *  @param g   the steady-state gains, square
 *  @param env the precision
 *  @return the array, or why not */
def rga(g: _MatrixValue, env: Environment): Either[InteractionFailure, _MatrixValue] =
  squareDense(g).flatMap(denseRga(_, env))

/** Niederlinski's index of a pairing (F_0402): `det(G·P)/Π gᵢ,ₚ₍ᵢ₎`, where `G·P` holds the paired gains on
 *  its diagonal (column `i` is `G`'s column `p(i)`).  **For a pairing other than the diagonal the
 *  determinant is of the permuted matrix**, whose sign is the permutation's: on the Wood–Berry gains the
 *  anti-diagonal index is `−0.99`, where `det(G)/(g₁₂·g₂₁)` would read `+0.99`, the opposite verdict.  A
 *  negative index means the loops so paired are unstable when closed, whatever their tuning.
 *
 *  @param g       the steady-state gains, square, evaluated in `env`
 *  @param pairing output `i` is controlled by input `pairing(i)`, 0-based; a permutation
 *  @param env     the precision and the exact budgets
 *  @return the index, a `_Rational` on exact cells or a `_Number`, or why not */
def niederlinski(g: _Expression, pairing: Vector[Int], env: Environment): Either[InteractionFailure, _Value] =
  gainsOf(g, env).flatMap {
    case Gains.Exact(n, cells) =>
      for
        _      <- permutation(pairing, n)
        paired  = Vector.tabulate(n)(i => cells(i * n + pairing(i)))
        _      <- zeroPaired(paired.map(_.isZero), pairing)
        fi     <- exactInverseOf(n, cells, env)
        f       = fi._1
        index  <- budgeted {
                    val permuted = Vector.tabulate(n * n)(k => cells((k / n) * n + pairing(k % n)))
                    val det      = fieldDeterminant(f, permuted, n)
                    paired.foldLeft(Option(det))((acc, q) => acc.flatMap(f.div(_, q)))
                  }
        value  <- index.toRight(InteractionFailure.Singular("G is singular, exactly"))
      yield value
    case Gains.Dense(m) => denseNiederlinski(m, pairing, env).map(_Number(_))
  }

/** [[niederlinski]] of a dense matrix.
 *  @param g       the steady-state gains, square
 *  @param pairing output `i` is controlled by input `pairing(i)`, 0-based
 *  @param env     the precision
 *  @return the index, or why not */
def niederlinski(g: _MatrixValue, pairing: Vector[Int], env: Environment): Either[InteractionFailure, Double] =
  squareDense(g).flatMap(denseNiederlinski(_, pairing, env))

/** A static decoupler for a pairing (F_0402): `D = G⁻¹·diag(gᵢ,ₚ₍ᵢ₎)`, so `G·D` is diagonal with the paired
 *  gains on its diagonal, exactly.  (A permutation inside `D` would make `G·D` a permuted diagonal.)
 *
 *  @param g       the steady-state gains, square, evaluated in `env`
 *  @param pairing output `i` is controlled by input `pairing(i)`, 0-based; a permutation
 *  @param env     the precision and the exact budgets
 *  @return `D`, an exact `_Matrix` or a `_MatrixValue`, or why not */
def staticDecoupler(g: _Expression, pairing: Vector[Int], env: Environment): Either[InteractionFailure, _Expression] =
  gainsOf(g, env).flatMap {
    case Gains.Exact(n, cells) =>
      for
        _          <- permutation(pairing, n)
        paired      = Vector.tabulate(n)(i => cells(i * n + pairing(i)))
        _          <- zeroPaired(paired.map(_.isZero), pairing)
        fi         <- exactInverseOf(n, cells, env)
        decoupler  <- budgeted(exactMatrix(n, Vector.tabulate(n * n)(k => fi._1.mul(fi._2(k), paired(k % n)))))
      yield decoupler
    case Gains.Dense(m) => denseDecoupler(m, pairing, env)
  }

/** [[staticDecoupler]] of a dense matrix, answered dense.
 *  @param g       the steady-state gains, square
 *  @param pairing output `i` is controlled by input `pairing(i)`, 0-based
 *  @param env     the precision
 *  @return `D`, or why not */
def staticDecoupler(g: _MatrixValue, pairing: Vector[Int], env: Environment): Either[InteractionFailure, _MatrixValue] =
  squareDense(g).flatMap(denseDecoupler(_, pairing, env))

/** The gains read as an exact or a dense square matrix. */
private def gainsOf(g: _Expression, env: Environment): Either[InteractionFailure, Gains] =
  _MatrixValue.cellsOf(g.eval(env)) match
    case None => Left(InteractionFailure.InvalidInput("G must evaluate to a matrix of numbers"))
    case Some((r, c, _)) if r != c => Left(InteractionFailure.NotSquare(r, c))
    case Some((n, _, cells)) =>
      val exact = cells.collect { case q: _Rational => q }
      if exact.size == cells.size then Right(Gains.Exact(n, exact))
      else
        val reals = cells.collect { case _Number(d) if d.isFinite => d }
        if reals.size == cells.size then Right(Gains.Dense(_MatrixValue(n, n, reals.toArray)))
        else Left(InteractionFailure.InvalidInput("every gain must be a finite real number"))

/** A dense matrix that is square and finite, or why not. */
private def squareDense(g: _MatrixValue): Either[InteractionFailure, _MatrixValue] =
  if g.rows != g.cols then Left(InteractionFailure.NotSquare(g.rows, g.cols))
  else if !g.isFinite then Left(InteractionFailure.InvalidInput("every gain must be a finite real number"))
  else Right(g)

/** `pairing` as a permutation of `0 until n`, or why not. */
private def permutation(pairing: Vector[Int], n: Int): Either[InteractionFailure, Unit] =
  if pairing.size != n then Left(InteractionFailure.InvalidPairing(s"it pairs ${pairing.size} outputs, G has $n"))
  else if pairing.sorted != (0 until n).toVector then
    Left(InteractionFailure.InvalidPairing(s"${pairing.mkString("(", ", ", ")")} is not a permutation of 0 .. ${n - 1}"))
  else Right(())

/** The first output whose paired gain is zero, as the decline. */
private def zeroPaired(zero: Vector[Boolean], pairing: Vector[Int]): Either[InteractionFailure, Unit] =
  zero.indexWhere(identity) match
    case -1 => Right(())
    case i  => Left(InteractionFailure.ZeroPairedGain(i, pairing(i)))

/** The budgeted rational field and the exact inverse, or the decline. */
private def exactInverseOf(n: Int, cells: Vector[_Rational], env: Environment)
    : Either[InteractionFailure, (RationalField, Vector[_Rational])] =
  val field = RationalField(env.rationalPolicy, ExactBudget.of(env.limits))
  budgeted(fieldInverse(field, cells, n)).flatMap(_.toRight(InteractionFailure.Singular("G is singular, exactly")))
    .map(inv => (field, inv))

/** `body`, or [[InteractionFailure.OverBudget]] when an exact operation inside it refused. */
private def budgeted[R](body: => R): Either[InteractionFailure, R] =
  withinBudget(body).toRight(InteractionFailure.OverBudget)

/** An exact `n x n` matrix, the carrier an exact matrix keeps. */
private def exactMatrix(n: Int, cells: Vector[_Rational]): _Expression = matrix._Matrix(n, n, cells)

/** The dense inverse, after the rank test at the `=` tolerance, or the decline. */
private def denseInverse(m: _MatrixValue, env: Environment): Either[InteractionFailure, _MatrixValue] =
  m.svd(env.limits) match
    case None => Left(InteractionFailure.InvalidInput("the singular value decomposition of G declined"))
    case Some((_, sigma, _)) =>
      val rank = matrix.numericalRank(sigma, matrix.rankTolerance(env))
      if rank < m.rows then Left(InteractionFailure.Singular(s"G has numerical rank $rank of ${m.rows}"))
      else m.inverse.toRight(InteractionFailure.Singular("G could not be inverted"))

/** The dense relative gain array. */
private def denseRga(m: _MatrixValue, env: Environment): Either[InteractionFailure, _MatrixValue] =
  val n = m.rows
  denseInverse(m, env).map(inv => _MatrixValue(n, n, Array.tabulate(n * n)(k => m(k / n, k % n) * inv(k % n, k / n))))

/** The dense Niederlinski index. */
private def denseNiederlinski(m: _MatrixValue, pairing: Vector[Int], env: Environment): Either[InteractionFailure, Double] =
  val n = m.rows
  for
    _      <- permutation(pairing, n)
    paired  = Vector.tabulate(n)(i => m(i, pairing(i)))
    _      <- zeroPaired(paired.map(_ == 0.0), pairing)
    _      <- denseInverse(m, env)
    det    <- _MatrixValue(n, n, Array.tabulate(n * n)(k => m(k / n, pairing(k % n)))).determinant
                .toRight(InteractionFailure.Singular("G's determinant could not be computed"))
  yield paired.foldLeft(det)(_ / _)

/** The dense static decoupler. */
private def denseDecoupler(m: _MatrixValue, pairing: Vector[Int], env: Environment): Either[InteractionFailure, _MatrixValue] =
  val n = m.rows
  for
    _     <- permutation(pairing, n)
    paired = Vector.tabulate(n)(i => m(i, pairing(i)))
    _     <- zeroPaired(paired.map(_ == 0.0), pairing)
    inv   <- denseInverse(m, env)
  yield _MatrixValue(n, n, Array.tabulate(n * n)(k => inv(k / n, k % n) * paired(k % n)))
