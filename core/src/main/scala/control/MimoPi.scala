package it.grypho.scala.leonardo
package control

import core.*


// Multivariable PI design from the plant's gains (F_0403, AIACE L_0123).  Library-only.

/** How [[mimoPi]] builds its gains (F_0403, X-05: always named). */
enum MimoPiMethod:
  /** Davison (1976): `Kp = delta*G0^-1`, `Ki = epsilon*G0^-1`. */
  case Davison
  /** Penttinen and Koivo (1980): `Kp = delta*(CB)^-1`, `Ki = epsilon*G0^-1`, with `CB` the first Markov
   *  parameter of the discrete plant (see [[firstMarkovParameter]]).
   *  @param cb the first Markov parameter `C*B`, square */
  case PenttinenKoivo(cb: _MatrixValue)

/** The gains of a multivariable PI `u = Kp*e + Ki*sum(e)` (F_0403).
 *  @param kp the proportional gain matrix, inputs x outputs
 *  @param ki the integral gain matrix, inputs x outputs */
final case class MimoPiGains(kp: _MatrixValue, ki: _MatrixValue)

/** Why a multivariable PI design declined (F_0403). */
enum MimoPiFailure:
  /** An argument is malformed; `detail` says how. */
  case InvalidInput(detail: String)
  /** The matrix `what` is singular: `detail` gives its numerical rank. */
  case Singular(what: String, detail: String)

/** A multivariable PI from the plant's steady-state gains (F_0403): Davison's or Penttinen and Koivo's.
 *
 *  **`epsilon` and `delta` are required**: both scale with the plant's speed, so no value is right for
 *  every plant.  Davison's theorem gives an `epsilon* > 0` below which the loop is stable for a stable
 *  plant, but **no bound follows from `G0` alone**, so none is stated: a caller finds its plant's from the
 *  closed-loop eigenvalues (as the tests do) or searches it.  `G0` and `CB` must be square and invertible,
 *  the singularity read from their singular values at the `=` tolerance (relative: the 2.11 rule).
 *
 *  @param g0      the steady-state gain `G(1)` of the discrete plant, outputs x inputs, square
 *  @param method  the method, named
 *  @param epsilon the integral tuning factor, positive
 *  @param delta   the proportional tuning factor, `>= 0` (`0` for Davison's pure integral regulator)
 *  @param env     the precision and the budgets
 *  @return the gains, or why not */
def mimoPi(g0: _MatrixValue, method: MimoPiMethod, epsilon: Double, delta: Double,
           env: Environment): Either[MimoPiFailure, MimoPiGains] =
  import MimoPiFailure.*
  if !(epsilon > 0) || epsilon.isInfinite then Left(InvalidInput("epsilon must be positive and finite"))
  else if !(delta >= 0) || delta.isInfinite then Left(InvalidInput("delta must be non-negative and finite"))
  else
    for
      g0Inv <- invertedGain(g0, "G0", env)
      pInv  <- method match
                 case MimoPiMethod.Davison            => Right(g0Inv)
                 case MimoPiMethod.PenttinenKoivo(cb) =>
                   if cb.rows != g0.rows || cb.cols != g0.cols then
                     Left(InvalidInput(s"CB is ${cb.rows}x${cb.cols}, G0 ${g0.rows}x${g0.cols}; they must agree"))
                   else invertedGain(cb, "CB", env)
    yield MimoPiGains(pInv.scale(delta), g0Inv.scale(epsilon))

/** The first Markov parameter `C*B` of a strictly proper discrete plant (F_0403), what
 *  [[MimoPiMethod.PenttinenKoivo]] reads.
 *  @param b the input matrix, `n x m`
 *  @param c the output matrix, `p x n`
 *  @param d the feedthrough, `p x m`: must be zero (the plant strictly proper)
 *  @return `C*B`, or why not */
def firstMarkovParameter(b: _MatrixValue, c: _MatrixValue, d: _MatrixValue): Either[MimoPiFailure, _MatrixValue] =
  if c.cols != b.rows || d.rows != c.rows || d.cols != b.cols then
    Left(MimoPiFailure.InvalidInput(s"B is ${b.rows}x${b.cols}, C ${c.rows}x${c.cols}, D ${d.rows}x${d.cols}: they do not conform"))
  else if d.toVector.exists(_ != 0.0) then
    Left(MimoPiFailure.InvalidInput("D is not zero: the plant is not strictly proper, so its first Markov parameter is D, not CB"))
  else if !(b.isFinite && c.isFinite) then Left(MimoPiFailure.InvalidInput("B and C must be finite"))
  else Right(c.multiply(b))

/** The inverse of a square gain matrix after the rank test at the `=` tolerance, or the decline. */
private def invertedGain(m: _MatrixValue, what: String, env: Environment): Either[MimoPiFailure, _MatrixValue] =
  if m.rows != m.cols then Left(MimoPiFailure.InvalidInput(s"$what is ${m.rows}x${m.cols}, not square"))
  else if !m.isFinite then Left(MimoPiFailure.InvalidInput(s"$what must be finite"))
  else m.svd(env.limits) match
    case None => Left(MimoPiFailure.InvalidInput(s"the singular value decomposition of $what declined"))
    case Some((_, sigma, _)) =>
      val rank = matrix.numericalRank(sigma, matrix.rankTolerance(env))
      if rank < m.rows then Left(MimoPiFailure.Singular(what, s"numerical rank $rank of ${m.rows}"))
      else m.inverse.toRight(MimoPiFailure.Singular(what, "it could not be inverted"))
