package it.grypho.scala.leonardo
package control

import core.*
import scalar.*


/** The stability margins of a loop transfer function (F_0491).
 *
 *  @param gain           the gain margin as a ratio: the factor the loop gain may grow by before the closed loop
 *                        loses stability, `+∞` when the phase never crosses −180°
 *  @param phaseCrossover the frequency where the phase crosses −180°, `+∞` when it never does
 *  @param phase          the phase margin in degrees, in `(−180°, 180°]`, negative for an unstable closed loop,
 *                        `+∞` when `|G|` never crosses 1
 *  @param gainCrossover  the frequency where `|G| = 1`, `+∞` when it never is
 */
final case class Margins(gain: Double, phaseCrossover: Double, phase: Double, gainCrossover: Double)

/** The [[https://en.wikipedia.org/wiki/Phase_margin gain and phase margins]] of the open loop `G`, MATLAB's
 *  `margin` (F_0491).
 *
 *  **The crossovers are polynomial roots, not a sweep**, so none between two grid points is missed.  With
 *  `G = N/D` after [[coeffsOf]] cancels a common factor, `N(iw)` and `D(iw)` split into real and imaginary
 *  polynomials in `w`.  The phase crosses −180° where `Im(N·conj D) = 0` and `Re(N·conj D) < 0`; `|G| = 1`
 *  where `|N|² − |D|² = 0`.  Their positive real roots, read by `realAmong`'s relative test, are the
 *  crossovers.  Each is then measured on `G(iw)` itself.  Where there are several, the margin closest to
 *  instability is reported: the gain margin nearest `1` as a ratio, the phase margin nearest `0°`.
 *
 *  @param g the open-loop transfer function
 *  @param v the frequency variable
 *  @return the margins, or `None` when `G` is not a rational function with numeric coefficients, or when its
 *          crossovers are not isolated (`|G| = 1`, or `G(iw)` real, at every frequency)
 */
def margin(g: _Expression, v: _Variable): Option[Margins] = marginOf(g, v).toOption

/** [[margin]] with the reason it declined.
 *  @param g the open-loop transfer function
 *  @param v the frequency variable
 *  @return the margins or the reason */
private[control] def marginOf(g: _Expression, v: _Variable): Either[String, Margins] =
  coeffsOf(g, v).toRight(s"the argument is not a rational function of ${v.variable} with numeric coefficients")
    .flatMap { (num, den) =>
      val (nr, ni) = alongImaginaryAxis(num)
      val (dr, di) = alongImaginaryAxis(den)
      val imaginary = axisSub(axisMul(ni, dr), axisMul(nr, di))                       // Im(N·conj D)
      val magnitude = axisSub(axisAdd(axisMul(nr, nr), axisMul(ni, ni)),
                              axisAdd(axisMul(dr, dr), axisMul(di, di)))              // |N|² − |D|²
      if magnitude.forall(_ == 0.0) then Left(s"|G| = 1 at every frequency, so its gain crossovers are not isolated")
      else if imaginary.forall(_ == 0.0) then
        Left(s"G(i*w) is real at every frequency, so its phase crossovers are not isolated")
      else
        def at(w: Double): Option[(Double, Double)] = for
          (a, b) <- axisValueAt(num, w); (c, d) <- axisValueAt(den, w)
          q = c * c + d * d
          if q > 0
        yield ((a * c + b * d) / q, (b * c - a * d) / q)                                // N/D at i*w
        for
          phaseWs <- positiveRealRoots(imaginary, "phase-crossover")
          gainWs  <- positiveRealRoots(magnitude, "gain-crossover")
        yield
          val phaseCrossings = phaseWs.flatMap(w => at(w).collect {
            case (re, im) if re < 0 && math.hypot(re, im) > 0 => (1 / math.hypot(re, im), w) })
          val gainCrossings = gainWs.flatMap(w => at(w).map((re, im) =>
            (math.toDegrees(math.atan2(-im, -re)), w)))                                // the angle of −G(iw)
          val (gm, wpc) = phaseCrossings.minByOption((m, _) => math.abs(math.log(m)))
            .getOrElse((Double.PositiveInfinity, Double.PositiveInfinity))
          val (pm, wgc) = gainCrossings.minByOption((p, _) => math.abs(p))
            .getOrElse((Double.PositiveInfinity, Double.PositiveInfinity))
          Margins(gm, wpc, pm, wgc)
    }

/** A real polynomial in `s`, coefficient `k` of `sᵏ` at index `k`, read at `s = iw`: its real and imaginary
 *  parts as polynomials in `w`, since `(iw)ᵏ` is `wᵏ` times `1, i, −1, −i` in turn. */
private def alongImaginaryAxis(c: Vector[Double]): (Vector[Double], Vector[Double]) =
  (c.zipWithIndex.map((x, k) => if k % 4 == 0 then x else if k % 4 == 2 then -x else 0.0),
   c.zipWithIndex.map((x, k) => if k % 4 == 1 then x else if k % 4 == 3 then -x else 0.0))

/** The value of the real polynomial `c` at `s = iw`, as `(re, im)`, when finite. */
private def axisValueAt(c: Vector[Double], w: Double): Option[(Double, Double)] =
  val (re, im) = c.foldRight((0.0, 0.0)) { case (x, (a, b)) => (x - b * w, a * w) }  // Horner: (a + bi)·iw + x
  Option.when(re.isFinite && im.isFinite)((re, im))

/** The positive real roots of `p`, real by [[realAmong]]'s relative test and positive beyond the same scale, or why
 *  they are unknown (F_0524): a coefficient past the `Double` range, or a failed root finder, is never read as
 *  "no crossover", which would answer an infinite margin.
 *  @param p    the polynomial in `w`
 *  @param name what it locates, for the reason
 *  @return the roots, ascending, or the reason */
private def positiveRealRoots(p: Vector[Double], name: String): Either[String, Vector[Double]] =
  if !p.forall(_.isFinite) then
    Left(s"the $name polynomial's coefficients pass the Double range: write G in a smaller frequency unit")
  else if degreeOf(p) < 1 then Right(Vector.empty)
  else rootsAtScale(p).toRight(s"the root finder failed on the $name polynomial").map { rs =>
    rs.flatMap(r => _Complex.parts(r)) match
      case roots if roots.isEmpty => Vector.empty
      case roots =>
        val scale = roots.map((re, im) => math.hypot(re, im)).max
        roots.filter(realAmong(roots, 1e-9)).map(_._1).filter(_ > 1e-9 * scale).distinct.sorted
  }

/** The products and sums of the axis polynomials, **untrimmed**: `scalar.polyAdd` trims by an absolute
 *  epsilon, which drops the genuine tiny coefficients of a plant in large frequency units (F_0121). */
private def axisAdd(a: Vector[Double], b: Vector[Double]): Vector[Double] =
  Vector.tabulate(math.max(a.size, b.size))(k => a.lift(k).getOrElse(0.0) + b.lift(k).getOrElse(0.0))

private def axisSub(a: Vector[Double], b: Vector[Double]): Vector[Double] = axisAdd(a, b.map(-_))

private def axisMul(a: Vector[Double], b: Vector[Double]): Vector[Double] =
  if a.isEmpty || b.isEmpty then Vector.empty
  else Vector.tabulate(a.size + b.size - 1)(k =>
    (math.max(0, k - b.size + 1) to math.min(k, a.size - 1)).map(i => a(i) * b(k - i)).sum)
