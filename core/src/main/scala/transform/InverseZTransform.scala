package it.grypho.scala.leonardo
package transform

import core.*
import scalar.*
import spire.math.Rational as Q


/** Inverse one-sided z-transform.
 *
 *  [[inverseZTransformOf]] recovers `x[n]` from a rational `X(z)`, returning
 *  [[_InverseZTransform]]`(f, z, n)` unchanged when no rule applies.
 *
 *  **The decomposition is of `X(z)/z`, not of `X(z)`, and that division is the whole
 *  technique.**  Every entry in the forward table carries a factor of `z` in its numerator
 *  (`z/(z-a)`, `z/(z-1)^2`, …), so decomposing `X(z)` directly yields terms `A/(z-r)` whose
 *  inverse is the awkward `r^(n-1)` shifted family.  Dividing by `z` first, decomposing, then
 *  multiplying each term back by `z` restores the `z/(z-r)^j` shape the table is written in,
 *  whose inverse is the clean binomial family below.
 *
 *  The basis is `z/(z-r)^j`, inverting to `C(n, j-1) * r^(n-j+1)`:
 *  - `j = 1` gives `r^n`,
 *  - `j = 2` gives `n * r^(n-1)`,
 *  - `j = 3` gives `n*(n-1)/2 * r^(n-2)`, and so on.
 *
 *  The binomial coefficient is emitted as the `binom` node rather than
 *  expanded into a polynomial in `n`, so a repeated pole of any order needs no special case.
 *
 *  **Complex poles are declined, not approximated.**  A conjugate pair inverts to a damped
 *  oscillation `r^n * cos(w*n + phi)`, which this tier does not build; such an `X(z)` stays
 *  symbolic rather than being returned in a complex-exponential form the rest of the library
 *  would not simplify.  That is the same boundary `inverseLaplaceOf` draws at a repeated
 *  irreducible quadratic, and it is recorded as the natural next slice.
 */

/** Recovers `x[n]` from `f = X(z)`.
 *
 *  @param f the z-domain expression
 *  @param z the z-domain variable
 *  @param n the discrete index variable
 *  @return the sequence in terms of `n`, or [[_InverseZTransform]]`(f, z, n)` if no rule applies
 */
def inverseZTransformOf(f: _Expression, z: _Variable, n: _Variable): _Expression =
  invZImpl(f, z, n)

private def invZImpl(f: _Expression, z: _Variable, n: _Variable): _Expression =
  // Linearity first, then the general rational path.  The split is for the *output*: a sum
  // inverted term by term reads as a sum of named sequences, where folding it into one
  // rational first and decomposing that would give the same values through a longer route.
  // It falls through rather than failing, because a term that is not invertible alone may
  // still be part of a whole that is.
  val byParts = f match
    case Sum(a, b) =>
      val (ia, ib) = (invZImpl(a, z, n), invZImpl(b, z, n))
      Option.when(!ia.isInstanceOf[_InverseZTransform] && !ib.isInstanceOf[_InverseZTransform])(Sum(ia, ib))
    case Product(c, g) if !dependsOn(c, z) =>
      val ig = invZImpl(g, z, n)
      Option.when(!ig.isInstanceOf[_InverseZTransform])(Product(c, ig))
    case Product(g, c) if !dependsOn(c, z) =>
      val ig = invZImpl(g, z, n)
      Option.when(!ig.isInstanceOf[_InverseZTransform])(Product(c, ig))
    case _ => None

  byParts.orElse(invRationalZExact(f, z, n)).orElse(invRationalZ(f, z, n)).getOrElse(_InverseZTransform(f, z, n))

/** [[invRationalZ]] over the rationals (F_0487): when every coefficient of `X(z)` is exact and every pole rational,
 *  `X(z)/z` decomposed exactly (`scalar.qPartialFractionsRational`), so `invztrans(z/((z - 1/2)*(z - 1/3)), z, n)` is
 *  `6*(1/2)^n - 6*(1/3)^n`.  `None` sends the caller to the `Double` route; a pole at the origin is declined there
 *  too, for the reason [[combineTerms]] gives. */
private def invRationalZExact(f: _Expression, z: _Variable, n: _Variable): Option[_Expression] =
  for
    (ns, ds)    <- qRationalCoeffs(f, z)
    (num, den)   = qLowestTerms(ns, ds)
    terms       <- qPartialFractionsRational(num, Q.zero +: den)
    nonZero      = terms.filter(!_._1.isZero)
    if nonZero.forall(!_._2.isZero)
  yield
    if nonZero.isEmpty then exactQ(Q.zero)
    else simplifyFully(nonZero.map(exactTermToSequence(_, n)).reduce(Sum.apply))

/** [[termToSequence]] for an exact term `(c, r, j)`: `c * C(n, j-1) * r^(n-j+1)`, every constant exact. */
private def exactTermToSequence(t: (Q, Q, Int), n: _Variable): _Expression =
  val (c, r, j)  = t
  val exponent   = if j == 1 then n else Sum(n, exactQ(Q(1 - j)))
  val geometric  = Power(exactQ(r), exponent)
  val withBinom  =
    if j == 1 then geometric
    else if j == 2 then Product(n, geometric)
    else Product(Binom(n, exactQ(Q(j - 1))), geometric)
  if c == Q.one then withBinom else Product(exactQ(c), withBinom)

/** Inverts a rational `X(z)` by decomposing `X(z)/z` over real poles.
 *
 *  **The input is normalised into coefficient vectors rather than pattern-matched as a
 *  `Ratio`**, because the forward transform does not produce one: `Z{n}` comes back as
 *  `(-1*z) * ((…)/(z-1)^2)` from the multiply-by-`n` rule, a `Product` whose left factor
 *  depends on `z`.  Matching on `Ratio` inverted the table's own output for some entries and
 *  not others, which is exactly the kind of gap a round-trip test exists to catch.
 *
 *  The normalisation itself is `scalar.rationalCoeffs`; it began here and moved when the
 *  control domain became its third caller — the point at which this library promotes a
 *  helper rather than let a copy diverge.
 */
private def invRationalZ(f: _Expression, z: _Variable, n: _Variable): Option[_Expression] =
  for
    (ns, ds) <- rationalCoeffs(f, z)
    // Decompose X(z)/z: the denominator gains a factor of z, i.e. a root at the origin.
    // trimExact: rationalCoeffs has trimmed by magnitude (F_0121).
    shifted = Vector(0.0) ++ trimExact(ds)
    if trimExact(ns).size <= shifted.size - 1     // strictly proper after the division by z
    terms <- decomposeReal(trimExact(ns), shifted)
    result <- combineTerms(terms, z, n)
  yield simplifyFully(result)

/** A partial-fraction term `coeff / (v - root)^power`. */
private case class ZTerm(coeff: Double, root: Double, power: Int)

/** Decomposes `ns/ds` into real partial fractions, or `None` if any pole is complex.
 *
 *  Multiplicities come from [[squareFreeFactors]] rather than from counting roots: the QR
 *  iteration does not merely scatter a repeated root, it can
 *  fail to converge on one outright, so the polynomial is split by multiplicity arithmetically
 *  and only the square-free parts — simple, well-conditioned roots — reach a root finder.
 */
private def decomposeReal(ns: Vector[Double], ds: Vector[Double]): Option[Vector[ZTerm]] =
  val degree = degreeOf(ds)          // ds arrives through trimExact (F_0121, F_0125)

  // (root, multiplicity) for every pole, refusing the moment one is not real.
  def polesOf: Option[Vector[(Double, Int)]] =
    squareFreeFactors(ds).foldLeft(Option(Vector.empty[(Double, Int)])) {
      case (None, _) => None
      case (Some(acc), (factor, mult)) =>
        rootsOfSquareFree(factor) match
          // Real at the factor's own root scale (F_0211), not against an absolute 1e-9.
          case Some(rs) if rs.forall(realAmong(rs, 1e-9)) =>
            Some(acc ++ rs.map((re, _) => (re, mult)))
          case _ => None
    }

  if degree < 1 then None
  else polesOf.flatMap { ps =>
    // One basis function per (pole, power): 1/(v - r)^j for j = 1..multiplicity. Over the
    // common denominator each contributes the polynomial ds / (v - r)^j, so the columns of
    // the system are those quotients and the right-hand side is ns.
    val basis = ps.flatMap((r, m) => (1 to m).map(j => (r, j)))
    if basis.size != degree then None
    else
      val columns = basis.map { (r, j) =>
        val factor = (1 to j).foldLeft(Vector(1.0))((acc, _) => polyMul(acc, Vector(-r, 1.0)))
        val (q, rem) = polyDivide(ds, factor)
        if !negligibleRemainder(rem, ds) then Vector.empty[Double] else q
      }
      if columns.exists(_.isEmpty) then None
      else
        // Row i is the coefficient of v^i across every column; solve for the numerators.
        val a = Array.tabulate(degree, degree)((i, j) => columns(j).lift(i).getOrElse(0.0))
        val b = Vector.tabulate(degree)(i => ns.lift(i).getOrElse(0.0))
        solveDense(a, b).map(xs => basis.zip(xs).map((rj, c) => ZTerm(c, rj._1, rj._2)))
  }

/** Whether a division's remainder is rounding (F_0211): each coefficient against the largest
 *  term of `ds` at the roots' scale `ρ`, so `vⁱ` is weighed as `ρⁱ`.  An absolute `1e-9` read a
 *  remainder of a polynomial in small units as zero whatever it was. */
private def negligibleRemainder(rem: Vector[Double], ds: Vector[Double]): Boolean =
  val rho   = rootScale(ds.take(degreeOf(ds) + 1))
  val w     = if rho > 0.0 then rho else 1.0
  val scale = ds.indices.map(k => math.abs(ds(k)) * math.pow(w, k)).max
  rem.indices.forall(i => math.abs(rem(i)) * math.pow(w, i) <= 1e-9 * scale)

/** Solves the dense system `a * x = b` through the `core` inverse kernel; `None` if singular. */
private def solveDense(a: Array[Array[Double]], b: Vector[Double]): Option[Vector[Double]] =
  val size = b.size
  val m    = _MatrixValue(size, size, a.flatten)
  m.inverse.map { inv =>
    Vector.tabulate(size)(i => (0 until size).map(k => inv(i, k) * b(k)).sum)
  }

/** Rebuilds the sequence from its partial-fraction terms.
 *
 *  Each `coeff/(z-r)^j`, multiplied back by the `z` divided out at the start, inverts to
 *  `coeff * C(n, j-1) * r^(n-j+1)`.  A pole at the origin (`r = 0`) is the impulse family and
 *  is declined: it would need the Kronecker delta the library has no node for.
 */
private def combineTerms(terms: Vector[ZTerm], z: _Variable, n: _Variable): Option[_Expression] =
  // Both tests relative to the terms' own sizes, not absolute 1e-12 (F_0121): with poles near
  // 1e-6 the coefficients are near 1e6, so the origin's coefficient, rounding of those, was kept
  // and the inverse declined as though there were a pole at the origin.
  val coeffScale = terms.map(t => math.abs(t.coeff)).maxOption.getOrElse(0.0)
  val rootScale  = terms.map(t => math.abs(t.root)).maxOption.getOrElse(0.0)
  val nonZero = terms.filter(t => math.abs(t.coeff) > 1e-12 * coeffScale)
  if nonZero.exists(t => math.abs(t.root) <= 1e-12 * rootScale) then None
  else if nonZero.isEmpty then Some(_Number(0))
  else Some(nonZero.map(termToSequence(_, n)).reduce(Sum.apply))

/** `coeff * C(n, j-1) * r^(n-j+1)` for one term, with the trivial factors folded away. */
private def termToSequence(t: ZTerm, n: _Variable): _Expression =
  val exponent =
    if t.power == 1 then n
    else Sum(n, _Number(-(t.power - 1)))
  val geometric = Power(_Number(t.root), exponent)
  // C(n, 1) is n, written as such (F_0275): a double pole printed `binom(n, 1.0)`.
  val withBinom =
    if t.power == 1 then geometric
    else if t.power == 2 then Product(n, geometric)
    else Product(Binom(n, _Number(t.power - 1)), geometric)
  if math.abs(t.coeff - 1.0) < 1e-12 then withBinom
  else Product(_Number(t.coeff), withBinom)
