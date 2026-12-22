package it.grypho.scala.leonardo
package control

import core.*
import scalar.*
import spire.math.Rational as Q


// The exact roots of a transfer function's polynomials (F_0502): the poles and zeros `tfpoles`, `tfzeros` and
// `damp` answer under `exact on` when every one of them has an exact form.

/** The roots of `p`, each repeated by its multiplicity, when every one is exact.
 *
 *  Each rational root is divided out as often as it divides (`exactRealRoots` finds the distinct ones, with no
 *  floating point).  What remains must be a constant or a quadratic, solved by the formula: two surds when its
 *  discriminant is positive, a conjugate pair of Gaussian rationals when it is minus a rational square.  Anything
 *  else (a cubic with no rational root, a complex pair with a surd imaginary part) answers `None`, and the caller
 *  keeps its `Double` roots.
 *
 *  @param p       the polynomial, coefficient `i` of `xⁱ` at index `i`
 *  @param maxWork the root isolation's budget, [[Limit.MaxExactRootWork]]
 *  @return the roots, or `None`
 */
private[control] def exactRootsOfPoly(p: QPoly, maxWork: Long): Option[Vector[_Value]] =
  val p0 = p.reverse.dropWhile(_.isZero).reverse
  if p0.size <= 1 then Some(Vector.empty)
  else
    exactRealRoots(p0, maxWork).flatMap { found =>
      val rationals = found.collect { case ExactRoot.Exact(r: _Rational) => Q(r.num, r.den) }
      val (rest, roots) = rationals.foldLeft[(QPoly, Vector[_Value])]((p0, Vector.empty)) { case ((q, acc), r) =>
        val (left, times) = divideOut(q, r)
        (left, acc ++ Vector.fill(times)(qValue(r)))
      }
      rest.size match
        case 1 => Some(roots)
        case 3 => quadraticRoots(rest(2), rest(1), rest(0)).map(roots ++ _)
        case _ => None
    }

/** `q` with the root `r` divided out as often as it divides, and how often. */
private def divideOut(q: QPoly, r: Q): (QPoly, Int) =
  @annotation.tailrec
  def go(p: QPoly, n: Int): (QPoly, Int) = deflate(p, r) match
    case Some(d) => go(d, n + 1)
    case None    => (p, n)
  go(q, 0)

/** `p / (x − r)` by synthetic division, or `None` when `r` is not a root. */
private def deflate(p: QPoly, r: Q): Option[QPoly] =
  if p.size <= 1 then None
  else
    val high = p.reverse
    val b    = high.tail.scanLeft(high.head)((acc, a) => a + r * acc)
    Option.when(b.last.isZero)(b.init.reverse)

/** The two roots of `ax² + bx + c` with no rational root: surds, or a Gaussian pair, else `None`. */
private def quadraticRoots(a: Q, b: Q, c: Q): Option[Vector[_Value]] =
  val disc = b * b - Q(4) * a * c
  val re   = qValue(-b / (Q(2) * a))
  val half = qValue(Q(1) / (Q(2) * a))
  if disc.signum < 0 then
    _Surd.sqrtOf(qValue(-disc)).collect { case s: _Rational => s.multiply(half).abs }.map { im =>
      Vector(_ExactComplex.of(re, im.negate), _ExactComplex.of(re, im))
    }
  else
    for
      root  <- _Surd.sqrtOf(qValue(disc))
      shift <- _Surd.multiply(root, half)
      neg   <- _Surd.negate(shift)
      lo    <- _Surd.add(re, neg)
      hi    <- _Surd.add(re, shift)
    yield Vector(lo, hi)

/** A spire rational as the language's. */
private def qValue(q: Q): _Rational =
  _Rational.of(q.numerator.toBigInt, q.denominator.toBigInt).getOrElse(_Rational.Zero)

/** The poles of `g` in `v` for the prompt (F_0502): under `exact on`, with exact coefficients, the exact roots of
 *  the denominator in lowest terms when every one is exact; otherwise [[poles]]'s `Double` roots.
 *  @param g   the transfer function, resolved
 *  @param v   the frequency variable
 *  @param env the environment: its mode and its budget
 *  @return the poles, or `None` */
private[control] def polesIn(g: _Expression, v: _Variable, env: Environment): Option[Vector[_Value]] =
  exactTfRoots(g, v, env, denominator = true).orElse(poles(g, v))

/** The zeros of `g` in `v` for the prompt, as [[polesIn]] reads the poles. */
private[control] def zerosIn(g: _Expression, v: _Variable, env: Environment): Option[Vector[_Value]] =
  exactTfRoots(g, v, env, denominator = false).orElse(zeros(g, v))

private def exactTfRoots(g: _Expression, v: _Variable, env: Environment, denominator: Boolean): Option[Vector[_Value]] =
  if !env.exactMode then None
  else qRationalCoeffs(g, v).flatMap { (n, d) =>
    val (num, den) = qLowestTerms(n, d)
    exactRootsOfPoly(if denominator then den else num, env.limits(Limit.MaxExactRootWork))
  }
