package it.grypho.scala.leonardo
package scalar

import core.*


/** Polynomial normalization in a single variable.
 *
 *  This is the like-term collection that [[simplify]] deliberately does not attempt
 *  (see `Simplify.scala`).  It is the prerequisite of the equation solver: a linear
 *  equation is solvable exactly when its lhs - rhs collects to a degree-1 coefficient
 *  vector.
 *
 *  [[collect]] extracts the dense coefficient list of `e` as a polynomial in `v`,
 *  returning `Some(Vector(c0, c1, ..., cn))` with `e = c0 + c1*v + ... + cn*v^n`, each
 *  `ci` free of `v` and simplified.  Sums zip-add coefficient vectors, products
 *  convolve them, constant denominators divide through, and positive literal integer
 *  powers (capped at 20 like [[expand]]) are expanded by repeated convolution.
 *  Forms that are not polynomial in `v` -- `sin(v)`, `1/v`, `2^v`, a non-integer
 *  power -- yield `None`.
 *
 *  Coefficients are normalized in `v` only: a coefficient like `(a + 2a)` stays as
 *  [[simplify]] leaves it; recursive multivariate normal form is out of scope.
 *
 *  [[normalize]] rebuilds the collected polynomial as `c0 + c1*v + c2*v^2 + ...`
 *  (zero terms dropped, unit coefficients elided), so `10x - 2x` becomes `8x`
 *  regardless of tree shape.  Non-polynomial expressions are returned unchanged,
 *  and `_ElementWise` containers (matrices, equations) normalize per element/side.
 *
 *  **Fixed, not a `core.Limit`** (F_0124 phase C): `collect` takes no environment and is read
 *  by a dozen tiers as the definition of "a polynomial in `v`", so a per-call value would let
 *  two tiers disagree about what a polynomial is.
 */
private val MaxPowerExpansion = 20

/** Extracts the dense coefficient vector of `e` as a polynomial in `v`.
 *
 *  Returns `Some(Vector(c0, c1, ..., cn))` where `e = c0 + c1*v + ... + cn*v^n` and
 *  every `ci` is free of `v`.  Returns `None` when `e` is not polynomial in `v`
 *  (e.g. `sin(v)`, `1/v`, `2^v`, a fractional power).
 *
 *  @param e the expression to analyse
 *  @param v the polynomial variable
 *  @return `Some` coefficient vector (length = degree + 1) or `None` for non-polynomial shapes
 */
def collect(e: _Expression, v: _Variable): Option[Vector[_Expression]] =
  // The padding zero and the unit coefficient are synthesised, so they must join the tier of
  // the expression being collected.  Hard-coded `_Number`s here would demote every
  // coefficient the moment they were summed in, and the exact tier would never reach any
  // caller of `collect` -- which is most of the solver.
  val zero: _Expression = _Rational.literalLike(0, e)
  val one:  _Expression = _Rational.literalLike(1, e)

  def add(a: Vector[_Expression], b: Vector[_Expression]): Vector[_Expression] =
    a.zipAll(b, zero, zero).map((p, q) => Sum(p, q))

  def mul(a: Vector[_Expression], b: Vector[_Expression]): Vector[_Expression] =
    val out = Array.fill[_Expression](a.size + b.size - 1)(zero)
    for i <- a.indices; j <- b.indices do
      out(i + j) = Sum(out(i + j), Product(a(i), b(j)))
    out.toVector

  def loop(e: _Expression): Option[Vector[_Expression]] = e match
    case _ if !dependsOn(e, v)                    => Some(Vector(e))
    case x: _Variable if x.variable == v.variable => Some(Vector(zero, one))
    case Sum(a, b)                                => for ca <- loop(a); cb <- loop(b) yield add(ca, cb)
    case Product(a, b)                            => for ca <- loop(a); cb <- loop(b) yield mul(ca, cb)
    case Ratio(a, b) if !dependsOn(b, v)          => loop(a).map(_.map(c => Ratio(c, b)))
    case Power(_, RuleValue(0.0))                 => Some(Vector(one))
    case Power(a, RuleValue(n)) if n >= 1 && n == n.toInt && n <= MaxPowerExpansion =>
      loop(a).map(ca => (1 until n.toInt).foldLeft(ca)((acc, _) => mul(acc, ca)))
    case _                                        => None   // sin(v), 1/v, 2^v, v^2.5, ...

  loop(e).map(cs => trimTrailingZeros(cs.map(simplifyFully)))

/** Drops trailing zero coefficients; always returns at least a single zero. */
private def trimTrailingZeros(cs: Vector[_Expression]): Vector[_Expression] =
  // Tested by VALUE, not by `!= _Number(0)`: an exact zero is a different object of a
  // different type, so the identity comparison would leave exact trailing zeros in place.
  val last = cs.lastIndexWhere(c => !isZeroLiteral(c))
  if last < 0 then Vector(cs.headOption.getOrElse(_Number(0))) else cs.take(last + 1)

/** Whether `e` is a literal zero in either numeric tier.
 *
 *  `_Number` is a widening extractor, so this one pattern covers the exact zero too.  Every
 *  test of a SIMPLIFIED value for zero goes through here, never `== _Number(0)`: since
 *  F_0073 `simplify` returns an exact zero for exact input, and the identity comparison
 *  misses it -- a singular exact system then divides by zero instead of declining.
 */
private[leonardo] def isZeroLiteral(e: _Expression): Boolean = e match
  case RuleValue(0.0) => true   // an exact value at the working precision (F_0464)
  case _            => false

/** Whether `e` is a literal one in either numeric tier; the [[isZeroLiteral]] reasoning. */
private[leonardo] def isOneLiteral(e: _Expression): Boolean = e match
  case RuleValue(1.0) => true   // an exact value at the working precision (F_0464)
  case _            => false

/** Rebuilds `e` as a sum of like terms collected as a polynomial in `v`.
 *
 *  Non-polynomial expressions (where [[collect]] returns `None`) are returned unchanged.
 *  `_ElementWise` containers (matrix literals, equations) are processed element-wise.
 *
 *  @param e the expression to normalise
 *  @param v the polynomial variable
 *  @return the equivalent expression with like terms folded (e.g. `10x - 2x` becomes `8x`)
 */
def normalize(e: _Expression, v: _Variable): _Expression = e match
  // element-wise containers (matrices, matrix sums, transpose, equations):
  // normalize each element / each side
  case ew: _ElementWise => ew.rebuild(ew.children.map(normalize(_, v)))
  case _ =>
    collect(e, v) match
      case None => e   // not polynomial in v: unchanged
      case Some(cs) =>
        // Exponents and the zero in the input's tier (F_0210): `x^2.0` in an exact polynomial.
        // Content only: `normalize` has no environment.
        def lit(n: Int): _Value = _Rational.literalLike(n, e)
        val terms = cs.zipWithIndex.flatMap { (c, k) =>
          if isZeroLiteral(c) then None
          else Some(k match
            case 0 => c
            case 1 => if isOneLiteral(c) then v else Product(c, v)
            case _ => if isOneLiteral(c) then Power(v, lit(k))
                      else Product(c, Power(v, lit(k))))
        }
        if terms.isEmpty then lit(0) else terms.reduceLeft(Sum(_, _))
