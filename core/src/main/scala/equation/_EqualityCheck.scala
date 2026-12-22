package it.grypho.scala.leonardo
package equation

import core.*


/** An explicit equality test: `lhs == rhs`.
 *
 *  Always reduces to `_Bool` when both sides are concrete, using the same
 *  tolerance as [[_Equation]] (`|a - b| <= 0.5 * 10^(-env.precision)`).
 *
 *  Unlike [[_Equation]] it is:
 *  - **NOT solvable**: [[_Solve]].eval requires an [[_Equation]], so
 *    `solve(a == b, x)` stays symbolic.  Use `=` to build a solvable relation.
 *  - Still `_ElementWise`: `simplify`/`expand`/`derive` distribute over both
 *    sides, mirroring the [[_Equation]] treatment.
 *
 *  `toString` is `"lhs == rhs"`, which round-trips through the parser.
 *
 *  @param lhs left-hand side expression
 *  @param rhs right-hand side expression
 */
case class _EqualityCheck(lhs: _Expression, rhs: _Expression) extends _ElementWise:
  override def toString: String = s"$lhs == $rhs"
  override def children: List[_Expression] = List(lhs, rhs)
  override def rebuild(c: List[_Expression]): _Expression = _EqualityCheck(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    compareSides(lhs, rhs, env)(_EqualityCheck(_, _)) match
      case Left(_EqualityCheck(l, r)) if identicallyEqual(l, r) => Right(_Bool(true))
      case other                                                => other

  /** Whether two expressions that did not reduce to values are the same expression (F_0435,
   *  Leonardo_Training/L_0104): their difference simplifies to zero, as written or expanded, with F_0292's
   *  like terms and Pythagorean pair -- so `x^2 + 2*x == x*(x + 2)` is `true`.  A difference that does not
   *  vanish proves nothing (a form the passes miss), so the relation then stays undecided rather than
   *  `false`.  **Only scalar algebra is read** (F_0439): the passes treat a product as commutative and a
   *  value as a number, so a side holding a matrix anywhere (`A*B == B*A` with `A` bound to one), an interval,
   *  a distribution or a truth value, or a division by zero (F_0437: `1/0 == 2/0` read both as `0`; F_0452: a
   *  divisor such as `y - y` that simplifies to zero), is left undecided. */
  private def identicallyEqual(l: _Expression, r: _Expression): Boolean =
    def scalarAlgebra(x: _Expression): Boolean = x match
      case _: _MatrixShaped | _: _MatrixProductShaped | _: _MatrixSumShaped | _: matrix._MatrixOperation => false
      case _: _Number | _: _Rational | _: _Surd | _: _Complex | _: _ExactComplex => true
      case _: _Value                                          => false
      case other                                              => other.children.forall(scalarAlgebra)
    // F_0452: a divisor that is or simplifies to zero, through the test the algebraic pass uses
    if !scalarAlgebra(l) || !scalarAlgebra(r) || scalar.holdsZeroDivisor(l) || scalar.holdsZeroDivisor(r) then false
    else
      val d = scalar.Sum(l, scalar.Product(_Rational.literalLike(-1, scalar.Sum(l, r)), r))
      def vanishes(x: _Expression): Boolean = scalar.isZeroLiteral(scalar.simplifyAlgebraic(scalar.simplifyFully(x)))
      vanishes(d) || vanishes(scalar.expand(d))
