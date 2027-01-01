package it.grypho.scala.leonardo
package scalar

import core.*
import scala.math.pow


/** Marker trait for the four scalar binary operations: [[Sum]], [[Product]], [[Ratio]], and [[Power]]. */
trait _Operation extends _Expression


/** The structural hash of a case class, computed once and kept: the same value, without walking the tree again.
 *
 *  The memos of [[derive]] and [[simplify]] look up every node of a tree, so without it each node of a sum of `n`
 *  terms hashes everything below it.  The four operations are enough, since they are what long trees are made of.
 *
 *  The field is written without a lock, as `String` does: two threads can only write the same number.
 */
private[scalar] trait KeptHash extends scala.Product:
  private var kept = 0

  override def hashCode: Int =
    val known = kept
    if known != 0 then known
    else
      val computed = scala.runtime.ScalaRunTime._hashCode(this)
      kept = computed
      computed


/** Reads a symbolic matrix node as a dense `Double` one.
 *
 *  Goes through the `_MatrixShaped` marker rather than `matrix._Matrix`, which `scalar`
 *  cannot see — the same route `_Function.mapMatrixExpr` takes.
 *
 *  Needed because the exact tier stops an exactly-written matrix from collapsing into
 *  the dense carrier: operations here that used to receive a `Right(_MatrixValue)` now get a
 *  `Left(_Matrix)` instead, and the ones that cannot be exact have to demote or they would
 *  silently stop working in exact mode.
 *
 *  @param m the symbolic matrix node
 *  @return the dense matrix, or `None` if any cell is not a real number
 */
private def denseFromShaped(m: _MatrixShaped): Option[_MatrixValue] =
  val ds = m.children.collect { case _Number(d) => d }
  if ds.size == m.children.size then Some(_MatrixValue(m.rows, m.cols, ds.toArray)) else None


/** Whether either operand is an interval: the gate on the interval arms (F_0008). */
private def eitherInterval(a: _Value, b: _Value): Boolean =
  a.isInstanceOf[_Interval] || b.isInstanceOf[_Interval]


/** Addition of two expressions: `a + b`.
 *
 *  Also evaluates concrete matrix operands via `_MatrixValue.add` (conforming dimensions)
 *  and concrete complex-valued operands via `_Complex.add`.  Dimension mismatches stay
 *  symbolic.
 *
 *  @param a left operand
 *  @param b right operand
 */
case class Sum(a: _Expression, b: _Expression) extends _Operation with KeptHash:
  override def toString: String = s"($a + $b)"
  override def children: List[_Expression] = List(a, b)
  override def rebuild(c: List[_Expression]): _Expression = Sum(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    // F_0323: an exact based literal is read as its integer, so it takes the exact arms.
    (a.eval(env).map(_Based.unwrapExact), b.eval(env).map(_Based.unwrapExact)) match
      // F_0248: past the exact tier's budgets the node stays as written, before any BigInt work.
      case (Right(x: _Value), Right(y: _Value)) if overExactBudget(x, y, env, ExactOp.Add) => Left(this)
      // ORDER IS LOAD-BEARING: `_Number` is a widening extractor that also matches a
      // `_Rational` (see core._Number.unapply), so the exact case has to come first or two
      // rationals would be read as Doubles and silently lose their exactness.  A MIXED pair
      // has no case of its own on purpose — it falls through to `_Number` and comes back a
      // `_Number`, which is exactly the promotion lattice's float contagion.
      case (Right(x: _Rational), Right(y: _Rational)) => Right(x.add(y, env.rationalPolicy))
      // F_0502: an exact complex operand, exact beside an exact partner, else the `Double` route.
      case (Right(x: _Value), Right(y: _Value)) if _ExactComplex.involves(x, y) =>
        _ExactComplex.add(x, y, env.rationalPolicy).orElse(_Complex.add(x, y)).toRight(Sum(x, y))
      // F_0231: a surd operand, exact over one radical, else the working-precision rational.
      case (Right(x: _Value), Right(y: _Value)) if _Surd.involves(x, y) =>
        _Surd.combine(x, y, env.workingPrecision)(_Surd.add, _ + _).toRight(this)
      case (Right(_Number(x)), Right(_Number(y))) => Right(_Number(x + y))
      case (Right(x: _MatrixValue), Right(y: _MatrixValue)) =>
        if x.rows == y.rows && x.cols == y.cols then x.add(y).guarded(this) else Left(this)
      // F_0008: an interval operand, outward-rounded; anything without bounds stays symbolic.
      case (Right(av: _Value), Right(bv: _Value)) if eitherInterval(av, bv) =>
        _Interval.add(av, bv, env).toRight(Sum(av, bv))
      // Both operands are concrete: try complex field addition; None → stay symbolic.
      case (Right(av: _Value), Right(bv: _Value)) =>
        _Complex.add(av, bv).toRight(Sum(av, bv))
      case (Right(r: _Value), Left(e)) if readsConstant(r, e) => Sum(r, foldConstants(e, env)).eval(env)   // F_0423
      case (Left(e), Right(r: _Value)) if readsConstant(r, e) => Sum(foldConstants(e, env), r).eval(env)
      case (ra, rb)                               => Left(Sum(ra.toExpression, rb.toExpression))


/** Multiplication of two expressions: `a * b`.
 *
 *  Matrix cases are evaluated before the scalar zero short-circuit (`0 * M` yields the
 *  zero matrix, not `_Number(0)`).  Matrix–matrix uses `_MatrixValue.multiply`;
 *  scalar–matrix uses `_MatrixValue.scale`.  Complex closure is applied when both
 *  operands are concrete values.
 *
 *  @param a left operand
 *  @param b right operand
 */
case class Product(a: _Expression, b: _Expression) extends _Operation with KeptHash:
  override def toString: String = s"($a * $b)"
  override def children: List[_Expression] = List(a, b)
  override def rebuild(c: List[_Expression]): _Expression = Product(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (a.eval(env).map(_Based.unwrapExact), b.eval(env).map(_Based.unwrapExact)) match   // F_0323
      // matrix cases precede the zero short-circuit: 0 * M is the zero MATRIX.
      // `_Number(k)` here also matches an exact scalar, so `2 * A` keeps working in exact
      // mode; exact matrix ENTRIES ride the symbolic `_Matrix` and never reach this arm.
      case (Right(_Number(k)), Right(m: _MatrixValue))      => m.scale(k).guarded(this)
      case (Right(m: _MatrixValue), Right(_Number(k)))      => m.scale(k).guarded(this)
      case (Right(x: _MatrixValue), Right(y: _MatrixValue)) =>
        if x.cols == y.rows then x.multiply(y).guarded(this) else Left(this)
      // Exact tier first — see the ORDER note in Sum.  The exact zero gets its own
      // short-circuit because `_Number(0.0)` matches on the *value*, and returning
      // `_Number(0.0)` for it would demote an exact operand for no reason: nothing about
      // multiplying by zero makes an exact zero less exact.
      case (Right(z: _Rational), _) if z.isZero => Right(z)
      case (_, Right(z: _Rational)) if z.isZero => Right(z)
      case (Right(x: _Value), Right(y: _Value)) if overExactBudget(x, y, env, ExactOp.Multiply) => Left(this)   // F_0248
      case (Right(x: _Rational), Right(y: _Rational)) => Right(x.multiply(y, env.rationalPolicy))
      case (Right(x: _Value), Right(y: _Value)) if _ExactComplex.involves(x, y) =>   // F_0502
        _ExactComplex.multiply(x, y, env.rationalPolicy).orElse(_Complex.mul(x, y)).toRight(Product(x, y))
      case (Right(x: _Value), Right(y: _Value)) if _Surd.involves(x, y) =>
        _Surd.combine(x, y, env.workingPrecision)(_Surd.multiply, _ * _).toRight(this)
      // zero short-circuit for everything scalar or unreducible: 0 * e folds to 0
      case (Right(_Number(0.0)), _) | (_, Right(_Number(0.0))) => Right(_Number(0.0))
      case (Right(_Number(x)), Right(_Number(y)))           => Right(_Number(x * y))
      case (Right(av: _Value), Right(bv: _Value)) if eitherInterval(av, bv) =>
        _Interval.multiply(av, bv, env).toRight(Product(av, bv))
      // Both operands are concrete: try complex field multiplication; None → stay symbolic.
      case (Right(av: _Value), Right(bv: _Value)) =>
        _Complex.mul(av, bv).toRight(Product(av, bv))
      case (Right(r: _Value), Left(e)) if readsConstant(r, e) => Product(r, foldConstants(e, env)).eval(env)   // F_0423
      case (Left(e), Right(r: _Value)) if readsConstant(r, e) => Product(foldConstants(e, env), r).eval(env)
      case (Right(r: _Rational), Left(e)) => Left(withConstantCoefficient(r, e, env).getOrElse(Product(r, e)))
      case (Left(e), Right(r: _Rational)) => Left(withConstantCoefficient(r, e, env).getOrElse(Product(e, r)))
      case (ra, rb) => Left(Product(ra.toExpression, rb.toExpression))

/** An exact number times a closed expression holding a named constant, as one product with the number first and
 *  the numbers it already carries folded in (F_0434, Leonardo_Training/L_0103): under `exact on` `pi` stays a
 *  symbol and `eval` combines two operands, so `2*pi*4*1` kept every factor.  `c*rest`, `rest*c` and `rest/c`
 *  give their coefficient, a unit coefficient drops; a free name, or no constant, leaves the product as written,
 *  so no answer over a variable moves.
 *
 *  @param r   the exact factor
 *  @param e   the unevaluated factor
 *  @param env the environment, for the rational policy
 *  @return the folded product, or `None` where the rule does not apply
 */
private[scalar] def withConstantCoefficient(r: _Rational, e: _Expression, env: Environment): Option[_Expression] =
  if !closedWithConstant(e) then None
  else
    val (c, rest) = constantCoefficient(e, env)
    val k = r.multiply(c, env.rationalPolicy)
    Some(if k == _Rational.One then rest else Product(k, rest))

/** Whether `e`, a closed expression holding a named constant, is to be read at the working precision because
 *  its partner `v` is itself a reading (F_0423, Leonardo_Training/L_0088): a `Double`, or an exact rational the
 *  display shows as a decimal (`shownAsDecimalDigits`, F_0407's test: a working-precision reading of an
 *  irrational).  `sin(1)*pi` was `(0.84147 * pi)` under `exact on`, a reading and a symbol left side by side; it is
 *  now the one number it already was.  A short exact rational beside `pi` keeps the symbol (`pi/2`).
 *
 *  **Only constant arithmetic is read** (F_0450): a function node left in a closed expression is one whose `eval`
 *  declined, at a pole (`tan(pi/2)`, `csc(pi)`), and read at the working precision it became a huge number.  **A
 *  reading has a long denominator** (F_0451): it is a working-precision approximation of an irrational, while a long
 *  numerator over a short denominator is a written fraction, `(2*10^13 + 1)/2`, beside which `pi` stays a symbol. */
private def readsConstant(v: _Value, e: _Expression): Boolean = constantArithmetic(e) && (v match
  case r: _Rational => r.shownAsDecimalDigits.isDefined && r.hasLongDenominator
  case _: _Surd     => false
  case _Number(_)   => true
  case _            => false)

/** A closed expression holding a named constant (F_0434). */
private def closedWithConstant(e: _Expression): Boolean = e.freeVars.isEmpty && containsConstant(e)

/** A closed expression holding a named constant and built only of constants, values and the four operations
 *  (F_0450): no function node, which in a closed expression is one that declined. */
private def constantArithmetic(e: _Expression): Boolean =
  def arithmetic(x: _Expression): Boolean = x match
    case _: _Constant | _: _Value                          => true
    case _: Sum | _: Product | _: Ratio | _: Power         => x.children.forall(arithmetic)
    case _                                                 => false
  closedWithConstant(e) && arithmetic(e)

/** `e` as `(c, rest)` with `e = c·rest`: the exact coefficient of `c*rest`, `rest*c` or `rest/c`, else `1`. */
private def constantCoefficient(e: _Expression, env: Environment): (_Rational, _Expression) = e match
  case Product(c: _Rational, rest) => (c, rest)
  case Product(rest, c: _Rational) => (c, rest)
  case Ratio(rest, c: _Rational) if !c.isZero => (c.reciprocal(env.rationalPolicy).getOrElse(_Rational.One), rest)
  case other => (_Rational.One, other)


/** Division of two expressions: `a / b`.
 *
 *  `x/0` and `0/0` stay symbolic.  `M / k` scales the matrix; `k / M` computes
 *  `k · M⁻¹`; `M / N` computes `M · N⁻¹` (non-invertible or non-conforming → symbolic).
 *  Complex closure applied when both operands are concrete.
 *
 *  @param a numerator
 *  @param b denominator
 */
case class Ratio(a: _Expression, b: _Expression) extends _Operation with KeptHash:
  /** `(a / b)`, the divisor bracketed when its text would regroup ([[core.OperandText]], F_0241). */
  override def toString: String = s"($a / ${OperandText.tight(b.toString, asBase = false)})"
  override def children: List[_Expression] = List(a, b)
  override def rebuild(c: List[_Expression]): _Expression = Ratio(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (a.eval(env).map(_Based.unwrapExact), b.eval(env).map(_Based.unwrapExact)) match   // F_0323
      case (Right(x: _Value), Right(y: _Value)) if overExactBudget(x, y, env, ExactOp.Divide) => Left(this)   // F_0248, F_0256
      // Exact tier first — see the ORDER note in Sum.  A zero denominator is the same
      // domain error as below: `divide` returns None and the node stays symbolic.
      case (Right(x: _Rational), Right(y: _Rational)) =>
        x.divide(y, env.rationalPolicy).toRight(this)
      // F_0502: a zero divisor answers `None` from both routes, so the node stays as written.
      case (Right(x: _Value), Right(y: _Value)) if _ExactComplex.involves(x, y) =>
        _ExactComplex.divide(x, y, env.rationalPolicy).orElse(_Complex.div(x, y)).toRight(Ratio(x, y))
      // A zero divisor answers `None` from both halves (`approximateOp` catches the `Real` division),
      // so the node stays symbolic as for two rationals.
      case (Right(x: _Value), Right(y: _Value)) if _Surd.involves(x, y) =>
        _Surd.combine(x, y, env.workingPrecision)(_Surd.divide, _ / _).toRight(this)
      case (Right(_Number(x)), Right(_Number(y))) =>
        val r = x / y
        // x/0 and 0/0 are domain errors: stay symbolic instead of propagating ±Infinity/NaN
        if !r.isFinite then Left(this) else Right(_Number(r))
      // M / k = (1/k) · M; k = 0 yields non-finite elements → the guard stays symbolic
      case (Right(m: _MatrixValue), Right(_Number(k))) => m.scale(1.0 / k).guarded(this)
      // k / M = k · M⁻¹ (scalar over matrix); singular/non-square → stays symbolic
      case (Right(_Number(k)), Right(m: _MatrixValue)) =>
        m.inverse.map(_.scale(k).guarded(this)).getOrElse(Left(this))
      // M / N = M · N⁻¹ (matrix over matrix); non-invertible or shape mismatch → symbolic
      case (Right(x: _MatrixValue), Right(y: _MatrixValue)) =>
        y.inverse match
          case Some(yi) if x.cols == yi.rows => x.multiply(yi).guarded(this)
          case _                             => Left(this)
      // An exactly-written matrix stays symbolic (see `matrix.Exact`), so these three
      // shapes now arrive as `Left`s.  M / k divides cell by cell and so stays EXACT --
      // `_MatrixShaped` is a core marker, so this needs no scalar -> matrix dependency.
      case (Left(m: _MatrixShaped), Right(k @ _Number(_))) =>
        m.rebuild(m.children.map(c => Ratio(c, k))).eval(env)
      // k / M and M / N both need a matrix inverse, which `scalar` cannot build, so they
      // demote to the dense kernel rather than lose the operation.
      case (Right(_Number(k)), Left(m: _MatrixShaped)) =>
        denseFromShaped(m).flatMap(_.inverse).map(_.scale(k).guarded(this)).getOrElse(Left(this))
      case (Left(x: _MatrixShaped), Left(y: _MatrixShaped)) =>
        (denseFromShaped(x), denseFromShaped(y).flatMap(_.inverse)) match
          case (Some(a), Some(bi)) if a.cols == bi.rows => a.multiply(bi).guarded(this)
          case _                                        => Left(this)
      // An interval divisor containing zero is two rays, not an interval: stays symbolic.
      case (Right(av: _Value), Right(bv: _Value)) if eitherInterval(av, bv) =>
        _Interval.divide(av, bv, env).toRight(Ratio(av, bv))
      // Both operands are concrete: try complex field division; None on non-numeric or zero denominator.
      case (Right(av: _Value), Right(bv: _Value)) =>
        _Complex.div(av, bv).toRight(Ratio(av, bv))
      case (Right(r: _Value), Left(e)) if readsConstant(r, e) => Ratio(r, foldConstants(e, env)).eval(env)   // F_0423
      case (Left(e), Right(r: _Value)) if readsConstant(r, e) => Ratio(foldConstants(e, env), r).eval(env)
      // F_0425: two closed multiples of one constant expression divide to the quotient of their
      // coefficients (`(60*pi)/pi` is `60`, which `acos(1/2)*180/pi` builds)
      // F_0450: constant arithmetic only, so a pole left unevaluated (`tan(pi/2)/tan(pi/2)`) is not divided away
      case (Left(x), Left(y)) if constantArithmetic(x) && constantArithmetic(y) =>
        val ((cx, rx), (cy, ry)) = (constantCoefficient(x, env), constantCoefficient(y, env))
        // F_0438: and only when that expression is not a closed zero, which `Sum` does not fold (`pi - pi`):
        // `(pi - pi)/(pi - pi)` answered `1`.  Its working-precision reading decides, as `gridPointRead` reads
        // a value within `10^(-wp/2)` of a grid point as that point.
        val nonZero = core.realReading(evalNumeric(ry, env))
          .exists(v => v.isFinite && math.abs(v) > math.pow(10, -env.workingPrecision / 2.0))
        if rx == ry && !cy.isZero && nonZero then cx.divide(cy, env.rationalPolicy).toRight(Ratio(x, y))
        else Left(Ratio(x, y))
      case (ra, rb)                               => Left(Ratio(ra.toExpression, rb.toExpression))


/** Exponentiation: `base ^ exp`.
 *
 *  The parser keeps `^` right-associative (`2^3^2 = 2^(3^2)`).  When the real power is
 *  undefined (NaN / infinite), falls back to the principal complex value — so
 *  `(-2)^0.5 = i√2` and `(-8)^(1/3)` is the principal complex cube root.
 *
 *  For a square dense `_MatrixValue` base with an integer exponent, uses binary
 *  exponentiation (`A^0 = I`, `A^-n = (A⁻¹)^n`).  Non-square, non-integer, or negative
 *  power of singular matrix → stays symbolic.
 *
 *  @param base the base expression
 *  @param exp  the exponent expression
 */
case class Power(base: _Expression, exp: _Expression) extends _Operation with KeptHash:
  /** `(base ^ exp)`, each operand bracketed when its text would regroup ([[core.OperandText]],
   *  F_0241): `(-2.0) ^ x` is not `-(2.0 ^ x)`. */
  override def toString: String =
    s"(${OperandText.tight(base.toString, asBase = true)} ^ ${OperandText.tight(exp.toString, asBase = false)})"
  override def children: List[_Expression] = List(base, exp)
  override def rebuild(c: List[_Expression]): _Expression = Power(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (base.eval(env).map(_Based.unwrapExact), exp.eval(env).map(_Based.unwrapExact)) match   // F_0323
      // Exact tier first -- see the ORDER note in Sum.
      case (Right(b: _Rational), Right(e: _Rational)) => ratPow(b, e, env)
      // F_0502: an exact complex to an integer power stays exact; to any other power it takes the `Double` route.
      case (Right(b: _ExactComplex), Right(e: _Rational)) if e.toBigIntExact.exists(_.isValidInt) =>
        _ExactComplex.pow(b, e.toBigIntExact.fold(0)(_.toInt), env.rationalPolicy, env.limits(Limit.MaxExactPowerBits))
          .toRight(this)
      // F_0231: a surd to an integer power is exact; to a fractional one, or anything to a surd
      // power, a positive base leaves through `Real` as every irrational power always did.  A
      // non-positive base falls through to the complex principal value below.
      case (Right(b: _Surd), Right(e: _Rational)) if e.toBigIntExact.exists(_.isValidInt) =>
        _Surd.pow(b, e.toBigIntExact.fold(0)(_.toInt), env.limits(Limit.MaxExactPowerBits)).toRight(this)
      case (Right(b: _Value), Right(e: _Value)) if _Surd.involves(b, e) && _Surd.signum(b).exists(_ > 0) =>
        if powerBits(b, e) > env.limits(Limit.MaxExactExpBits) then Left(this)   // F_0554
        else _Surd.approximateOp(b, e, env.workingPrecision)((rb, re) => expReal(lnReal(rb) * re)).toRight(this)
      case (Right(_Number(b)), Right(_Number(e))) =>
        val r = pow(b, e)
        // A non-finite real result means the real power is undefined: fall back to the
        // principal complex value ((negative)^fractional → complex; 0^negative → still
        // undefined, so _Complex.pow returns None and we stay symbolic as before).
        if !r.isFinite then
          _Complex.pow(_Number(b), _Number(e)).toRight(this)
        else Right(_Number(r))
      // Square dense matrix raised to an integer power: A^n by binary exponentiation
      // (A^0 = I, A^-n = (A⁻¹)^n). Non-square, non-integer exponent, or a singular base
      // under a negative power → stay symbolic. Precedes the generic _Value case because
      // _MatrixValue is itself a _Value and would otherwise hit the complex fallback.
      // An exact exponent arrives here too: the widening `_Number` reads a `_Rational`, so in
      // exact mode `A^2` keeps matrix power (a separate `_Rational` arm after this one was
      // unreachable, F_0213).  Exact matrix ENTRIES ride the symbolic `_Matrix`.
      case (Right(m: _MatrixValue), Right(RuleValue(e))) =>   // whole at the working precision (F_0464)
        matrixPower(m, e).getOrElse(Left(this))
      // A matrix with exact entries stays a symbolic `_Matrix` rather than collapsing, so it
      // arrives here as a `Left`.  Every cell exact and the matrix square: the power is taken over
      // an exact field (F_0227, F_0231), held to `MaxExactPowerBits` and `MaxExactReductionWork`
      // and declined past them (F_0249), and the node rebuilt with the exact cells.
      // A mixed literal is inexact and is read as dense -- demoting beats losing `A^n`.
      case (Left(m: _MatrixShaped), Right(RuleValue(e))) if exactSquare(m) =>
        exactMatrixPower(m, e, env).getOrElse(Left(this))
      case (Left(m: _MatrixShaped), Right(RuleValue(e))) =>
        denseFromShaped(m) match
          case Some(mv) => matrixPower(mv, e).getOrElse(Left(this))
          // F_0409: a cell that is no number -- a free name, a symbolic constant under `exact on`.
          case None     => symbolicMatrixPower(m, e, env).getOrElse(Left(this))
      case (Right(bv: _Value), Right(ev: _Value)) if eitherInterval(bv, ev) =>
        _Interval.power(bv, ev, env).toRight(Power(bv, ev))
      // Both operands are concrete: try principal complex power; None → stay symbolic.
      case (Right(bv: _Value), Right(ev: _Value)) =>
        _Complex.pow(bv, ev).toRight(Power(bv, ev))
      case (rb, re)                               => Left(Power(rb.toExpression, re.toExpression))

  /** Raises an exact rational to an exact rational power.
   *
   *  Integer exponents are closed over the rationals and stay exact — including negative
   *  ones, which invert.  A fractional exponent is not closed (`2^(1/2)` is irrational), so
   *  it is evaluated and re-approximated to the working precision, which is the documented
   *  behaviour for every operation outside the exact set.  A non-finite real result falls
   *  back to the principal complex value exactly as the `Double` path does.
   *
   *  @param b   the exact base
   *  @param e   the exact exponent
   *  @param env supplies the working precision and the reduction policy
   *  @return the reduced power, or `Left(this)` when the result is undefined
   */
  private def ratPow(b: _Rational, e: _Rational, env: Environment): Either[_Expression, _Value] =
    e.toBigIntExact.filter(_.isValidInt) match
      case Some(k) => b.pow(k.toInt, env.rationalPolicy, env.limits(Limit.MaxExactPowerBits))
                        .toRight(this)
      // F_0231: a half-integer power of a non-negative rational is a surd, `b^(k/2) = (√b)^k`,
      // exact, where it used to be a working-precision rational.
      case None if b.signum >= 0 && halfInteger(e) =>
        halfNumerator(e).flatMap(k => _Surd.sqrtOf(b).flatMap(_Surd.pow(_, k, env.limits(Limit.MaxExactPowerBits))))
          .toRight(this)
      // F_0502: a negative base whose root is rational, `(-r²)^(k/2) = (r·i)^k`, the principal value, exact.
      case None if b.signum < 0 && halfInteger(e) && imaginaryRoot(b).isDefined =>
        (for root <- imaginaryRoot(b); k <- halfNumerator(e)
             p <- _ExactComplex.pow(_ExactComplex.of(_Rational.Zero, root), k, env.rationalPolicy,
                                    env.limits(Limit.MaxExactPowerBits))
         yield p).toRight(this)
      case None    => fractionalPow(b, e, env)

  /** The rational `r` with `r² = −b`, for a negative `b` whose square root is rational (F_0502). */
  private def imaginaryRoot(b: _Rational): Option[_Rational] =
    _Surd.sqrtOf(b.negate).collect { case r: _Rational => r }

  /** Whether `e` is `k/2` with `k` odd: its reduced denominator is 2. */
  private def halfInteger(e: _Rational): Boolean =
    e.multiply(_Rational(2)).toBigIntExact.isDefined

  /** The `k` of a half-integer `k/2`, when it fits an `Int`. */
  private def halfNumerator(e: _Rational): Option[Int] =
    e.multiply(_Rational(2)).toBigIntExact.filter(_.isValidInt).map(_.toInt)

  /** A rational base to a genuinely fractional power.
   *
   *  Not closed over the rationals — `2^(1/2)` is irrational — so it is computed and
   *  re-approximated to the working precision, like every transcendental.  A positive base
   *  goes through spire's `Real`, which is what lets a high working precision
   *  mean something here; a negative base with a fractional exponent is the complex case and
   *  keeps the `Double` route, which owns the principal-value fallback.
   *
   *  @param b   the exact base
   *  @param e   the exact, non-integer exponent
   *  @param env supplies the working precision
   *  @return the power at the working precision, or `Left(this)` when undefined
   */
  private def fractionalPow(b: _Rational, e: _Rational, env: Environment): Either[_Expression, _Value] =
    def viaDouble: Either[_Expression, _Value] =
      val r = pow(b.toDouble, e.toDouble)
      if !r.isFinite then
        _Complex.pow(_Number(b.toDouble), _Number(e.toDouble)).toRight(this)
      else _Rational.fromApproximation(r, env.workingPrecision).toRight(this)

    if b.signum <= 0 || env.workingPrecision <= _Rational.DoubleReliableDigits then viaDouble
    // Past the budget (F_0554) it stays as written: a base within 1e-16 of 1 is 1 to a `Double`, which would answer 1
    // for a power of thousands of digits (F_0556).
    else if powerBits(b, e) > env.limits(Limit.MaxExactExpBits) then Left(this)
    else exactPow(b, e, env.workingPrecision).map(Right(_)).getOrElse(viaDouble)

  /** Raises a square dense matrix to an integer power `e`.
   *
   *  Returns `None` (→ stay symbolic) when the base is non-square, `e` is not a whole
   *  number, or `e < 0` with a singular base.
   *
   *  @param m the square dense matrix base
   *  @param e the exponent (must be an integer when this is called)
   *  @return `Some(Right(_MatrixValue))` on success, `None` to stay symbolic
   */
  private def matrixPower(m: _MatrixValue, e: Double): Option[Either[_Expression, _Value]] =
    /* 2^62: `toLong` and its negation are exact below it. */
    val MaxMatrixExponent = 4.611686018427387904e18
    // Past 2^62 `toLong` saturates and `-k` can overflow, so `A^(-1e19)` became the identity
    // (F_0197); such a power stays symbolic.
    if m.rows != m.cols || e.isInfinite || e != math.floor(e) || math.abs(e) > MaxMatrixExponent then None
    else
      val k = e.toLong
      if k >= 0 then Some(powInt(m, k).guarded(this))
      else m.inverse.map(inv => powInt(inv, -k).guarded(this))

  /** `m^e` over the rationals when `m` is square with every cell exact and `e` whole (F_0227);
   *  `None` otherwise, or for a singular base to a negative power, or past
   *  `Limit.MaxExactPowerBits` / `Limit.MaxExactReductionWork` (F_0249).  The caller then leaves
   *  the node unevaluated: the dense path is not tried for an exact matrix, which it would demote
   *  (this comment said the opposite until F_0252).
   *
   *  @param m   the exact square matrix node
   *  @param e   the exponent
   *  @param env supplies the reduction policy and the size budget
   *  @return the exact power, rebuilt on `m`'s own node */
  private def exactMatrixPower(m: _MatrixShaped, e: Double, env: Environment): Option[Either[_Expression, _Value]] =
    val MaxMatrixExponent = 4.611686018427387904e18   // the dense path's bound, for the same reason
    if !Whole.isWhole(e) || math.abs(e) > MaxMatrixExponent then None
    else
      // F_0231 Decision B: over Q, or over Q(√d) when the surd cells share one radical.
      overExactField(m.children.toVector, env.workingPrecision, env.rationalPolicy, ExactBudget.of(env.limits))(
        [T] => (f: ExactField[T], c: Vector[T]) =>
          fieldMatrixPower(f, c, m.rows, e.toLong, env.limits(Limit.MaxExactPowerBits),
                           env.limits(Limit.MaxExactReductionWork)).map(_.map(f.toValue))
      ).flatten.map(c => Left(m.rebuild(c.toList)))

  /** `m^e` for a square matrix with a cell that is no number, `e` whole in `0 ..
   *  Limit.MaxExpandPower` (F_0409); `None` otherwise, past `Limit.MaxSymbolicDim` rows, or when a
   *  cell's expansion is refused or too deep.
   *
   *  `[[x, 1], [1, 2]]^2` stayed as written while `[[x, 1], [1, 2]] * [[x, 1], [1, 2]]` answered.
   *  Binary exponentiation over the cells, each product cell `Σₖ aᵢₖ·bₖⱼ` evaluated, expanded and
   *  simplified in the matrix's tier, so the cells are polynomials (`x^2 + 1`) rather than a nest of
   *  products and their size is held by `expand`'s own budget.  The exponent cap is `expand`'s
   *  power cap: a symbolic power of a matrix grows as `(a + b)^n` does.  **A negative power stays
   *  unevaluated**: the cofactor inverse lives in `matrix`, which `scalar` cannot import, and
   *  `inv(A)^n` is the spelling that reaches it.
   *
   *  @param m   the square matrix node
   *  @param e   the exponent
   *  @param env supplies the budgets and the tier
   *  @return the power, rebuilt on `m`'s own node */
  private def symbolicMatrixPower(m: _MatrixShaped, e: Double, env: Environment): Option[Either[_Expression, _Value]] =
    val n = m.rows
    if m.cols != n || n > env.limits(Limit.MaxSymbolicDim) || !Whole.isWhole(e) || e < 0 ||
       e > env.limits(Limit.MaxExpandPower) then None
    else
      val exact = _Rational.containsExactIn(m, env)
      def cell(raw: _Expression): Option[_Expression] =
        val (expanded, refusal) = expandReporting(raw.eval(env).toExpression, env.limits)
        val c = simplifyFullyInTier(expanded, exact)
        Option.when(refusal.isEmpty && !tooDeep(c))(c)
      // Stops at the first refused cell: the cells of one product grow alike, so the rest would only
      // spend the expansion budget again before refusing too.
      def times(a: Vector[_Expression], b: Vector[_Expression]): Option[Vector[_Expression]] =
        (0 until n * n).foldLeft(Option(Vector.empty[_Expression])) { (acc, idx) =>
          acc.flatMap { done =>
            val (i, j) = (idx / n, idx % n)
            cell((0 until n).map(k => Product(a(i * n + k), b(k * n + j)): _Expression).reduce(Sum(_, _))).map(done :+ _)
          }
        }
      @annotation.tailrec
      def loop(result: Vector[_Expression], factor: Vector[_Expression], k: Long): Option[Vector[_Expression]] =
        val next = if (k & 1L) == 1L then times(result, factor) else Some(result)
        next match
          case Some(r) if k > 1 => times(factor, factor) match
            case Some(f) => loop(r, f, k >> 1)
            case None    => None
          case other            => other
      val k = e.toLong
      if k == 1 then Some(Left(m))
      else
        val identity = Vector.tabulate(n * n)(i => _Rational.literalLike(if i / n == i % n then 1 else 0, m, env): _Expression)
        if k == 0 then Some(m.rebuild(identity.toList).eval(env))
        else loop(identity, m.children.toVector, k).map(c => m.rebuild(c.toList).eval(env))

  /** Whether `m` is square with every cell exact: the operand [[exactMatrixPower]] takes. */
  private def exactSquare(m: _MatrixShaped): Boolean =
    m.rows == m.cols && m.children.nonEmpty && m.children.forall(_Surd.isExact)

  /** Binary exponentiation for a positive or zero integer power; `k = 0` yields the identity.
   *
   *  @param m the matrix to raise to the power
   *  @param k the non-negative integer exponent
   *  @return `m^k` computed via repeated squaring
   */
  private def powInt(m: _MatrixValue, k: Long): _MatrixValue =
    var result = _MatrixValue.identity(m.rows)
    var factor = m
    var n      = k
    while n > 0 do
      if (n & 1L) == 1L then result = result.multiply(factor)
      n >>= 1
      if n > 0 then factor = factor.multiply(factor)
    result


/** Whether an exact `+ − × ÷` on `x` and `y` would pass the exact tier's budgets (F_0248),
 *  estimated before any `BigInt` work from the unreduced result `n/d` the operation builds: its
 *  size, `max(bits n, bits d)`, against [[core.Limit.MaxExactOperandBits]], and the gcd that
 *  reduces it, `bits n · bits d`, against [[core.Limit.MaxExactReductionWork]] -- measured, the
 *  reduction is what costs.  **The estimate is per operation** (F_0256): a quotient's denominator
 *  holds the divisor's numerator, so `a/b` of two large integers reduces by `gcd(a, b)` although
 *  each operand has a one-bit denominator -- sized as a product it took 23 s on the JVM inside the
 *  budget; a sum is `max + 1` bits, not a product's `bx + by`.  On F_0248's measured cases (two
 *  integers, two fractions multiplied) the estimate is unchanged.  `false` unless both operands are
 *  exact, so the `Double`, complex and matrix arms are untouched.
 *
 *  @param x   the left operand
 *  @param y   the right operand
 *  @param env the environment, whose limits hold the budgets
 *  @param op  the operation about to run
 *  @return whether the operation should stay unevaluated
 */
private[scalar] def overExactBudget(x: _Value, y: _Value, env: Environment, op: ExactOp): Boolean =
  (exactSize(x), exactSize(y)) match
    case (Some((nx, dx)), Some((ny, dy))) =>
      val (n, d) = exactResultBits(op, nx, dx, ny, dy)   // the one estimate the field kernels share (F_0264)
      math.max(n, d) > env.limits(Limit.MaxExactOperandBits) || n * d > env.limits(Limit.MaxExactReductionWork)
    case _ => false

/** An exact value's numerator and denominator size, in bits: a rational's two parts; a surd's
 *  larger part plus its radicand, and the larger of its parts' denominators.  `None` for a value
 *  that is not exact. */
private def exactSize(v: _Value): Option[(Long, Long)] = v match
  case r: _Rational => Some((r.num.bitLength.toLong.max(1L), r.den.bitLength.toLong))
  case s: _Surd     =>
    Some((math.max(s.a.maxBitLength, s.b.maxBitLength).toLong + s.d.bitLength,
          math.max(s.a.den.bitLength, s.b.den.bitLength).toLong))
  // F_0502: the larger of the parts, as a surd's are counted
  case c: _ExactComplex =>
    Some((math.max(c.re.num.bitLength, c.im.num.bitLength).toLong.max(1L),
          math.max(c.re.den.bitLength, c.im.den.bitLength).toLong))
  case _            => None
