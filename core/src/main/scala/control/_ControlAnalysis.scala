package it.grypho.scala.leonardo
package control

import core.*
import scalar.*
import matrix._Matrix
import spire.math.Rational as Q


/** The analysis and conversion functions at the prompt (F_0092): `tfpoles`, `tfzeros`,
 *  `isStable`, `isStableDiscrete` and `c2d`, each a thin node over the library function of the
 *  same meaning, so the prompt and Scala cannot disagree. `stateSpace(A, B, C, D)` needs no node:
 *  the parser builds the `1×4` row directly, which *is* the model.
 *
 *  **The prompt names differ from the Scala ones where a collision forced it** (Decision A):
 *  `zeros(r, c)` is the zero-matrix constructor, so the pair is `tfpoles`/`tfzeros` — the `tf`
 *  prefix the grammar uses as a disambiguator, MATLAB's family prefix. Renaming the published
 *  Scala `poles`/`zeros` would be a binary break for a spelling, so they stay.
 *
 *  Each node reads `G` with the session's bound parameters substituted **except the frequency
 *  variable itself**: `a := 2` makes `tfpoles(1/(s + a), s)` answer `-2`, while a stray
 *  `s := 3` must not turn `G` into a number.
 */

/** `G` with every bound name but `v` replaced by its value, then evaluated with no bindings at
 *  all — so a nested node such as `arx2tf(…)` or `feedback(…)` folds to its rational, while
 *  `v` stays free even when the session happens to bind it. */
private[control] def resolved(g: _Expression, v: _Variable, env: Environment): _Expression =
  val bound = substitute(g, (g.freeVars - v.variable).flatMap(n => env.get(n).map(value => n -> (value: _Expression))).toMap)
  bound.eval(new Environment(env.precision, Map(), env.symmetricLogic, env.semantics, env.workingPrecision, env.limits,
                             env.exactMode)).toExpression

/** Whether `G` provably has no poles (`denominator`) or no zeros (`!denominator`): that side of
 *  the fraction is a constant in lowest terms. Read here, not from [[poles]], whose `None` for a
 *  constant means "no roots to find" — and changing that would make [[isStable]] call an
 *  improper polynomial `G` vacuously stable. */
private def provablyNone(g: _Expression, v: _Variable, denominator: Boolean): Boolean =
  coeffsOf(g, v).exists((num, den) => degreeOf(if denominator then den else num) <= 0)

/** Why the roots of `G` in `v` are not available: not a rational function with numeric
 *  coefficients, or roots the root finder could not resolve. */
private def rootsDecline(g: _Expression, v: _Variable): String =
  if rationalCoeffs(g, v).isEmpty then
    s"the argument is not a rational function of ${v.variable} with numeric coefficients"
  else s"its roots in ${v.variable} could not be resolved"

/** Roots as the answer: a `1×n` row sorted by real then imaginary part (so the printed answer is
 *  reproducible whatever order the root finder returns), or `false` for provably none — the
 *  `stationary`/`singularities` convention, since a matrix cannot have zero columns. */
private def rootsRow(rs: Vector[_Value]): Either[_Expression, _Value] =
  // `core.rootOrder` since F_0230, shared with `eigen`, `eig` and `jordan`.
  if rs.isEmpty then Right(_Bool(false))
  else Left(_Matrix(1, rs.size, rs.sortBy(rootOrder)))


/** `tfpoles(G, s)` — the poles of `G`, [[poles]] at the prompt (F_0092 Decision A).
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children` (the `_Series` convention) */
case class _TfPoles(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"tfpoles($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _TfPoles(c.head, v)
  override def eval(env: Environment): Either[_Expression, _Value] =
    val b = resolved(g, v, env)
    if provablyNone(b, v, denominator = true) then Right(_Bool(false))
    else poles(b, v).map(rootsRow).getOrElse(Left(this))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    Option.when(eval(env) == Left(this))(rootsDecline(resolved(g, v, env), v))


/** `tfzeros(G, s)` — the zeros of `G`, [[zeros]] at the prompt; `tfzeros` because `zeros(r, c)`
 *  is the zero-matrix constructor (F_0092 Decision A).
 *  @param g the transfer function
 *  @param v the frequency variable */
case class _TfZeros(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"tfzeros($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _TfZeros(c.head, v)
  override def eval(env: Environment): Either[_Expression, _Value] =
    val b = resolved(g, v, env)
    if provablyNone(b, v, denominator = false) then Right(_Bool(false))
    else zeros(b, v).map(rootsRow).getOrElse(Left(this))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    Option.when(eval(env) == Left(this))(rootsDecline(resolved(g, v, env), v))


/** `routhTable(G, s)` -- the Routh array of `G`'s denominator, [[routhTable]] at the prompt
 *  (F_0139), under the Scala name: `routh` shipped as a free variable name in 3.8 and stays one.
 *
 *  A matrix whose rows are the array's, from the highest power down, each padded with zeros to
 *  the width of the first: the zeros are the entries a hand-built table leaves blank.  The
 *  degenerate cases are shown, not repaired, as [[routhTable]] keeps them -- an exhausted row is
 *  the last row, since a zero row is itself the diagnostic.  [[isStable]] still decides from
 *  the poles, for the reason its note gives; this node is for reading the table.
 *
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children` */
case class _Routh(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"routhTable($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _Routh(c.head, v)
  override def eval(env: Environment): Either[_Expression, _Value] =
    val b = resolved(g, v, env)
    // Exact coefficients give an exact table (F_0487), a matrix of exact cells; else the Double one.
    routhTableExact(b, v).filter(_.nonEmpty) match
      case Some(rows) =>
        val width = rows.map(_.size).max
        Left(_Matrix(rows.size, width, rows.flatMap(_.padTo(width, Q.zero)).map(exactQ)))
      case None =>
        routhTable(b, v).filter(_.nonEmpty).map { rows =>
          val width = rows.map(_.size).max
          _MatrixValue(rows.size, width, rows.flatMap(_.padTo(width, 0.0)).toArray)
        }.toRight(this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    Option.when(eval(env) == Left(this))(rootsDecline(resolved(g, v, env), v))


/** `isStable(G, s)` or `isStableDiscrete(G, z)` — [[isStable]] / [[isStableDiscrete]] at the
 *  prompt (F_0092 Decision B: the Scala names, a predicate named as a question). Strict in both:
 *  a pole on the imaginary axis, or on the unit circle, is not stable.
 *  @param g        the transfer function
 *  @param v        the frequency variable
 *  @param discrete whether to test the unit circle rather than the left half-plane */
case class _IsStable(g: _Expression, v: _Variable, discrete: Boolean = false) extends _Expression:
  override def toString: String = s"${if discrete then "isStableDiscrete" else "isStable"}($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _IsStable(c.head, v, discrete)

  private def verdict(env: Environment): Option[Boolean] =
    val b = resolved(g, v, env)
    if discrete then isStableDiscrete(b, v) else isStable(b, v)

  override def eval(env: Environment): Either[_Expression, _Value] =
    verdict(env).map(ok => _Bool(ok)).toRight(this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    Option.when(verdict(env).isEmpty)(rootsDecline(resolved(g, v, env), v))


/** `c2d(G, s, z, Ts, method)` — [[c2d]] at the prompt (F_0092, F_0009). The method is a slot
 *  word — `zoh`, `tustin`, `foh`, `impulse`, `matched`, `forward` or `backward` — always
 *  written and **not reserved** (the `rk45`/`pbfgs` precedent), because the same plant
 *  discretised two ways has different discrete poles.  `tustin` alone may be followed by a
 *  prewarp frequency, [[c2dPrewarped]].
 *  @param g       the continuous transfer function
 *  @param s       the continuous frequency variable
 *  @param z       the discrete variable of the result
 *  @param ts      the sample period, a positive number
 *  @param method  the method
 *  @param prewarp the frequency Tustin is prewarped at, when given
 *
 *  A `core._Rewrites` (F_0487): notation for the rational it evaluates into, so `limit` reads that rational. */
case class _C2d(g: _Expression, s: _Variable, z: _Variable, ts: _Expression, method: DiscretisationMethod,
                prewarp: Option[_Expression] = None) extends _Rewrites:
  override def toString: String =
    s"c2d($g, $s, $z, $ts, ${DiscretisationMethod.keyword(method)}${prewarp.fold("")(w => s", $w")})"
  override def children: List[_Expression] = List(g, ts) ++ prewarp.toList
  override def rebuild(c: List[_Expression]): _Expression =
    _C2d(c.head, s, z, c(1), method, prewarp.map(_ => c(2)))

  /** A positive finite number, when `e` evaluates to one. */
  private def positive(e: _Expression, env: Environment): Option[Double] =
    e.eval(env) match
      case Right(_Number(d)) if d > 0 && d.isFinite => Some(d)
      case _                                        => None

  /** The discretisation, or `None`. */
  private def converted(t: Double, env: Environment): Option[_Expression] =
    val plant = resolved(g, s, env)
    // An exact period substitutes exactly (F_0487): tustin, forward and backward of an exact plant answer exactly.
    val exactPeriod = ts.eval(env) match
      case Right(r: _Rational) if r.num.signum > 0 => Some(Q(r.num, r.den))
      case _                                       => None
    prewarp match
      case None if exactPeriod.isDefined && substitutes(method) =>
        Some(c2dBySubstitution(plant, s, z, exactPeriod.get, method))
      case None    => c2d(plant, s, z, t, method)
      case Some(w) => positive(w, env).flatMap(c2dPrewarped(plant, s, z, t, _))

  override def eval(env: Environment): Either[_Expression, _Value] =
    positive(ts, env).flatMap(converted(_, env)) match
      case Some(v: _Value) => Right(v)
      case Some(e)         => Left(e)
      case None            => Left(this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    positive(ts, env) match
      case None => Some("the sample period must be a positive number")
      case Some(t) =>
        Option.when(converted(t, env).isEmpty)((method, prewarp) match
          case (_, Some(_)) =>
            "the prewarp frequency w must be a positive number with w*Ts/2 below pi/2, and the substitution must fold to a rational function of " + z.variable
          case (Zoh, _) => "the zero-order-hold equivalent did not close: it needs the inverse Laplace and z-transform tiers to handle the plant"
          case (Foh, _) => "the first-order-hold equivalent did not close: it needs the inverse Laplace and z-transform tiers to handle the plant"
          case (ImpulseInvariant, _) =>
            "impulse invariance needs a strictly proper plant (no direct feedthrough) whose impulse response the inverse Laplace and z-transform tiers can handle"
          case (MatchedPoleZero, _) =>
            "matched pole-zero needs a proper plant with numeric poles and zeros, and a gain that can be matched at low frequency"
          case _ => s"the ${DiscretisationMethod.keyword(method)} substitution did not fold to a rational function of " + z.variable)
