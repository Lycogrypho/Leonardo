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
    else polesIn(b, v, env).map(rootsRow).getOrElse(Left(this))   // exact under `exact on` (F_0502)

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
    else zerosIn(b, v, env).map(rootsRow).getOrElse(Left(this))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    Option.when(eval(env) == Left(this))(rootsDecline(resolved(g, v, env), v))


/** `damp(G, s)` -- each pole of `G` with its damping ratio and natural frequency (F_0501), MATLAB's
 *  `damp` at the prompt.
 *
 *  An `n×3` matrix whose rows are `[p, ζ, ωn]`, the poles in [[_TfPoles]]'s order, with
 *  `ζ = −Re(p)/|p|` and `ωn = |p|` computed by the `re` and `abs` nodes, so a pole keeps its tier.
 *  No poles is `false`, `tfpoles`'s convention.  **A pole at the origin declines the whole call**:
 *  its ratio is `0/0`, and MATLAB's `−1` there is an artefact of `−cos(angle(0))`, not a value.
 *  Continuous time only: a discrete pole's ratio needs the sample time.
 *
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children` (the `_Series` convention) */
case class _Damp(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"damp($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _Damp(c.head, v)

  /** The poles of the resolved `G`: `Some(empty)` for provably none, `None` when unavailable. */
  private def polesOf(env: Environment): Option[Vector[_Value]] =
    val b = resolved(g, v, env)
    if provablyNone(b, v, denominator = true) then Some(Vector.empty)
    else polesIn(b, v, env).map(_.sortBy(rootOrder))

  private def atOrigin(p: _Value): Boolean = _Complex.parts(p).contains((0.0, 0.0))

  /** `[p, ζ, ωn]` for one pole off the origin, or `None` when a part does not evaluate. */
  private def row(p: _Value, env: Environment): Option[Vector[_Expression]] =
    (Re(p).eval(env), Abs(p).eval(env)) match
      case (Right(re: _Rational), Right(wn: _Rational)) => re.negate.divide(wn).map(z => Vector(p, z, wn))
      // F_0502: an exact complex pole has a surd modulus, and its ratio `−re/|p|` stays a surd
      case (Right(re: _Rational), Right(wn: _Surd)) =>
        Ratio(re.negate, wn).eval(env).toOption.map(z => Vector(p, z, wn))
      // F_0528: a real surd pole, `−2 ± √2`, has a surd part and modulus; their ratio is exact too
      case (Right(re), Right(wn)) if _Surd.isExact(re) && _Surd.isExact(wn) =>
        Ratio(Product(_Rational(-1), re), wn).eval(env).toOption.filter(_Surd.isExact).map(z => Vector(p, z, wn))
      case (Right(re), Right(wn)) =>
        for (x, _) <- _Complex.parts(re); (w, _) <- _Complex.parts(wn) yield
          Vector(p, _Number(-x / w + 0.0), wn)   // + 0.0: an undamped pair's ratio is 0, never -0
      case _ => None

  override def eval(env: Environment): Either[_Expression, _Value] =
    polesOf(env) match
      case Some(ps) if ps.isEmpty          => Right(_Bool(false))
      case Some(ps) if ps.exists(atOrigin) => Left(this)
      case Some(ps) =>
        val rows = ps.map(row(_, env))
        if rows.forall(_.isDefined) then Left(_Matrix(ps.size, 3, rows.flatten.flatten))
        else Left(this)
      case None => Left(this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    Option.when(eval(env) == Left(this)) {
      polesOf(env) match
        case Some(ps) if ps.exists(atOrigin) =>
          "a pole at the origin has no damping ratio: its ratio is 0/0"
        case Some(_) => "a pole's damping ratio could not be computed"
        case None    => rootsDecline(resolved(g, v, env), v)
    }


/** `routhTable(G, s)` -- the Routh array of `G`'s denominator, [[routhTable]] at the prompt
 *  (F_0139), under the Scala name: `routh` shipped as a free variable name in 3.8 and stays one.
 *
 *  A matrix whose rows are the array's, from the highest power down, each padded with zeros to
 *  the width of the first: the zeros are the entries a hand-built table leaves blank.  A regular
 *  table is [[routhTable]]'s.  The special cases get the textbook array (F_0490),
 *  where the Scala function stops: a row of zeros becomes the derivative of the auxiliary polynomial,
 *  a zero first entry becomes `eps`, and one free parameter stays symbolic in the cells; [[note]]
 *  names each special row.  [[isStable]] still decides from the poles, for the reason its note gives;
 *  this node is for reading the table.
 *
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children` */
case class _Routh(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"routhTable($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _Routh(c.head, v)
  /** Whether a table ran to its last row without meeting a special case: one row per power, the last not zero.
   *  The present tables stop at the first exhausted row, so a short table, or a last row of zeros, is the
   *  textbook case [[routhTextbook]] repairs (F_0490). */
  private def regular[T](rows: Vector[Vector[T]], zero: T => Boolean): Boolean =
    rows.nonEmpty && rows.size == rows(0).size + rows.lift(1).fold(0)(_.size) &&
      rows.last.nonEmpty && !rows.last.forall(zero)

  /** The plant read in `env`, the answer, and the textbook table when neither present table answered regularly
   *  (F_0490), from one reading of the tables: [[eval]], [[declineReason]] and [[note]] each take their part. */
  private def outcome(env: Environment): (_Expression, Either[_Expression, _Value], Option[Either[String, RouthArray]]) =
    val b = resolved(g, v, env)
    // Exact coefficients give an exact table (F_0487), a matrix of exact cells; else the Double one.
    routhTableExact(b, v).filter(regular(_, _.isZero)) match
      case Some(rows) =>
        val width = rows.map(_.size).max
        (b, Left(_Matrix(rows.size, width, rows.flatMap(_.padTo(width, Q.zero)).map(exactQ))), None)
      case None => routhTable(b, v).filter(regular(_, _ == 0.0)) match
        case Some(rows) =>
          val width = rows.map(_.size).max
          (b, Right(_MatrixValue(rows.size, width, rows.flatMap(_.padTo(width, 0.0)).toArray)), None)
        // F_0490: a free gain, a zero first entry or a row of zeros -- the textbook table, with its notes.
        case None =>
          val textbook = routhTextbook(b, v)
          val answer: Either[_Expression, _Value] = textbook match
            case Left(_) => Left(this)
            case Right(array) =>
              val cells = array.cells
              val width = cells.map(_.size).max
              val dense = Option.when(array.parameter.isEmpty && !array.exact)(cells.flatten.collect { case _Number(d) => d })
                .filter(ds => ds.size == cells.size * width && ds.forall(_.isFinite))
              dense.fold(Left(_Matrix(cells.size, width, cells.flatten)))(ds => Right(_MatrixValue(cells.size, width, ds.toArray)))
          (b, answer, Some(textbook))

  override def eval(env: Environment): Either[_Expression, _Value] = outcome(env)._2

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    val (b, answer, textbook) = outcome(env)
    Option.when(answer == Left(this))(textbook.flatMap(_.left.toOption).getOrElse(rootsDecline(b, v)))

  /** The special cases the table met, each naming its row, or `None` for a regular table (F_0490).
   *  @param env the evaluation environment
   *  @return the note */
  def note(env: Environment): Option[String] =
    outcome(env)._3.flatMap(_.toOption).map(_.notes).filter(_.nonEmpty).map(ns => s"routhTable: ${ns.mkString("; ")}")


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
                prewarp: Option[_Expression] = None) extends _Rewrites with _AnswersIn:
  override def answerVariable: _Variable = z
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
          case (Zoh, _) => "the zero-order-hold equivalent needs a proper rational plant with numeric coefficients"
          case (Foh, _) => "the first-order-hold equivalent did not close: it needs the inverse Laplace and z-transform tiers to handle the plant"
          case (ImpulseInvariant, _) =>
            "impulse invariance needs a strictly proper plant (no direct feedthrough) whose impulse response the inverse Laplace and z-transform tiers can handle"
          case (MatchedPoleZero, _) =>
            "matched pole-zero needs a proper plant with numeric poles and zeros, and a gain that can be matched at low frequency"
          case _ => s"the ${DiscretisationMethod.keyword(method)} substitution did not fold to a rational function of " + z.variable)


/** A real number an operand of the F_0094 nodes evaluates to, when it is one: a number, or a closed
 *  expression holding a named constant (`pi` under `exact on`), read as `realReading` reads it. */
private def finiteReal(e: _Expression, env: Environment): Option[Double] =
  realReading(e.eval(env)).filter(_.isFinite)

/** Why a transfer function is not one F_0094 can read. */
private def notRational(v: _Variable): String =
  s"the argument is not a rational function of ${v.variable} with numeric coefficients"


/** `dcgain(G, s)` -- [[dcgain]] at the prompt (F_0094): `G(0)`, read from the fraction **after**
 *  [[coeffsOf]] cancels a common factor, so `s/(s*(s + 1))` is `1` rather than `0/0`.  An exact plant
 *  answers exactly, from the lowest-terms fraction [[exactTf]] builds.  A pole at the origin declines:
 *  the gain is infinite, and an infinity is not an answer the library fabricates.
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children` */
case class _DcGain(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"dcgain($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _DcGain(c.head, v)

  private val infinite = s"G has a pole at ${v.variable} = 0, so the DC gain is infinite"

  /** The gain, or why there is none.
   *  @param env the evaluation environment
   *  @return `G(0)` or the reason */
  def detailed(env: Environment): Either[String, _Value] =
    val b = resolved(g, v, env)
    exactTf(b, v).flatMap(qRationalCoeffs(_, v)) match
      case Some((n, d)) =>
        val (n0, d0) = (n.headOption.getOrElse(Q.zero), d.headOption.getOrElse(Q.zero))
        if d0.isZero then Left(infinite)
        else
          val q = n0 / d0
          _Rational.of(q.numerator.toBigInt, q.denominator.toBigInt).toRight(notRational(v))
      case None => coeffsOf(b, v) match
        case None => Left(notRational(v))
        case Some((n, d)) =>
          val (n0, d0) = (n.headOption.getOrElse(0.0), d.headOption.getOrElse(0.0))
          if d0 == 0.0 && n0 != 0.0 then Left(infinite)
          else if d0 == 0.0 then Left(s"G is 0/0 at ${v.variable} = 0: a common factor could not be cancelled")
          else Option.when((n0 / d0).isFinite)(_Number(n0 / d0)).toRight(infinite)

  override def eval(env: Environment): Either[_Expression, _Value] = detailed(env).left.map(_ => this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] = detailed(env).left.toOption


/** The frequency response of `G` at one frequency, for [[_Bode]] and [[_Nyquist]] (F_0094). */
private def responseOf(g: _Expression, v: _Variable, w: _Expression, env: Environment): Either[String, (Double, Double)] =
  pointOf(g, v, w, env).map((re, im) => (math.hypot(re, im), math.atan2(im, re)))

/** `G(i*w)` as `(re, im)`, or why it is not a finite number: [[responseOf]] before its polar form. */
private def pointOf(g: _Expression, v: _Variable, w: _Expression, env: Environment): Either[String, (Double, Double)] =
  finiteReal(w, env).toRight("the frequency must be a finite real number").flatMap { f =>
    valueOnAxis(resolved(g, v, env), v, f, env).toRight(
      s"G(i*w) is not a finite number at w = $w: a pole on the imaginary axis there, or a coefficient that is not a number")
  }

/** `bode(G, s, w)` -- [[bode]] at the prompt (F_0094): the row `[[magnitude, phase]]` at the one
 *  frequency `w`, the phase in radians as the library gives it.  The drawing command `bode G s lo hi`
 *  is the browser's, told apart by the bracket.
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children`
 *  @param w the angular frequency */
case class _Bode(g: _Expression, v: _Variable, w: _Expression) extends _Expression:
  override def toString: String = s"bode($g, $v, $w)"
  override def children: List[_Expression] = List(g, w)
  override def rebuild(c: List[_Expression]): _Expression = _Bode(c.head, v, c(1))
  override def eval(env: Environment): Either[_Expression, _Value] =
    responseOf(g, v, w, env).fold(_ => Left(this), (m, p) => Right(_MatrixValue(1, 2, Array(m, p))))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] = responseOf(g, v, w, env).left.toOption


/** `nyquist(G, s, w)` -- [[nyquist]] at the prompt (F_0094): the row `[[re, im]]` of `G(i*w)`, the
 *  library's pair, so `bode` and `nyquist` at one frequency are one computation shown two ways.
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children`
 *  @param w the angular frequency */
case class _Nyquist(g: _Expression, v: _Variable, w: _Expression) extends _Expression:
  override def toString: String = s"nyquist($g, $v, $w)"
  override def children: List[_Expression] = List(g, w)
  override def rebuild(c: List[_Expression]): _Expression = _Nyquist(c.head, v, c(1))
  override def eval(env: Environment): Either[_Expression, _Value] =
    pointOf(g, v, w, env).fold(_ => Left(this), (re, im) => Right(_MatrixValue(1, 2, Array(re, im))))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] = pointOf(g, v, w, env).left.toOption


/** `d2c(G, z, s, Ts, method)` -- [[d2c]] at the prompt (F_0094): the continuous plant a discrete one
 *  was made from.  Only the substitutions invert in closed form (`tustin`, `forward`, `backward`); the
 *  response equivalences and matched pole-zero would need a logarithm, and decline.
 *  @param g      the discrete transfer function
 *  @param z      the discrete variable, excluded from `children`
 *  @param s      the continuous variable of the result
 *  @param ts     the sample period
 *  @param method the method `G` was discretised with */
case class _D2c(g: _Expression, z: _Variable, s: _Variable, ts: _Expression, method: DiscretisationMethod)
    extends _Expression with _AnswersIn:
  override def answerVariable: _Variable = s
  override def toString: String = s"d2c($g, $z, $s, $ts, ${DiscretisationMethod.keyword(method)})"
  override def children: List[_Expression] = List(g, ts)
  override def rebuild(c: List[_Expression]): _Expression = _D2c(c.head, z, s, c(1), method)

  private def period(env: Environment): Option[Double] = finiteReal(ts, env).filter(_ > 0)

  private def converted(env: Environment): Option[_Expression] =
    period(env).flatMap(t => d2c(resolved(g, z, env), z, s, t, method))

  override def eval(env: Environment): Either[_Expression, _Value] =
    converted(env) match
      case Some(v: _Value) => Right(v)
      case Some(e)         => Left(e)
      case None            => Left(this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    if period(env).isEmpty then Some("the sample period must be a positive number")
    else if !substitutes(method) then
      Some(s"${DiscretisationMethod.keyword(method)} has no closed-form inverse: only tustin, forward and backward invert, the others need a logarithm")
    else Option.when(converted(env).isEmpty)(s"the substitution did not fold to a rational function of ${s.variable}")


/** `c2d(sys, Ts, zoh)` -- [[c2dExact]] at the prompt (F_0094): a model row `[[A, B, C, D]]`
 *  discretised by zero-order hold into `[[Ad, Bd, C, D]]`, the row [[_Dlsim]] reads, so
 *  `dlsim(c2d(stateSpace(A, B, C, D), 0.1, zoh), u, x0)` composes.  Three arguments against the
 *  transfer-function form's five, so the parser tells them apart by arity.  Any method parses, so a
 *  wrong one gets a note rather than a parse error; only `zoh` answers, as the owner decided.
 *  @param sys    the model row
 *  @param ts     the sample period
 *  @param method the method, which must be `zoh` */
case class _C2dModel(sys: _Expression, ts: _Expression, method: DiscretisationMethod) extends _Expression:
  override def toString: String = s"c2d($sys, $ts, ${DiscretisationMethod.keyword(method)})"
  override def children: List[_Expression] = List(sys, ts)
  override def rebuild(c: List[_Expression]): _Expression = _C2dModel(c.head, c(1), method)

  /** The discrete row, or why there is none.
   *  @param env the evaluation environment
   *  @return `[[Ad, Bd, C, D]]` or the reason */
  def detailed(env: Environment): Either[String, _Expression] =
    val word = DiscretisationMethod.keyword(method)
    for
      cells <- modelRow(sys, env).toRight("the model must be the [[A, B, C, D]] row stateSpace builds")
      t     <- finiteReal(ts, env).filter(_ > 0).toRight("the sample period must be a positive number")
      _     <- Either.cond(method == Zoh, (),
                 s"a model row is discretised by zoh only; $word applies to a transfer function, c2d(G, s, z, Ts, $word)")
      a     <- matrixOperand(cells(0), None).filter(m => m.rows == m.cols).toRight("A must be a square numeric matrix")
      b     <- matrixOperand(cells(1), None).filter(_.rows == a.rows).toRight("B must be a numeric matrix with as many rows as A")
      // F_0529: C and D pass through, but a row whose blocks do not conform is not a model
      c     <- matrixOperand(cells(2), None).filter(_.cols == a.rows).toRight("C must be a numeric matrix with as many columns as A")
      _     <- matrixOperand(cells(3), Some((c.rows, b.cols))).filter(d => d.rows == c.rows && d.cols == b.cols)
                 .toRight("D must be a numeric matrix with as many rows as C and as many columns as B")
      dis   <- c2dExact(a, b, t).toRight("the matrix exponential of [[A, B], [0, 0]]*Ts did not stay finite")
    yield _Matrix(1, 4, Vector(dis._1, dis._2, cells(2).toExpression, cells(3).toExpression))

  override def eval(env: Environment): Either[_Expression, _Value] = Left(detailed(env).getOrElse(this))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] = detailed(env).left.toOption

/** `margin(G, s)` -- [[margin]] at the prompt (F_0491): the row `[[Gm, wpc, Pm, wgc]]`, MATLAB's order, the gain
 *  margin as a ratio and the phase margin in degrees.  **A margin that does not exist is `inf` in both of its
 *  cells**, with a [[note]] saying so: the row keeps its shape, and the grammar has `inf` but no NaN.  **The row is
 *  always a symbolic `_Matrix`**, finite or not, so its type does not depend on the plant: a dense matrix holds
 *  finite numbers only.
 *  @param g the open-loop transfer function
 *  @param v the frequency variable, excluded from `children` */
case class _Margin(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"margin($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _Margin(c.head, v)

  private def margins(env: Environment): Either[String, Margins] = marginOf(resolved(g, v, env), v)

  override def eval(env: Environment): Either[_Expression, _Value] =
    margins(env).fold(_ => Left(this), m =>
      Left(_Matrix(1, 4, Vector(m.gain, m.phaseCrossover, m.phase, m.gainCrossover).map(d => _Number(d)))))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] = margins(env).left.toOption

  /** What an answer's `inf` cells mean, or `None` when both margins are finite.
   *  @param env the evaluation environment
   *  @return the note */
  def note(env: Environment): Option[String] = margins(env).toOption.flatMap(m => infiniteNote(m.gain, m.phase))

  /** [[note]] read from an answer this node gave, without computing the margins again.
   *  @param answer the row [[eval]] answered
   *  @return the note, or `None` when both margins are finite or `answer` is not the row */
  def noteFor(answer: _Expression): Option[String] = answer match
    case _Matrix(1, 4, cells) => (cells(0), cells(2)) match
      case (_Number(gm), _Number(pm)) => infiniteNote(gm, pm)
      case _                          => None
    case _ => None

  private def infiniteNote(gain: Double, phase: Double): Option[String] =
    val parts = Seq(
      Option.when(gain.isPosInfinity)("no phase crossover, so the gain margin is infinite"),
      Option.when(phase.isPosInfinity)("no gain crossover, so the phase margin is infinite")).flatten
    Option.when(parts.nonEmpty)(s"margin: ${parts.mkString("; ")}")


/** `ss2tf(sys, s)` -- [[ss2tf]] at the prompt (F_0492): the transfer function of a model row, one expression for
 *  one input and one output, else the matrix of them.  A refusal leaves the call as written, and
 *  [[declineReason]] says why.
 *  @param sys the model row
 *  @param v   the frequency variable, excluded from `children` */
case class _Ss2tf(sys: _Expression, v: _Variable) extends _Expression with _AnswersIn:
  override def answerVariable: _Variable = v
  override def toString: String = s"ss2tf($sys, $v)"
  override def children: List[_Expression] = List(sys)
  override def rebuild(c: List[_Expression]): _Expression = _Ss2tf(c.head, v)

  override def eval(env: Environment): Either[_Expression, _Value] =
    // As built, never re-evaluated: the fraction is already canonical, and simplification could reorder it.
    ss2tfOf(sys, v, env) match
      case Right(value: _Value) => Right(value)
      case Right(e)             => Left(e)
      case Left(_)              => Left(this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] = ss2tfOf(sys, v, env).left.toOption

/** `tf2ss(G, s)` -- [[tf2ss]] at the prompt (F_0492): the controllable canonical realisation of `G` as the model
 *  row `[[A, B, C, D]]`, the shape `dlsim`, `ss2tf` and `c2d(sys, Ts, zoh)` read.
 *  @param g the transfer function
 *  @param v the frequency variable, excluded from `children` */
case class _Tf2ss(g: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"tf2ss($g, $v)"
  override def children: List[_Expression] = List(g)
  override def rebuild(c: List[_Expression]): _Expression = _Tf2ss(c.head, v)

  override def eval(env: Environment): Either[_Expression, _Value] =
    tf2ssOf(resolved(g, v, env), v).fold(_ => Left(this), Left(_))

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] = tf2ssOf(resolved(g, v, env), v).left.toOption
