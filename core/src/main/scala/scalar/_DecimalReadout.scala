package it.grypho.scala.leonardo
package scalar

import core.*
import java.math.{BigDecimal => JBigDecimal, RoundingMode}


/** `digits(x)`: the decimal digits of an exact answer's longer term (F_0473, Leonardo_Training/L_0127, the owner's
 *  decision: a deterministic measure of a computation's cost).
 *
 *  `digits(harmonic(10))` is `4` (`7381/2520`); a surd answers its longest part, an exact based integer its own digits,
 *  and a `Double` `17`, the significant digits that write any `Double` back exactly.  Identical at every build and on
 *  both platforms, which elapsed time is not (F_0482).  It shows what exact arithmetic costs: the size of what it
 *  carries.  A value with no single size (complex, interval, matrix) or a symbolic one stays unevaluated.
 *
 *  @param x the expression to measure
 */
case class _Digits(x: _Expression) extends _Expression:
  override def toString: String = s"digits($x)"
  override def children: List[_Expression] = List(x)
  override def rebuild(c: List[_Expression]): _Expression = _Digits(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    def measured(v: _Value) = readoutDigits(v).map(k => Right(_Rational.literalLike(k, v))).getOrElse(Left(_Digits(v)))
    x.eval(env) match
      case Right(v) => measured(v)
      // F_0485: a closed expression holding a named constant (`pi` under `exact on`) is measured at its reading at
      // the working precision, as `decimal` reads it and as `exp(1)` already is.
      case Left(e) if e.freeVars.isEmpty && containsConstant(e) =>
        foldConstants(e, env).eval(env) match
          case Right(v) => measured(v)
          case Left(_)  => Left(_Digits(e))
      case Left(e)  => Left(_Digits(e))

/** The significant digits that write any `Double` back exactly. */
private val DoubleRoundTripDigits = 17

/** The digits [[_Digits]] answers for `v`, or `None` when it has no single size. */
private def readoutDigits(v: _Value): Option[Int] = v match
  case r: _Rational               => Some(r.termDigits)
  case s: _Surd                   => Some(s.partDigits)
  case b: _Based if b.isExact     => b.exact.map(_.abs.toString.length)
  case _: _Based                  => Some(DoubleRoundTripDigits)
  case n: _Number if n.d.isFinite => Some(DoubleRoundTripDigits)
  case _                          => None


/** `decimal(x, n)`: `x` written to `n` decimals, the last rounded half away from zero (F_0473, the owner's decision: a
 *  function answering as text, in either mode).  The answer is a [[core._DecimalText]], a value for reading.
 *
 *  **The irrationals in `x` are read afresh at `n + 10` working digits**, whatever `exact precision` is, so
 *  `decimal(exp(1), 50)` under `exact on` writes fifty correct decimals at the default thirty; the ten guard digits
 *  leave a wrong last digit only when the true value's next ten digits are `4999999999` or `5000000000`.  A name
 *  bound to a reading holds it at the precision it was bound at, and its decimals are that value's.
 *
 *  **A `Double` writes its own binary value** (outside exact mode, `0.1` is `0.1000000000000000055511151231257827...`):
 *  the honest decimals of what is stored, which the REPL says in a note.  An exact rational is written exactly; a surd
 *  through an integer square root with the same guard.
 *
 *  `n` is a whole number from 0 to `Limit.MaxDecimalPlaces`.  A complex value, an interval, a matrix, an infinity or a
 *  value that is not a number declines with a reason; a symbolic `x` or `n` stays unevaluated without one.
 *
 *  @param x the value to write
 *  @param n the decimals
 */
case class _Decimal(x: _Expression, n: _Expression) extends _Expression:
  override def toString: String = s"decimal($x, $n)"
  override def children: List[_Expression] = List(x, n)
  override def rebuild(c: List[_Expression]): _Expression = _Decimal(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] = answer(env).result

  private val answers = LastAnswer[_Decimal.Answer]()

  /** The answer in `env`, computed once per environment (F_0485, the F_0212 memo), so the REPL's notes read the
   *  evaluation `eval` ran rather than evaluating `x` again. */
  private[scalar] def answer(env: Environment): _Decimal.Answer = answers(env)(_Decimal.compute(this, env))

/** The readout of [[_Decimal]], and what the REPL says about it. */
object _Decimal:

  /** The digits past `n` the irrationals are read to. */
  private val GuardDigits = 10

  /** What one evaluation of a call gives.
   *  @param result      the evaluation
   *  @param reason      why it declined, or `None` when it answered or stayed symbolic
   *  @param readsDouble whether `x`'s value is a `Double`, whose decimals are its binary value's */
  private[scalar] final case class Answer(result: Either[_Expression, _Value], reason: Option[String],
                                          readsDouble: Boolean)

  /** Why `d` declines, or `None` when it answers or stays symbolic.
   *  @param d   the call
   *  @param env the environment it is evaluated in
   *  @return the reason in prose, or `None` */
  private[leonardo] def declineReason(d: _Decimal, env: Environment): Option[String] = d.answer(env).reason

  /** Whether `d`'s value is a `Double`, whose decimals are its binary value's (the REPL's note).
   *  @param d   the call
   *  @param env the environment it is evaluated in
   *  @return whether `x` evaluates to a `Double` */
  private[leonardo] def readsDouble(d: _Decimal, env: Environment): Boolean = d.answer(env).readsDouble

  /** One evaluation of `d`: `x` is evaluated once, at the readout's working precision; a declined or symbolic call is
   *  rebuilt from that value, or, when `x` stayed symbolic, from `x` at `env`'s own precision, so the call shows `pi`
   *  rather than its reading. */
  private[scalar] def compute(d: _Decimal, env: Environment): Answer =
    def rebuilt(xr: => _Expression): Either[_Expression, _Value] = Left(_Decimal(xr, d.n.eval(env).toExpression))
    placesOf(d.n, env) match
      case Left(reason) => Answer(rebuilt(d.x.eval(env).toExpression), reason, readsDouble = false)
      case Right(places) =>
        valueOf(d.x, places, env) match
          case Left(_) => Answer(rebuilt(d.x.eval(env).toExpression), None, readsDouble = false)
          case Right(v) =>
            val double = v match
              case _: _Number                => true   // the type pattern: the Double class only
              case b: _Based if !b.isExact   => true
              case _                         => false
            expansion(v, places) match
              case Right(digits) => Answer(Right(_DecimalText(digits)), None, double)
              case Left(reason)  => Answer(rebuilt(v), reason, double)

  private def placesOf(n: _Expression, env: Environment): Either[Option[String], Int] =
    val cap = env.limits(Limit.MaxDecimalPlaces)
    n.eval(env) match
      case Left(_)  => Left(None)
      case Right(_) =>
        indexOf(n, env).filter(k => k >= 0 && k <= cap)
          .toRight(Some(s"the decimals must be a whole number from 0 to $cap"))

  /** `x` evaluated with its irrationals read at `places` plus the guard digits; a named constant left symbolic under
   *  `exact on` is read there too ([[core.evalNumeric]]). */
  private def valueOf(x: _Expression, places: Int, env: Environment): Either[_Expression, _Value] =
    val wp = math.max(env.workingPrecision, places + GuardDigits)
    WorkingPrecision.within(wp)(evalNumeric(x, env.withWorkingPrecision(wp)))

  private def expansion(v: _Value, places: Int): Either[Option[String], JBigDecimal] = v match
    case r: _Rational               => Right(quotient(r.num, r.den, places))
    case s: _Surd                   => Right(surdExpansion(s, places))
    case b: _Based if b.isExact     => b.exact.map(i => new JBigDecimal(i.bigInteger).setScale(places)).toRight(None)
    case b: _Based                  => Right(_Rational.exactDecimal(b.value).setScale(places, RoundingMode.HALF_UP))
    case n: _Number if n.d.isFinite => Right(_Rational.exactDecimal(n.d).setScale(places, RoundingMode.HALF_UP))
    case _: _Number                 => Left(Some("an infinite or undefined value has no decimals"))
    case _: _Complex | _: _ExactComplex => Left(Some("a complex value has no single decimal expansion"))
    case _: _Interval               => Left(Some("an interval has no single decimal expansion"))
    case _: _MatrixValue            => Left(Some("a matrix has no single decimal expansion"))
    case other                      => Left(Some(s"$other is not a real number"))

  /** `num/den` to `places` decimals, half away from zero. */
  private def quotient(num: BigInt, den: BigInt, places: Int): JBigDecimal =
    new JBigDecimal(num.bigInteger).divide(new JBigDecimal(den.bigInteger), places, RoundingMode.HALF_UP)

  /** `a + b√d` to `places` decimals: `√d` as `isqrt(d·10^2m)/10^m`, within `|b|·10^-m` of the value, `m` past `places`
   *  by the guard digits and `b`'s own size. */
  private def surdExpansion(s: _Surd, places: Int): JBigDecimal =
    val m     = places + GuardDigits + (s.b.num.abs / s.b.den).toString.length
    val scale = BigInt(10).pow(m)
    val root  = _Surd.isqrt(s.d * scale * scale)
    quotient(s.a.num * s.b.den * scale + s.b.num * root * s.a.den, s.a.den * s.b.den * scale, places)
