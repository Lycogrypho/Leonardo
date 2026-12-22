package it.grypho.scala.leonardo
package matrix

import core.*


/** `rationalize(x)` / `rationalize(x, digits)` — every decimal of `x` replaced by the rational
 *  it is closest to, with a denominator at most `10^digits` (F_0170).
 *
 *  **The way back into the exact tier, and only when asked.**  A `Double` stays visibly inexact
 *  by design (the one-way float contagion of 4.L), so a value known to be exact that arrived as
 *  a decimal — a `lu` factor in exact mode, a frozen `consolidate` result, a number read from
 *  data — had no way back.  Applied silently, the conversion would relabel a computed
 *  `0.3333333333333333` as an exact `1/3`; asked for, it is the reader's statement that the
 *  value is rational.
 *
 *  - A number becomes `_Rational.fromApproximation(d, digits)`: the best fraction by
 *    continued-fraction truncation, so `0.3333333333333333` is `1/3`.
 *  - A dense matrix becomes the exact `_Matrix` carrier — the reason this node lives in
 *    `matrix`: `scalar` cannot build that carrier.
 *  - A symbolic expression keeps its shape, its decimal leaves made exact; an exact leaf is
 *    left as it is.
 *  - **`digits` defaults to the fewest that make every decimal its small fraction** when each
 *    looks rational ([[rationalizeDigits]], F_0240), **else to the working precision, capped at
 *    15**, the digits a `Double` carries (`_Rational.DoubleReliableDigits`); an explicit one must
 *    be a whole number in `1 .. 15`.
 *  - A complex number converts part by part, into an exact complex value (F_0502).
 *  - **A value it cannot make exact declines the whole call** (the owner's decision): an
 *    interval, a non-finite value.  Converting the rest would leave a result in two tiers that
 *    demotes again on evaluation.
 *
 *  It works outside exact mode too, since it is asked for; `:save` groups the exact value it
 *  leaves under `exact on` (F_0090).
 *
 *  @param x      the expression whose decimals to convert
 *  @param digits the decimal digits the approximation is good for, optional
 */
case class _Rationalize(x: _Expression, digits: Option[_Expression] = None) extends _Expression:
  override def toString: String = digits.fold(s"rationalize($x)")(d => s"rationalize($x, $d)")
  override def children: List[_Expression] = x :: digits.toList
  override def rebuild(c: List[_Expression]): _Expression = _Rationalize(c.head, c.tail.headOption)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val r = x.eval(env).toExpression
    detailed(r, env) match
      case Right(exact) => exact.eval(env)
      case Left(_)      => Left(_Rationalize(r, digits.map(_.eval(env).toExpression)))

  /** Why this call stays unevaluated: the digits, or the leaf that has no exact value.
   *  @param env the evaluation environment
   *  @return the reason, or `None` when it answers */
  def declineReason(env: Environment): Option[String] = detailed(x.eval(env).toExpression, env).left.toOption

  /** The converted expression, or why there is none. */
  private def detailed(r: _Expression, env: Environment): Either[String, _Expression] =
    digitsFor(r, env).flatMap(d => rationalizeExpr(r, d))

  /** The digits asked for, or the default (F_0240, the owner's decision): the fewest digits that
   *  turn every decimal of `r` into its small fraction when each looks rational
   *  ([[rationalizeDigits]], what the REPL's note offers), else the working precision capped at
   *  15.  At fifteen a computed `1.9999999999999991` stays a fraction that prints `2.0`, so the
   *  bare call kept the rounding it was asked to remove; a decimal that does not look rational is
   *  still converted faithfully. */
  private def digitsFor(r: _Expression, env: Environment): Either[String, Int] =
    digits.map(_.eval(env)) match
      case None => Right(leavesOf(r, complexParts = true).flatMap(rationalizeDigits)
        .getOrElse(math.min(env.workingPrecision, _Rational.DoubleReliableDigits)))
      case Some(Right(_Number(d))) if Whole.isWhole(d) && d >= 1 && d <= _Rational.DoubleReliableDigits => Right(d.toInt)
      case Some(_) =>
        Left(s"the digits must be a whole number from 1 to ${_Rational.DoubleReliableDigits}: a Double carries no more")


/** `e` with every decimal leaf made exact at `digits` (F_0170), or why it cannot be.
 *
 *  @param e      an evaluated expression
 *  @param digits the decimal digits, `1 .. 15`
 *  @return the converted expression, or the reason naming the leaf that has no exact value
 */
private[leonardo] def rationalizeExpr(e: _Expression, digits: Int): Either[String, _Expression] =
  exactLeaves(e, {
    case _Number(d) => _Rational.fromApproximation(d, digits).toRight(s"${_Number.render(d)} has no exact value")
  })

/** `e` with every decimal leaf replaced by its exact binary value (F_0481), or why it cannot be.
 *
 *  @param e an evaluated expression
 *  @return the converted expression, or the reason naming the leaf that has no exact value
 */
private[leonardo] def dyadicExpr(e: _Expression): Either[String, _Expression] =
  exactLeaves(e, {
    // An exact based integer is already exact; through its `Double` a large one would lose digits.
    case b: _Based if b.isExact => b.exact.flatMap(_Rational.of(_, BigInt(1))).toRight(s"$b has no exact value")
    case _Number(d)             => _Rational.fromDouble(d).toRight(s"${_Number.render(d)} has no exact value")
  })

/** `e` with every decimal leaf (a `_Number`, a `_Based`, a dense matrix's cell) converted by `number`, the exact
 *  leaves kept, a complex value part by part; an interval is the reason there is none.  The walk `rationalize`
 *  and `dyadic` share (F_0170, F_0481).
 *
 *  @param e      an evaluated expression
 *  @param number the conversion of a decimal leaf, defined on every `_Number` the widening extractor reads
 *  @return the converted expression, or the reason
 */
private def exactLeaves(e: _Expression, number: PartialFunction[_Value, Either[String, _Expression]]): Either[String, _Expression] =
  e match
    // The exact arms first: the widening `_Number` would read a rational or a surd (F_0246) as a
    // Double, and the call would replace the exact value it was asked to produce.
    case r: _Rational  => Right(r)
    case s: _Surd      => Right(s)
    case c: _ExactComplex => Right(c)
    // F_0502: a complex value converts part by part, into an exact complex number when both parts are rational.
    case c: _Complex   =>
      (number(_Number(c.re)), number(_Number(c.im))) match
        case (Right(re: _Rational), Right(im: _Rational)) => Right(_ExactComplex.of(re, im))
        case _ => Left(s"$c is complex, and a part of it has no exact value")
    case i: _Interval  => Left(s"$i is an interval, which has no single exact value")
    case v: _Value if number.isDefinedAt(v) => number(v)
    case m: _MatrixValue =>
      sequence(m.toVector.map(d => number(_Number(d)).toOption)) match
        case Some(cells) => Right(_Matrix(m.rows, m.cols, cells))
        case None        => Left("a matrix cell has no exact value")
    case v: _Value     => Right(v)   // a truth value, a distribution: no decimal of its own to convert
    case other =>
      other.children.foldRight[Either[String, List[_Expression]]](Right(Nil)) { (c, acc) =>
        for tail <- acc; head <- exactLeaves(c, number) yield head :: tail
      }.map(cs => if cs.isEmpty then other else other.rebuild(cs))


/** `dyadic(x)`: every decimal of `x` replaced by the exact binary value it holds (F_0481, Leonardo_Training/L_0124,
 *  named by the owner).
 *
 *  A `Double` is a fraction `m / 2^k`; `dyadic(0.1)` is `3602879701896397/36028797018963968`, the value a typed
 *  `0.1` is stored as.  `rationalize` answers the fraction a decimal was *meant* to be; this answers the one it
 *  *is*, read off the bits (`_Rational.fromDouble`, exact on both platforms).  Under `exact on` the literal `0.1` is
 *  already `1/10`, so that is the answer.  As `rationalize`: a dense matrix becomes the exact `_Matrix` carrier, a
 *  symbolic expression keeps its shape, an exact leaf is kept, a complex value converts part by part, and an
 *  interval or a non-finite value declines the whole call.  The REPL shows the fractions of a line whose answer
 *  is this call in full, past `MaxDisplayDigits` (the owner's decision).
 *
 *  @param x the expression whose decimals to convert
 */
case class _Dyadic(x: _Expression) extends _Expression:
  override def toString: String = s"dyadic($x)"
  override def children: List[_Expression] = List(x)
  override def rebuild(c: List[_Expression]): _Expression = _Dyadic(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val r = x.eval(env).toExpression
    dyadicExpr(r) match
      case Right(exact) => exact.eval(env)
      case Left(_)      => Left(_Dyadic(r))

  /** Why this call stays unevaluated: the leaf that has no exact value.
   *  @param env the evaluation environment
   *  @return the reason, or `None` when it answers */
  def declineReason(env: Environment): Option[String] = dyadicExpr(x.eval(env).toExpression).left.toOption


/** Whether a decimal looks like a small fraction (F_0170's note): a rational within **4 ulps** of
 *  it whose denominator is at most `Q(d) = √(10⁻³ / (4·ulp(d)))`.  `0.6666666666666666` passes;
 *  `√13`, `π` and `1000·π` do not, so the note never offers to make an irrational exact.
 *
 *  **The denominator bound is what keeps the verdict free of units.**  The fractions with
 *  denominator at most `Q` lie about `1/(q·Q)` apart, so an irrational falls within `tol` of one
 *  of them with probability about `tol·Q²`; `Q(d)` holds that chance at `10⁻³` for the
 *  tolerance `tol = 4·ulp(d)`.  At unit scale `Q` is about `10⁶`; it shrinks as `d` grows.  Two
 *  figures were wrong first, both caught by a test: a relative `10⁻¹²` with a fixed `10⁶`
 *  bound accepted `π`, and 4 ulps with the fixed bound accepted nearly every decimal above
 *  `1`, an LA lesson's `cond(D) = 2451.94087…` included, since 4 ulps grow with the value and
 *  the fixed set of fractions does not.  Refusing a borderline case only withholds a note, the
 *  safe direction.
 *
 *  @param d the decimal
 *  @return whether it looks rational
 */
private[leonardo] def looksRational(d: Double): Boolean = d == 0.0 || smallFraction(d).isDefined

/** The small fraction a decimal lies within 4 ulps of, under [[looksRational]]'s denominator bound. */
private def smallFraction(d: Double): Option[_Rational] =
  if !d.isFinite || d == 0.0 then None
  else _Rational.fromDouble(d).map { r =>
    val tolerance = 4 * Math.ulp(d)
    val maxDen    = BigDecimal(math.max(1.0, math.floor(math.sqrt(1e-3 / tolerance)))).toBigInt
    (r.approximate(maxDen), tolerance)
  }.collect { case (f, tolerance) if math.abs(f.toDouble - d) <= tolerance => f }

/** The fewest digits at which `rationalize` turns every decimal into its small fraction (F_0170's
 *  note), or `None` when one of them does not look rational.
 *
 *  The note must offer what the call gives.  At the default fifteen digits a computed
 *  `1.9999999999999991` stays a fifteen-digit fraction that still prints `2.0`, since the
 *  approximation is faithful to every digit a `Double` carries; the digits that give `2` are
 *  fewer, and the note names them.  The best approximation with a denominator up to `10ᵏ` is the
 *  small fraction once `10ᵏ` passes its denominator, because the next convergent's denominator is
 *  orders of magnitude past [[looksRational]]'s bound; each candidate is checked regardless.
 *
 *  @param ds the decimals of an answer
 *  @return the digits, `1 .. 15`, or `None`
 */
private[leonardo] def rationalizeDigits(ds: List[Double]): Option[Int] =
  sequence(ds.filter(_ != 0.0).map(d => smallFraction(d).map(d -> _))).flatMap { pairs =>
    (1 to _Rational.DoubleReliableDigits).find(k =>
      pairs.forall((d, f) => _Rational.fromApproximation(d, k).contains(f)))
  }

/** The decimal leaves of an evaluated expression, a dense matrix's cells included, or `None` when
 *  it holds an interval or a `Double` complex number.  The REPL's offer reads this, so a complex
 *  answer is never offered (F_0424: whole parts already print without a decimal). */
private[leonardo] def decimalLeaves(e: _Expression): Option[List[Double]] = leavesOf(e, complexParts = false)

/** As [[decimalLeaves]], with a `Double` complex number's two parts among the leaves when
 *  `complexParts`: `rationalize`'s default digits, since it converts one part by part (F_0502). */
private def leavesOf(e: _Expression, complexParts: Boolean): Option[List[Double]] = e match
  case _: _Rational | _: _Surd | _: _ExactComplex => Some(Nil)
  case b: _Based if b.isExact    => Some(Nil)   // F_0323: before the widening `_Number` arm
  case c: _Complex               => Option.when(complexParts)(List(c.re, c.im))
  case _: _Interval              => None
  case _Number(d)                => Some(List(d))
  case m: _MatrixValue           => Some(m.toVector.toList)
  case _: _Value                 => Some(Nil)
  case other => sequence(other.children.map(leavesOf(_, complexParts))).map(_.flatten)
