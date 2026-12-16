package it.grypho.scala.leonardo
package core


/** The answer of `decimal(x, n)`: `x` written to `n` decimals, **a value for reading** (F_0473, the owner's decision: a
 *  function answering as text).
 *
 *  **Not a number.**  `_Number`'s widening extractor does not read it, so arithmetic on it stays unevaluated: the digits
 *  are a rounding of `x`, and computing with them would carry that rounding into a result nobody asked to round.  To
 *  compute, use `x` itself.
 *
 *  **Its `toString` is the call that rebuilds it**, `decimal(<digits>, n)`: under `exact on` the digits are read back
 *  exactly and rounded to the same `n`, so `:save` gives back this value, and [[_Rational.containsExact]] reports it, so
 *  `script` writes it under `exact on` whatever the session's mode.
 *
 *  @param value the digits, at scale `n`
 */
final case class _DecimalText(value: java.math.BigDecimal) extends _Value:

  /** The decimals written. */
  def places: Int = value.scale

  /** The digits, as a reader expects them: no exponent, every decimal asked for. */
  def display: String = value.toPlainString

  override def toString: String = s"decimal($display, $places)"

  /** Returns `Right(this)`: a readout needs no further reduction. */
  override def eval(env: Environment): Either[_Expression, _Value] = Right(this)
  override def children: List[_Expression] = List.empty
  override def rebuild(c: List[_Expression]): _Expression = this
