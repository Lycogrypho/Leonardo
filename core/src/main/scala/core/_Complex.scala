package it.grypho.scala.leonardo
package core

import scala.math.{exp, log, sin, cos, sinh, cosh, atan2, hypot}


/** Companion for the concrete complex value [[_Complex]]; holds the smart factory and all
 *  arithmetic on [[_Value]] operands.
 *
 *  Arithmetic returns `Option[_Value]` — `None` signals a non-finite or undefined result
 *  (e.g. `log 0`, `0 ^ negative`) so the caller stays symbolic, mirroring the "domain
 *  errors stay symbolic" contract of the real path.
 *
 *  [[_Complex.of]] collapses a zero imaginary part back to a plain [[_Number]], so every
 *  existing `_Number(x)` pattern match across the codebase keeps firing on real results —
 *  only a genuinely non-real value ever becomes a `_Complex`.  Binary operations promote
 *  `_Number` operands to `(x, 0)` via [[_Complex.parts]].
 */
object _Complex:

  /** Smart factory: collapses a zero imaginary part to [[_Number]], preserving the real
   *  fast-path and all `_Number(x)` pattern matches.
   *  @param re real part
   *  @param im imaginary part; if `0.0` the result is `_Number(re)`
   */
  def of(re: Double, im: Double): _Value =
    if im == 0.0 then _Number(re) else new _Complex(re, im)

  /** Extracts the `(re, im)` parts from any numeric value.
   *  `None` for non-numeric values such as [[_Bool]] or [[_MatrixValue]].
   */
  def parts(v: _Value): Option[(Double, Double)] = v match
    // The widening `_Number` reads a `_Rational` as a Double too, and that IS the promotion
    // lattice's float contagion: every complex kernel handles a mixed rational/inexact pair the
    // one documented way, the exact operand degrading, never the reverse.  The exact
    // rational-with-rational cases are matched earlier, in `scalar._Operation`, so they never
    // reach this reader.  (A separate `_Rational` arm below this one was unreachable, F_0213.)
    case _Number(x)   => Some((x, 0.0))
    case c: _Complex  => Some((c.re, c.im))
    // F_0502: an exact complex degrades here, so a kernel with no exact arm reads it as it reads a `_Complex`.
    case c: _ExactComplex => Some((c.re.toDouble, c.im.toDouble))
    case _            => None

  private def finiteVal(re: Double, im: Double): Option[_Value] =
    if !re.isFinite || !im.isFinite then None else Some(of(re, im))

  /** Complex addition `a + b`; `None` when either operand is non-numeric or the result
   *  is non-finite.
   */
  def add(a: _Value, b: _Value): Option[_Value] =
    for (ar, ai) <- parts(a); (br, bi) <- parts(b); r <- finiteVal(ar + br, ai + bi) yield r

  /** Complex subtraction `a - b`; `None` when either operand is non-numeric or the result
   *  is non-finite.
   */
  def sub(a: _Value, b: _Value): Option[_Value] =
    for (ar, ai) <- parts(a); (br, bi) <- parts(b); r <- finiteVal(ar - br, ai - bi) yield r

  /** Complex multiplication `a * b`; `None` when either operand is non-numeric or the
   *  result is non-finite.
   */
  def mul(a: _Value, b: _Value): Option[_Value] =
    for (ar, ai) <- parts(a); (br, bi) <- parts(b)
        r <- finiteVal(ar * br - ai * bi, ar * bi + ai * br) yield r

  /** Complex division `a / b`; `None` when either operand is non-numeric, the denominator
   *  is zero, or the result is non-finite.
   */
  def div(a: _Value, b: _Value): Option[_Value] =
    for (ar, ai) <- parts(a); (br, bi) <- parts(b); r <- divParts(ar, ai, br, bi) yield r

  /** Smith's algorithm (F_0211): divides through the larger of the divisor's parts, so its
   *  squared modulus is never formed.  `br² + bi²` underflowed to `0` for `|b| < 10⁻¹⁵⁴`, so
   *  `1/(1e-170·i)` stayed symbolic, and overflowed above `10¹⁵⁴`. */
  private def divParts(ar: Double, ai: Double, br: Double, bi: Double): Option[_Value] =
    if br == 0.0 && bi == 0.0 then None    // division by zero stays symbolic, as in the real path
    else if math.abs(br) >= math.abs(bi) then
      val r = bi / br
      val d = br + bi * r
      finiteVal((ar + ai * r) / d, (ai - ar * r) / d)
    else
      val r = br / bi
      val d = br * r + bi
      finiteVal((ar * r + ai) / d, (ai * r - ar) / d)

  /** Principal complex power `z ^ w = exp(w · log z)`.  `0 ^ w` is `0` for a positive
   *  real `w` and `None` otherwise, matching the real path's "0 ^ negative stays symbolic".
   *  @param a base
   *  @param b exponent
   */
  def pow(a: _Value, b: _Value): Option[_Value] =
    for (ar, ai) <- parts(a); (br, bi) <- parts(b); r <- powParts(ar, ai, br, bi) yield r

  private def powParts(ar: Double, ai: Double, br: Double, bi: Double): Option[_Value] =
    if ar == 0.0 && ai == 0.0 then
      if br > 0.0 && bi == 0.0 then Some(_Number(0.0)) else None
    else
      // log z = ln|z| + i·arg z ; then w·log z ; then exp of that.
      val lr = log(hypot(ar, ai))
      val li = atan2(ai, ar)
      val er = br * lr - bi * li
      val ei = br * li + bi * lr
      val mag = exp(er)
      finiteVal(mag * cos(ei), mag * sin(ei))

  /** Complex exponential `exp(v) = e^a(cos b + i·sin b)` where `v = a + bi`.
   *  `None` for non-numeric input or non-finite result.
   */
  def expc(v: _Value): Option[_Value] =
    for (a, b) <- parts(v); r <- finiteVal(exp(a) * cos(b), exp(a) * sin(b)) yield r

  /** Principal complex logarithm `log(v) = ln|v| + i·arg(v)`.
   *  `None` when `v` is zero, non-numeric, or the result is non-finite.
   */
  def logc(v: _Value): Option[_Value] =
    parts(v).flatMap { (a, b) =>
      val mod = hypot(a, b)
      if mod == 0.0 then None else finiteVal(log(mod), atan2(b, a))
    }

  /** Complex sine `sin(a + bi) = sin(a)cosh(b) + i·cos(a)sinh(b)`.
   *  `None` for non-numeric input or non-finite result.
   */
  def sinc(v: _Value): Option[_Value] =
    for (a, b) <- parts(v); r <- finiteVal(sin(a) * cosh(b), cos(a) * sinh(b)) yield r

  /** Complex cosine `cos(a + bi) = cos(a)cosh(b) − i·sin(a)sinh(b)`.
   *  `None` for non-numeric input or non-finite result.
   */
  def cosc(v: _Value): Option[_Value] =
    for (a, b) <- parts(v); r <- finiteVal(cos(a) * cosh(b), -(sin(a) * sinh(b))) yield r

  /** Complex tangent `tan(v) = sin(v) / cos(v)`.
   *  `None` when the cosine is zero, the input is non-numeric, or the result is non-finite.
   */
  def tanc(v: _Value): Option[_Value] =
    for s <- sinc(v); c <- cosc(v); r <- div(s, c) yield r

  /** Complex hyperbolic sine `sinh(a + bi) = sinh(a)cos(b) + i·cosh(a)sin(b)`. */
  def sinhc(v: _Value): Option[_Value] =
    for (a, b) <- parts(v); r <- finiteVal(sinh(a) * cos(b), cosh(a) * sin(b)) yield r

  /** Complex hyperbolic cosine `cosh(a + bi) = cosh(a)cos(b) + i·sinh(a)sin(b)`. */
  def coshc(v: _Value): Option[_Value] =
    for (a, b) <- parts(v); r <- finiteVal(cosh(a) * cos(b), sinh(a) * sin(b)) yield r

  /** Complex hyperbolic tangent `tanh(v) = sinh(v) / cosh(v)`. */
  def tanhc(v: _Value): Option[_Value] =
    for s <- sinhc(v); c <- coshc(v); r <- div(s, c) yield r

  /** Complex secant `sec(v) = 1 / cos(v)`; `None` when the cosine is zero. */
  def secc(v: _Value): Option[_Value] = cosc(v).flatMap(c => div(_Number(1.0), c))

  /** Complex cosecant `csc(v) = 1 / sin(v)`; `None` when the sine is zero. */
  def cscc(v: _Value): Option[_Value] = sinc(v).flatMap(s => div(_Number(1.0), s))

  /** Complex cotangent `cot(v) = cos(v) / sin(v)`; `None` when the sine is zero. */
  def cotc(v: _Value): Option[_Value] =
    for c <- cosc(v); s <- sinc(v); r <- div(c, s) yield r

  /** Complex hyperbolic secant `sech(v) = 1 / cosh(v)`; `None` when the cosh is zero. */
  def sechc(v: _Value): Option[_Value] = coshc(v).flatMap(c => div(_Number(1.0), c))

  /** Complex hyperbolic cosecant `csch(v) = 1 / sinh(v)`; `None` when the sinh is zero. */
  def cschc(v: _Value): Option[_Value] = sinhc(v).flatMap(s => div(_Number(1.0), s))

  /** Complex hyperbolic cotangent `coth(v) = cosh(v) / sinh(v)`; `None` when the sinh is zero. */
  def cothc(v: _Value): Option[_Value] =
    for c <- coshc(v); s <- sinhc(v); r <- div(c, s) yield r


/** Concrete complex value `re + im·i` where `im ≠ 0`.
 *
 *  The imaginary part is never exactly `0` — the [[_Complex.of]] factory guarantees this
 *  invariant by collapsing to [[_Number]] in that case.  Construction through `of` is the
 *  only public route; pattern matching `_Complex(re, im)` remains available.
 *
 *  Like [[_Number]], a `_Complex` never rounds in `eval`; rounding is a display concern
 *  handled by `toString` / `display(p)`.  A rounded-away imaginary part causes the value
 *  to print as a plain real (e.g. `exp(i·π)` → `"-1.0"`); a pure imaginary value prints
 *  as `"bi"` / `"i"` / `"-i"`; the full form is `"(a + bi)"`.
 *
 *  @param re real part
 *  @param im imaginary part; guaranteed non-zero by the [[_Complex.of]] factory
 */
case class _Complex private (re: Double, im: Double) extends _Value:
  /** Returns `Right(this)` — a concrete complex value needs no further reduction. */
  override def eval(env: Environment): Either[_Expression, _Value] = Right(this)
  override def children: List[_Expression] = List.empty
  override def rebuild(c: List[_Expression]): _Expression = this

  /** Renders this complex number at [[Environment.DefaultPrecision]] decimal places.
   *  A rounded-away imaginary part yields a plain real string; a zero real part yields
   *  `"bi"` / `"i"` / `"-i"`; otherwise `"(a ± bi)"`.
   */
  override def toString: String = rendered(_Number.round(_, Environment.DefaultPrecision))

  /** Renders this complex number at `precision` decimal places for REPL display, or both parts in significant
   *  digits when rounding would show this non-zero value as `0.0` (F_0470).  **The value, not each part**: a part
   *  negligible beside the other is rounding noise (`exp(i * pi)` is `-1.0`, not `(-1.0 + 1.2246E-16i)`).  The test
   *  differs between the two branches (F_0515):
   *  - When the whole value rounds to zero, a part that rounds to zero *relative to the larger one* is dropped
   *    before the significant digits (F_0508: `1e-10 * exp(i * pi)` is `-1.0E-10`).
   *  - Otherwise each part is rounded to `precision` decimal places, an absolute test.
   *  So the two agree only when the larger part is about 1: at precision 5, `(1e-3, 4e-6)` shows `0.001`, while
   *  `(1e-8, 4e-11)`, the same ratio, keeps both parts.
   *  @param precision number of decimal places to show
   */
  def display(precision: Int): String =
    val roundsToZero = _Number.round(re, precision) == 0.0 && _Number.round(im, precision) == 0.0
    if !roundsToZero then rendered(_Number.round(_, precision))
    else
      val scale = math.max(math.abs(re), math.abs(im))
      rendered(x => if _Number.round(x / scale, precision) == 0.0 then 0.0 else _Number.displayed(x, precision))

  /** The text, each part read through `shown`: [[display]]'s rule, or `toString`'s fixed rounding. */
  private def rendered(shown: Double => Double): String =
    val r = shown(re)
    val m = shown(im)
    // Every Double reaches the string through _Number.render: a bare interpolation renders
    // the JavaScript way under Scala.js and would make this type print differently in a
    // browser (issue F_0003).
    def imTerm(x: Double): String = x match
      case 1.0  => "i"
      case -1.0 => "-i"
      case _    => s"${_Number.render(x)}i"
    if m == 0.0 then _Number.render(r)
    else if r == 0.0 then imTerm(m)
    else
      val (sign, mag) = if m < 0.0 then ("-", -m) else ("+", m)
      val magStr = if mag == 1.0 then "i" else s"${_Number.render(mag)}i"
      s"(${_Number.render(r)} $sign $magStr)"
