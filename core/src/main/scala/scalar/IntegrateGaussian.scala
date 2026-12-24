package it.grypho.scala.leonardo
package scalar

import core.*


/** `∫ exp(u) dv` for `u` a quadratic in `v` with a negative `v²` coefficient (F_0536, Leonardo_Training/L_0146).
 *
 *  The table's `exp(−v²) → (√π/2)·erf(v)` reaches `exp(−(c·v + d)²)` through its linear chain rule, but not
 *  `exp(−v²/2)`, the normal density's kernel, nor a quadratic with a linear term.  Completing the square,
 *  `u = u(h) − a·(v − h)²` with `a = −u''/2 > 0` and `h` the vertex, gives
 *  `∫ exp(u) dv = (√π/2)·exp(u(h))/√a · erf(√a·(v − h))`, from which a definite integral over the whole line or a
 *  half-line reads `erf(±∞) = ±1`.  The coefficients must be numbers: a symbolic `a` has no known sign, and its sign
 *  decides whether the integral converges ([[gaussianDeclineReason]] says so at the prompt).
 *
 *  @param e the integrand, `exp(u)` itself (the constant factors are peeled by the caller)
 *  @param v the integration variable
 *  @return the antiderivative, or `None` for any other shape
 */
private def gaussianPrimitive(e: _Expression, v: _Variable)(using t: Tier): Option[_Expression] = e match
  case Exp(u) =>
    gaussianShape(u, v).flatMap { (k, c1, c0) =>
      def value(x: _Expression): Option[_Value] = x.eval(EmptyEnv).toOption
      for
        // u'' = k = −2a < 0
        _     <- Option.when(k match { case _Number(d) => d < 0.0; case _ => false })(())
        a     <- value(Ratio(k, t.n(-2)))
        sqrtA <- value(Power(a, t.half))
        h     <- value(Ratio(Product(t.n(-1), c1), k))
        uh    <- value(Sum(c0, Ratio(Product(t.n(-1), Power(c1, t.n(2))), Product(t.n(2), k))))
      yield
        val shifted = if isZeroLiteral(h) then v else Sum(v, Product(t.n(-1), h))
        val arg     = if isOneLiteral(sqrtA) then shifted else Product(sqrtA, shifted)
        val scale   = timesConst(if isZeroLiteral(uh) then t.n(1) else Exp(uh), _Number(math.sqrt(math.Pi) / 2))
        Product(if isOneLiteral(sqrtA) then scale else Ratio(scale, sqrtA), Erf(arg))
    }
  case _ => None

/** The coefficients of a quadratic `u` in `v`: `(u'', u'(0), u(0))`, each a number, when `u'''` is zero.
 *  @return the second derivative and the values at `0`, or `None` when `u` is not a numeric quadratic */
private def gaussianShape(u: _Expression, v: _Variable)(using t: Tier): Option[(_Value, _Value, _Value)] =
  val du  = deriveIn(u, v)
  val ddu = deriveIn(du, v)
  val at0 = EmptyEnv.withBinding(v.variable, t.n(0))
  for
    k  <- ddu.eval(EmptyEnv).toOption
    if !isZeroLiteral(k)
    c1 <- du.eval(at0).toOption
    c0 <- u.eval(at0).toOption
  yield (k, c1, c0)

/** Why `∫ c·exp(u) dv` over an infinite range stays as written, for `u` a quadratic in `v` (F_0536): its `v²`
 *  coefficient is not negative, so the integrand grows without bound, or it is not a number, so its sign is
 *  unknown.  `None` for any other integrand, or a finite range.
 *
 *  @param e  the integrand
 *  @param v  the integration variable
 *  @param lo the evaluated lower limit
 *  @param hi the evaluated upper limit
 *  @return the reason, for the REPL's note */
private[leonardo] def gaussianDeclineReason(e: _Expression, v: _Variable, lo: _Expression,
                                            hi: _Expression): Option[String] =
  def infinite(x: _Expression): Boolean = x match
    case _Number(d) => d.isInfinite
    case _          => false
  // The single factor that depends on v, through constant products and quotients.
  def kernel(x: _Expression): Option[_Expression] = x match
    case Product(a, b) if !dependsOn(a, v) => kernel(b)
    case Product(a, b) if !dependsOn(b, v) => kernel(a)
    case Ratio(a, b) if !dependsOn(b, v)   => kernel(a)
    case other                             => Some(other)
  given Tier = Tier(_Rational.containsExact(e))
  if !(infinite(lo) || infinite(hi)) then None
  else kernel(e).collect { case Exp(u) => u }.flatMap { u =>
    val ddu = simplifyFully(deriveIn(deriveIn(u, v), v))
    if dependsOn(ddu, v) || isZeroLiteral(ddu) then None
    else ddu.eval(EmptyEnv) match
      case Right(_Number(d)) if d >= 0.0 =>
        Some(s"the ${v.variable}^2 coefficient in exp(...) is not negative, so the integrand does not decay and the integral over an infinite range diverges")
      case Right(_) => None
      case Left(_)  =>
        Some(s"the ${v.variable}^2 coefficient in exp(...) is not a number, and its sign decides whether the integral converges")
  }
