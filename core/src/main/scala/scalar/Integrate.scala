package it.grypho.scala.leonardo
package scalar

import core.*

import scala.annotation.tailrec


/** Symbolic indefinite integration — the entry point and the tier dispatcher.
 *
 *  [[integrate]] returns an antiderivative of `e` with respect to `v` (the `+ C` constant is
 *  dropped), the dual of [[derive]] in `Derive.scala`.  Powers the [[_Integral]] node's
 *  `eval`.  When nothing applies it returns the original `_Integral(e, v)` unchanged;
 *  `_Integral.eval` treats that fixpoint as "stays symbolic", exactly as `_Derivative` does.
 *  **Every tier keeps that give-up rule** — the property the whole integration programme was
 *  built to preserve is that Leonardo declines rather than answering wrongly.
 *
 *  This file holds only the dispatch order (see [[resolve]]) and the compiled rule table
 *  [[integrateImpl]].  The algorithms themselves live in three sibling files, all
 *  top-level definitions in the same package, so the split changed no visibility and no call
 *  site:
 *
 *  - `IntegrateParts.scala` — [[https://en.wikipedia.org/wiki/Integration_by_parts integration by parts]] ([[https://en.wikipedia.org/wiki/Integration_by_parts#LIATE_rule LIATE]]) and the `sin`/`cos`,
 *    `tan`/`cot`/`sec`/`csc` and `sinh`/`cosh` power reductions;
 *  - `IntegrateRational.scala` — long division, completing the square, and the full
 *    [[https://en.wikipedia.org/wiki/Partial_fraction_decomposition partial-fraction decomposition]];
 *  - `IntegrateSubstitution.scala` — non-linear u-substitution, trigonometric/hyperbolic
 *    substitution, and the [[https://en.wikipedia.org/wiki/Weierstrass_substitution Weierstrass half-angle substitution]].
 *
 *  Chain-rule coverage in the compiled arms is limited to a linear inner argument
 *  `u = a*v + b`: there `t = u` has constant `dt/dv = a`, so `∫ f(u) dv = F(u)/a`, and
 *  [[linearSlope]] returns `Some(a)` exactly when `u` is linear in `v`.  A non-linear inner
 *  argument is the substitution tiers' business, not this table's.
 */

/** Shared empty environment used by [[linearSlope]] and [[constValue]] to fold
 *  constant-only expressions without allocating a throwaway instance per call. */
private[scalar] val EmptyEnv = new Environment()

/** Returns the slope `a` when `u` is linear in `v` (i.e. `d(u)/dv` folds to a nonzero
 *  constant); `None` for non-linear or constant `u`.
 *
 *  The slope is the VALUE the derivative folds to, in the integrator's tier (F_0171): `x/3`
 *  has slope `1/3` exactly in an exact integral, and the `Double` `0.333…` otherwise.
 *
 *  @param u the expression to test for linearity
 *  @param v the variable
 *  @return `Some(a)` when `u = a*v + b` with `a != 0`, `None` otherwise
 */
private def linearSlope(u: _Expression, v: _Variable)(using t: Tier): Option[_Value] =
  deriveIn(u, v).eval(EmptyEnv) match
    case Right(a @ _Number(d)) if d != 0.0 => Some(a)
    case _                                 => None

/** `a · k` folded to one value — a slope times an invented integer, in the slope's own tier. */
private def scaled(a: _Value, k: Int)(using t: Tier): _Value =
  Product(a, t.n(k)).eval(EmptyEnv) match
    case Right(x) => x
    case Left(_)  => a

/** `e / a`, or `e` itself when the slope is one (F_0275): the linear chain rule divides every
 *  primitive by its slope, and a slope of `1` printed `(exp(x) / 1.0)`.  The data-driven table
 *  already skipped that division; the compiled arms now do too. */
private def overSlope(e: _Expression, a: _Value): _Expression =
  if isOneLiteral(a) then e else Ratio(e, a)

/** `c · e`, or `e` itself when the constant factor is a literal one (F_0275). */
private def timesConst(c: _Expression, e: _Expression): _Expression =
  if isOneLiteral(c) then e else Product(c, e)

/** [[simplifyFully]] in the integrator's tier: a sub-expression such as `x*x` cannot tell. */
private def simplifyT(e: _Expression)(using t: Tier): _Expression = simplifyFullyInTier(e, t.exact)

/** Returns an antiderivative of `e` with respect to `v`, or `_Integral(e, v)` when
 *  no rule applies.
 *
 *  `_ElementWise` containers (matrices, equations) are integrated element-wise.
 *  Chain-rule support is limited to linear inner arguments; integration by parts
 *  covers polynomial times `exp`/`sin`/`cos` and the standalone logarithm; rational
 *  functions are integrated by partial fractions (see [[integrateRational]]).
 *
 *  @param e the integrand
 *  @param v the integration variable
 *  @return an antiderivative of `e` (constant of integration omitted),
 *          or `_Integral(e, v)` when no rule fires
 */
def integrate(e: _Expression, v: _Variable): _Expression =
  integrateInTier(e, v, _Rational.containsExact(e))

/** [[integrate]] in a tier the caller decided (F_0171): the `_Integral` node reads it from the
 *  integrand and the bound values of its free names, which `integrate` cannot see.  Every constant
 *  the integrator invents is built in it, so an exact integrand integrates exactly; an integrand
 *  with no exact value gets the `Double` constants it always had. */
private[leonardo] def integrateInTier(e: _Expression, v: _Variable, exact: Boolean): _Expression =   // ode since F_0428
  integrateFull(e, v, 0)(using Tier(exact))

/** Resolves `∫ e dv` through the full pipeline: the compiled tiers first, then — only when
 *  they give up — the data-driven table and the u-substitution driver.
 *
 *  Both last resorts are hooked HERE rather than at `integrateImpl`'s fallthrough, because
 *  an arm that claims a shape and then gives up inside itself (the rational tier, or a
 *  `Product` whose parts attempt fails) never reaches that fallthrough.  `containsIntegral`
 *  is the give-up signal the compiled tiers already use, so consulting either extension on
 *  it means neither can ever change an integral that already closes.  The table is tried
 *  before substitution so its canonical closed forms are preferred where both would fire.
 *
 *  @param e        the integrand
 *  @param v        the integration variable
 *  @param subDepth current substitution-recursion depth (bounds nested u-substitution)
 *  @return an antiderivative of `e`, or `_Integral(e, v)` when nothing closes it
 */
private def resolve(e: _Expression, v: _Variable, subDepth: Int)(using t: Tier): _Expression =
  val compiled = integrateImpl(e, v, 0)
  if !containsIntegral(compiled) then compiled
  else
    // Second compiled attempt on the node-normalised form: a user-typed ratio such as
    // `1/cos(x)^2` reaches `integrateImpl` un-normalised and misses the reciprocal-node
    // tiers (e.g. the `Power(Sec, n)` reduction), which `simplify` would have exposed
    // (`1/cos^2 -> sec^2`).  Run only on give-up, so nothing that already closed changes.
    val es        = simplifyT(e)
    val compiled2 = if es != e then integrateImpl(es, v, 0) else compiled
    if !containsIntegral(compiled2) then compiled2
    else
      // `es` is exactly the form `applyTo` would compute for itself, so it is threaded in.
      integralRules.applyTo(e, v, Some(es))
        .orElse(integrateBySubstitution(e, v, subDepth))
        .orElse(integrateByTrigSub(e, v))
        // The simplified form too: `(4 - x^2)^(1/2)` carries its exponent as an unfolded
        // `1/2`, which the radical scan reads only once folded (F_0171).  Tried after the
        // original, so it only adds answers.
        .orElse(if es != e then integrateByTrigSub(es, v) else None)
        // F_0433: a product of powers of sin and cos by its own substitutions, whose antiderivative is
        // defined on the whole line, before Weierstrass's `tan(v/2)`
        .orElse(trigPowerProduct(e, v, subDepth))
        .orElse(integrateByWeierstrass(e, v))
        // F_0536: exp of a quadratic with a negative v² coefficient, by completing the square; its constant
        // factors reach it through `withoutConstants` below.
        .orElse(gaussianPrimitive(e, v))
        .orElse(withoutConstants(e, v, subDepth))
        .getOrElse(compiled)

/** `∫ c·f = c·∫ f` for the constant factors of a product or of either side of a quotient (F_0287),
 *  the rest through the whole pipeline.  The compiled arms peel a constant only from a product of
 *  two or a quotient's denominator, so `0.25/cosh(w)^2` — what the hyperbolic substitution leaves
 *  for `1/(x² + 4)^(3/2)` — never reached the table's `sech²`.  Terminates: the rest has no
 *  constant factor left to peel.
 *
 *  @return the antiderivative, or `None` when there is no constant to peel or the rest stays open */
private def withoutConstants(e: _Expression, v: _Variable, subDepth: Int)(using t: Tier): Option[_Expression] =
  def flat(x: _Expression): List[_Expression] = x match
    case Product(a, b) => flat(a) ++ flat(b)
    case other         => List(other)
  def product(fs: List[_Expression]): _Expression = fs.reduceLeftOption(Product(_, _)).getOrElse(t.n(1))
  val (num, den)   = e match
    case Ratio(a, b) => (a, b)
    case _           => (e, t.n(1))
  val (cn, rn) = flat(num).filterNot(isOneLiteral).partition(f => !dependsOn(f, v))
  val (cd, rd) = flat(den).filterNot(isOneLiteral).partition(f => !dependsOn(f, v))
  if cn.isEmpty && cd.isEmpty then None
  else
    val rest = if rd.isEmpty then product(rn) else Ratio(product(rn), product(rd))
    val r    = resolve(rest, v, subDepth)
    Option.when(!containsIntegral(r)) {
      val c = if cd.isEmpty then product(cn) else Ratio(product(cn), product(cd))
      timesConst(c, r)
    }

/** Rule-table implementation of [[integrate]], threading the parts-recursion `depth`.
 *
 *  @param e     the integrand
 *  @param v     the integration variable
 *  @param depth current integration-by-parts recursion depth
 *  @return an antiderivative of `e`, or `_Integral(e, v)` when no rule fires
 */
private def integrateImpl(e: _Expression, v: _Variable, depth: Int)(using t: Tier): _Expression = e match
  // Element-wise containers (see core._ElementWise): integrate each child. Must
  // precede the constant rule below, which would otherwise wrap a v-independent
  // matrix in the scalar node Product(matrix, v) instead of integrating per element.
  case ew: _ElementWise => ew.rebuild(ew.children.map(integrateImpl(_, v, depth)))

  // F_0320: a series node stands for a polynomial -- integrate the series it computes (the twin of
  // the `derive` arms); a series that declines keeps the node.
  case s: _Taylor  => seriesPolynomial(s).fold(_Integral(e, v))(integrateImpl(_, v, depth))
  case s: _Pade    => s.detailed(new Environment()).fold(_ => _Integral(e, v), integrateImpl(_, v, depth))
  case s: _Laurent => s.detailed(new Environment()).fold(_ => _Integral(e, v), integrateImpl(_, v, depth))

  // An integral of an integral: the inner one closed first, since integral(1, t) is t and not a constant (F_0548).
  case _Integral(inner, iv) => integrateImpl(inner, iv, depth) match
    case _: _Integral => if dependsOn(e, v) then _Integral(e, v) else Product(e, v)
    case closed       => integrateImpl(closed, v, depth)

  // integral(c, v) = c*v          (c independent of v)
  case _ if !dependsOn(e, v) => Product(e, v)

  // linearity: integral(a + b, v) = integral(a, v) + integral(b, v)
  case Sum(a, b) => Sum(integrateImpl(a, v, depth), integrateImpl(b, v, depth))

  // constant multiple: integral(c*f, v) = c * integral(f, v)
  case Product(a, b) if !dependsOn(a, v) => Product(a, integrateImpl(b, v, depth))
  case Product(a, b) if !dependsOn(b, v) => Product(b, integrateImpl(a, v, depth))

  // constant denominator: integral(f/c, v) = (integral(f, v))/c
  case Ratio(a, b) if !dependsOn(b, v) => Ratio(integrateImpl(a, v, depth), b)

  // the bare variable: integral(v, v) = v^2/2   (Power rule below only sees v wrapped in Power)
  case x: _Variable if x.variable == v.variable => Ratio(Power(v, t.n(2)), t.n(2))

  // trigonometric power reduction (must precede the generic power rule, which would
  // otherwise see the non-linear base sin(u)/cos(u) and give up):
  //   integral(sin^n(u), v) and integral(cos^n(u), v) for integer n in [2, MaxReductionPower],
  //   u linear in v. Recurses down to the n=1 (Sin/Cos primitives) or n=0 (constant) cases.
  case Power(Sin(u), _Number(n)) if isReduciblePower(n) =>
    reduceSinCosPower(isSin = true, u, n.toInt, v, depth).getOrElse(_Integral(e, v))
  case Power(Cos(u), _Number(n)) if isReduciblePower(n) =>
    reduceSinCosPower(isSin = false, u, n.toInt, v, depth).getOrElse(_Integral(e, v))

  // tan/cot/sec/csc power reduction, same placement rationale as sin/cos:
  //   integer n in [2, MaxReductionPower], u linear in v. The n=1 base cases live in the
  //   data-driven table, so the reducers recurse through `resolve` (which consults it).
  case Power(Tg(u), _Number(n)) if isReduciblePower(n) =>
    reduceTanCotPower(isTan = true, u, n.toInt, v).getOrElse(_Integral(e, v))
  case Power(Cot(u), _Number(n)) if isReduciblePower(n) =>
    reduceTanCotPower(isTan = false, u, n.toInt, v).getOrElse(_Integral(e, v))
  case Power(Sec(u), _Number(n)) if isReduciblePower(n) =>
    reduceSecCscPower(isSec = true, u, n.toInt, v).getOrElse(_Integral(e, v))
  case Power(Csc(u), _Number(n)) if isReduciblePower(n) =>
    reduceSecCscPower(isSec = false, u, n.toInt, v).getOrElse(_Integral(e, v))

  // hyperbolic sinh/cosh power reduction — same placement rationale.
  case Power(Sinh(u), _Number(n)) if isReduciblePower(n) =>
    reduceSinhCoshPower(isSinh = true, u, n.toInt, v).getOrElse(_Integral(e, v))
  case Power(Cosh(u), _Number(n)) if isReduciblePower(n) =>
    reduceSinhCoshPower(isSinh = false, u, n.toInt, v).getOrElse(_Integral(e, v))

  // power rule over a linear argument u (slope a):
  //   integral(u^n, v) = u^(n+1) / (a*(n+1))   for n != -1
  //   integral(u^-1, v) = log(u) / a            for n = -1
  // The EXACT exponent first (F_0171): `_Number(n)` is a widening extractor and would rebuild
  // `n + 1` as a Double.
  case Power(u, r: _Rational) => linearSlope(u, v) match
    case Some(a) if r == _Rational(-1) => overSlope(Ln(u), a)
    case Some(a) =>
      val r1 = r.add(_Rational(1))
      Ratio(Power(u, r1), Product(a, r1).eval(EmptyEnv).fold(_ => Product(a, r1), identity))
    case None => _Integral(e, v)
  case Power(u, _Number(n)) => linearSlope(u, v) match
    case Some(a) if n == -1.0 => overSlope(Ln(u), a)
    case Some(a)              => Ratio(Power(u, _Number(n + 1)), Product(a, _Number(n + 1)).eval(EmptyEnv).fold(_ => Product(a, _Number(n + 1)), identity))
    case None                 => _Integral(e, v)

  // integral(a/(1 + u^2), v) = a*atan(u)/slope   (standard atan primitive; linear-arg chain rule)
  // Both orderings of the denominator sum are matched (1+u^2 and u^2+1).
  case Ratio(a, Sum(_Number(1.0), Power(u, _Number(2.0)))) if !dependsOn(a, v) =>
    linearSlope(u, v) match
      case Some(s) => timesConst(a, overSlope(Atan(u), s))
      case None    => _Integral(e, v)

  case Ratio(a, Sum(Power(u, _Number(2.0)), _Number(1.0))) if !dependsOn(a, v) =>
    linearSlope(u, v) match
      case Some(s) => timesConst(a, overSlope(Atan(u), s))
      case None    => _Integral(e, v)

  // integral(a/sqrt(1 - u^2), v) = a*asin(u)/slope  (standard asin primitive; linear-arg chain rule)
  case Ratio(a, Power(Sum(_Number(1.0), Product(_Number(-1.0), Power(u, _Number(2.0)))), _Number(0.5)))
      if !dependsOn(a, v) =>
    linearSlope(u, v) match
      case Some(s) => timesConst(a, overSlope(Asin(u), s))
      case None    => _Integral(e, v)

  // General rational function N(v)/D(v) (both polynomials in v): long division for
  // improper fractions, then partial fractions on the proper part (log for linear
  // denominators, completing the square for quadratics, residue logs for deg>=3 with
  // distinct real roots). Placed after the specific atan/asin ratio rules (which give
  // cleaner closed forms for their shapes) but before the constant-numerator log rule,
  // which would otherwise capture a polynomial-denominator ratio and give up on it.
  // Non-polynomial operands / out-of-scope root structures -> None -> stays symbolic.
  // In the exact tier the rational tier runs over the rationals first (F_0171 phase C); where it
  // declines (an irreducible factor of degree >= 3), the Double tier answers.
  case Ratio(num, den) if dependsOn(den, v) =>
    (if t.exact then integrateRationalExact(num, den, v) else None)
      .orElse(integrateRational(num, den, v)).getOrElse(_Integral(e, v))

  // integral(c/u, v) = c*log(u)/a   (reciprocal written as a Ratio rather than Power(u, -1))
  case Ratio(a, u) if !dependsOn(a, v) => linearSlope(u, v) match
    case Some(s) => timesConst(a, overSlope(Ln(u), s))
    case None    => _Integral(e, v)

  // exponential / trigonometric primitives over a linear argument u (slope a):
  case Exp(u) => linearSlope(u, v) match
    case Some(a) => overSlope(Exp(u), a)
    case None    => _Integral(e, v)

  case Sin(u) => linearSlope(u, v) match
    case Some(a) => overSlope(Product(t.n(-1), Cos(u)), a)
    case None    => _Integral(e, v)

  case Cos(u) => linearSlope(u, v) match
    case Some(a) => overSlope(Sin(u), a)
    case None    => _Integral(e, v)

  // Heaviside step: ∫ step(u) dv = u·step(u) / a  (u = a·v + b linear, chain rule 1/a).
  // Verified by differentiation: d/dv [u·step(u)/a] = (du/dv)·step(u)/a + u·dirac(u)/a
  // and u·δ(u) = 0 in the distributional sense, leaving step(u).
  case _Heaviside(u) => linearSlope(u, v) match
    case Some(a) => overSlope(Product(u, _Heaviside(u)), a)
    case None    => _Integral(e, v)

  // Integration by parts for a product of two v-dependent factors (the earlier
  // constant-multiple Product cases already peeled any v-free factor, so both
  // factors here depend on v). LIATE selects u/dv; stays symbolic if parts cannot
  // reduce the resulting sub-integral.
  case Product(f, g) => partsProduct(f, g, v, depth).getOrElse(_Integral(e, v))

  // Standalone logarithm: integral(ln(u), v) via parts with dv = 1 (u linear in v).
  case Ln(u) if depth < MaxPartsDepth && linearSlope(u, v).isDefined =>
    applyParts(e, t.n(1), v, depth).getOrElse(_Integral(e, v))
  case LogBase(u, b) if depth < MaxPartsDepth && !dependsOn(b, v) && linearSlope(u, v).isDefined =>
    applyParts(e, t.n(1), v, depth).getOrElse(_Integral(e, v))

  // Standalone arctan: integral(atan(u), v) via parts with dv = 1 (u linear in v). The
  // resulting integral(u'/(1 + u^2)) closes through the rational-function tier above.
  // (asin/acos are not added: their parts step needs integral(x/sqrt(1 - x^2)), which is
  // not a rational function and has no rule -- their parts attempt would just bail.)
  case Atan(u) if depth < MaxPartsDepth && linearSlope(u, v).isDefined =>
    applyParts(e, t.n(1), v, depth).getOrElse(_Integral(e, v))

  // No rule (tan, standalone inverse trig, non-linear compositions, cyclic parts):
  // stay symbolic.
  case _ => _Integral(e, v)
