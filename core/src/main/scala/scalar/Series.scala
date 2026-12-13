package it.grypho.scala.leonardo
package scalar

import core.*


/** Highest Taylor order [[taylorSeries]] will expand.
 *
 *  Matches `Expand`'s integer-power cap of 20.  **It does not bound the work on its own** —
 *  a composite function's derivatives grow exponentially with the order — which is what
 *  [[MaxDerivativeNodes]] is for (F_0077).  Beyond the cap the `_Taylor` node stays symbolic.
 *  The **default** of [[core.Limit.MaxTaylorOrder]] (F_0124): the series nodes read their
 *  environment's value, and so do [[laurentSeries]] and [[padeApproximant]].
 */
val MaxTaylorOrder: Int = Limit.MaxTaylorOrder.default.toInt


/** Returns `true` when an unevaluated `_Derivative` survives anywhere in `e`.
 *
 *  The Taylor coefficients are built from repeated differentiation, and `derive` returns
 *  the `_Derivative` node itself for anything outside its rule table (`Gamma`, `fact`, an
 *  integral in an unrelated variable, ...).  A series whose coefficients contain such a
 *  node is not a polynomial and is worse than no answer, so its presence is the signal to
 *  stay symbolic -- the same guard `SolveODESymbolic` applies to a surviving `_Integral`.
 */
private def hasDerivative(e: _Expression): Boolean = e match
  case _: _Derivative => true
  case other          => other.children.exists(hasDerivative)


/** The most nodes one derivative inside a series may have (F_0077).
 *
 *  **The order cap does not bound the work; this does.**  The `k`-th derivative of a composite
 *  function grows by a factor of 2 to 8.5 per order even simplified, so `MaxTaylorOrder = 20`
 *  was unreachable for `exp(sin(x))` by orders of magnitude.  **Set on the slowest platform**
 *  (F_0078's rule, applied to time): a derivative step costs about 4 µs per node on Node against
 *  0.2 µs on the JVM, and one step multiplies the count by up to ~8.5 — so at this budget the
 *  worst refusal measured costs ~1.1 s in the browser and well under 0.1 s on the JVM.  F_0077
 *  first set 250 000 from the JVM alone, which left a browser refusal at ~15 s — found when the
 *  suite's timing test ran on Node.  Since F_0085 it bounds only the **fallback**: the
 *  power-series engine computes every covered function without differentiating, and only a
 *  subexpression it does not cover (`erf`, the special functions) pays this cost.  A derivative
 *  past it makes the series decline with a reason.  The **default** of
 *  [[core.Limit.MaxDerivativeNodes]] (F_0124).
 */
val MaxDerivativeNodes: Int = Limit.MaxDerivativeNodes.default.toInt

/** The raw (unsimplified) derivative's node budget for a simplified budget `maxNodes`: refused
 *  before `simplifyFully`, which is the expensive half of a step. */
private def rawNodeBudget(maxNodes: Int): Int = math.min(10L * maxNodes, Int.MaxValue - 1L).toInt

/** `f, f', f'', …` within `maxNodes` nodes each, each **simplified before the next is taken**;
 *  an element past the budget, and every one after it, is the reason.
 *
 *  [[deriveN]] folds [[derive]] with no simplification between steps, so the `k`-th derivative
 *  of a composite carries every product-rule term of every earlier step.  Simplifying each step
 *  gains a factor of 1 to 8 (F_0077, measured) but leaves the growth exponential — `simplify`
 *  does no common-factor cancellation — which is why the budget exists.  Lazy, so a series that
 *  aborts early differentiates no further.  `deriveN` itself is unchanged: its result is public
 *  API whose shape callers may rely on.
 */
private def boundedDerivatives(e: _Expression, v: _Variable,
                               maxNodes: Int): LazyList[Either[String, _Expression]] =
  def tooLarge(k: Int) = s"the derivative of order $k has more than $maxNodes nodes"
  val maxRaw = rawNodeBudget(maxNodes)
  LazyList.iterate((Right(e): Either[String, _Expression], 0)) { (prev, k) =>
    val next = prev.flatMap { d =>
      val raw = derive(d, v)
      if nodeCountUpTo(raw, maxRaw) > maxRaw then Left(tooLarge(k + 1))
      else
        val s = simplifyFully(raw)
        Either.cond(nodeCountUpTo(s, maxNodes) <= maxNodes, s, tooLarge(k + 1))
    }
    (next, k + 1)
  }.map(_._1)

/** The derivatives of orders `0 .. order`, or why they cannot all be had: the size budget, or
 *  an order at which `derive` has no rule (a series carrying a `_Derivative` is worse than none). */
private[scalar] def seriesDerivatives(e: _Expression, v: _Variable, order: Int,
                                      maxNodes: Int = MaxDerivativeNodes): Either[String, Vector[_Expression]] =
  @annotation.tailrec
  def go(ds: LazyList[Either[String, _Expression]], k: Int, built: Vector[_Expression]): Either[String, Vector[_Expression]] =
    if k > order then Right(built)
    else ds.head match
      case Left(why)                   => Left(why)
      case Right(d) if hasDerivative(d) => Left(s"no derivative rule applies at order $k")
      case Right(d)                    => go(ds.tail, k + 1, built :+ d)
  go(boundedDerivatives(e, v, maxNodes), 0, Vector.empty)

/** The node count of `e`, counted no further than `limit + 1`, so counting costs at most the
 *  budget it checks.  Iterative: a derivative is a tree, but a long one must not recurse. */
private[scalar] def nodeCountUpTo(e: _Expression, limit: Int): Int =
  @annotation.tailrec
  def go(pending: List[_Expression], n: Int): Int =
    if n > limit then n
    else pending match
      case Nil          => n
      case head :: rest => go(head.children ::: rest, n + 1)
  go(List(e), 0)


/** Expands `e` as a [[https://en.wikipedia.org/wiki/Taylor_series Taylor polynomial]] in `v` about `point`, to and including order `order`.
 *
 *  `Σ(k = 0 to order) f⁽ᵏ⁾(point) / k! · (v − point)ᵏ`, built from
 *  truncated power-series arithmetic (`powerSeries`, F_0085), the derivative path — each
 *  derivative held within [[MaxDerivativeNodes]] — taken only for a subexpression the arithmetic
 *  does not cover.  The
 *  result is run through [[simplifyFully]], which collapses the `k = 0` term's
 *  `(v − point)⁰` to `1` and folds the constant coefficients.
 *
 *  `point` need not be numeric: expanding about a symbolic centre `a` is meaningful and
 *  yields a polynomial in `(v − a)` with `f⁽ᵏ⁾(a)` coefficients.
 *
 *  @param e     the expression to expand
 *  @param v     the expansion variable; it appears **free** in the result, so it is not a
 *               binder in the `_Derivative` sense
 *  @param point the centre of the expansion
 *  @param order the highest power retained; must be in `0 .. MaxTaylorOrder`
 *  @return the truncated series, or `None` when the order is out of range, some
 *          coefficient could not be differentiated, or a derivative exceeds
 *          [[MaxDerivativeNodes]] (`taylorDetailed` says which)
 */
def taylorSeries(
    e: _Expression, v: _Variable, point: _Expression, order: Int
): Option[_Expression] =
  taylorDetailed(e, v, point, order).toOption

/** [[taylorSeries]] under the caller's budgets (F_0124): the order is capped by
 *  `limits(Limit.MaxTaylorOrder)` and each fallback derivative by `Limit.MaxDerivativeNodes`.
 *
 *  @param e      the expression to expand
 *  @param v      the expansion variable
 *  @param point  the centre of the expansion
 *  @param order  the highest power retained
 *  @param limits the work budgets
 *  @return the truncated series, or `None` under the same conditions as [[taylorSeries]]
 */
def taylorSeries(
    e: _Expression, v: _Variable, point: _Expression, order: Int, limits: Limits
): Option[_Expression] =
  taylorDetailed(e, v, point, order, limits).toOption

/** [[taylorSeries]], with the reason when there is no series (F_0052 Decision A).
 *
 *  @param e     the expression to expand
 *  @param v     the expansion variable
 *  @param point the centre of the expansion
 *  @param order the highest power retained
 *  @param limits the work budgets: the order cap and the fallback's derivative nodes
 *  @return the truncated series, or why it was declined
 */
private[leonardo] def taylorDetailed(
    e: _Expression, v: _Variable, point: _Expression, order: Int, limits: Limits = Limits.Default
): Either[String, _Expression] =
  taylorDetailedIn(e, v, point, order, limits, _Rational.containsExact(e) || _Rational.containsExact(point))

/** [[taylorDetailed]] in a tier the caller decided (F_0171): `_Taylor` reads it from the body and
 *  the bound values of its free names.
 *
 *  @param exact whether the invented constants and the coefficients are built exact
 */
private[leonardo] def taylorDetailedIn(
    e: _Expression, v: _Variable, point: _Expression, order: Int, limits: Limits, exact: Boolean
): Either[String, _Expression] =
  if order < 0 || order > limits(Limit.MaxTaylorOrder) then Left(orderRangeTo(limits(Limit.MaxTaylorOrder)))
  else
    // F_0085: the coefficients come from the power-series engine, which falls back to the
    // derivative path (and its budget) only for a subtree it does not cover. The constants the
    // assembly invents -- the -1 and each exponent -- are built in the input's tier.
    def lit(k: Int): _Expression = if exact then _Rational(k) else _Number(k)
    powerSeriesIn(e, v, point, order, limits.count(Limit.MaxDerivativeNodes), exact).map { cs =>
      val shifted = Sum(v, Product(lit(-1), point))
      val terms = cs.zipWithIndex.map((c, k) => Product(c, Power(shifted, lit(k))): _Expression)
      simplifyFullyInTier(terms.reduceLeft(Sum.apply), exact)
    }

/** The reason for an order outside `0 .. MaxTaylorOrder`. */
private[leonardo] val orderRange: String = orderRangeTo(MaxTaylorOrder)

/** The reason for an order outside `0 .. max`, `max` the environment's order cap. */
private[leonardo] def orderRangeTo(max: Long): String = s"the order must be a whole number from 0 to $max"


/** Expands `e` as a Maclaurin polynomial — the Taylor series about zero.
 *
 *  Sugar over [[taylorSeries]] with `point = 0`, not a separate algorithm; the grammar's
 *  `maclaurin(e, v, n)` desugars to `taylor(e, v, 0, n)` in the same way `log(x)`
 *  desugars to `LogBase(x, 10)`.
 *
 *  @param e     the expression to expand
 *  @param v     the expansion variable
 *  @param order the highest power retained
 *  @return the truncated series, or `None` under the same conditions as [[taylorSeries]]
 */
def maclaurinSeries(e: _Expression, v: _Variable, order: Int): Option[_Expression] =
  taylorSeries(e, v, _Number(0), order)


/** Expands `e` as a [[https://en.wikipedia.org/wiki/Laurent_series Laurent series]] about an isolated singularity at `point`.
 *
 *  `Σ(k = −m to n) c_k · (v − point)ᵏ` — a Taylor series extended with a **principal part**
 *  of `m` negative powers, which is what makes it work where Taylor cannot.
 *
 *  **The method is one line; the difficulty is entirely in the first step.**  For a pole of
 *  order `m` at `a`, the function `g(v) = (v − a)^m · f(v)` is *regular* at `a`, so it can be
 *  expanded by [[taylorSeries]] to order `m + n` and every exponent shifted down by `m`.
 *
 *  **Multiplying is not cancelling, and that is the trap.**  Taylor coefficients are
 *  instantiated with `substitute(v := a)`.  If the product is still *written* as
 *  `(v − a)^m · N(v)/D(v)` with the factor still present in `D`, then every coefficient
 *  evaluates `0/0` and comes back `NaN` — the series would be silently wrong rather than
 *  absent.  So the product is simplified first and then **verified**: any coefficient that
 *  does not fold to a finite number aborts the whole expansion.  This is the
 *  [[hasDerivative]] give-up rule applied to a different failure mode.
 *
 *  @param e     the expression to expand
 *  @param v     the expansion variable; it appears **free** in the result, like [[taylorSeries]]
 *  @param point the singularity to expand about
 *  @param m     the order of the pole, i.e. the length of the principal part
 *  @param n     the highest non-negative power retained
 *  @param env   bindings, used to verify the coefficients are finite
 *  @return the truncated Laurent series, or `None` when it cannot be produced honestly
 */
def laurentSeries(
    e: _Expression, v: _Variable, point: _Expression, m: Int, n: Int, env: Environment
): Option[_Expression] =
  laurentDetailed(e, v, point, m, n, env).toOption

/** [[laurentSeries]], with the reason when there is no series (F_0052 Decision A).
 *
 *  @param e     the expression to expand
 *  @param v     the expansion variable
 *  @param point the singularity
 *  @param m     the pole order
 *  @param n     the highest non-negative power retained
 *  @param env   bindings, used to verify the coefficients are finite
 *  @return the truncated Laurent series, or why it was declined
 */
private[leonardo] def laurentDetailed(
    e: _Expression, v: _Variable, point: _Expression, m: Int, n: Int, env: Environment
): Either[String, _Expression] =
  val maxOrder = env.limits(Limit.MaxTaylorOrder)
  if m < 0 || n < 0 || m.toLong + n > maxOrder then
    Left(s"the pole order and the order must be whole numbers summing to at most $maxOrder")
  // A removable singularity has no principal part, so this *is* a Taylor series. Returning
  // it beats erroring: the caller asked the right question and there simply are no negative
  // powers.
  else if m == 0 then taylorDetailed(e, v, point, n, env.limits)
  else
    // Every constant here is built in the input's tier (F_0210): the shift's `−1` and the
    // exponents were `_Number`s, so an exact series came back in decimals.
    given lt: Tier = Tier(_Rational.containsExactIn(e, env) || _Rational.containsExactIn(point, env))
    val shifted = simplifyFully(Sum(v, Product(lt.n(-1), point)))
    regularise(e, v, point, shifted, m, env)
      .toRight(s"the pole at $point could not be cleared from the denominator")
      .flatMap { (regular, effectiveM) =>
        // The order actually cleared may exceed the requested `m` (structuralRegularise), so
        // the cap is checked again on it: `1/x^1000` asked for `m = 1` and built a 1000-term
        // series whose simplification overflowed the stack (F_0180).
        if effectiveM.toLong + n > maxOrder then
          Left(s"the pole at $point has order $effectiveM; the orders must sum to at most $maxOrder")
        else
          laurentCoefficients(regular, v, point, effectiveM + n, env)
            .map(cs => simplifyFullyInTier(assembleLaurent(cs, shifted, effectiveM), lt.exact))
      }

/** Produces `g(v) = (v − a)^m · f(v)` **cancelled**, not merely multiplied out.
 *
 *  `simplifyFully` does *not* cancel `(v − a) · 1/(v − a)` — it leaves the product standing —
 *  and the resulting `0/0` coefficients are then masked by `Product.eval`'s zero
 *  short-circuit, which answers `0` for `0 · (1/0)`.  So the naive route produces a
 *  confidently wrong series rather than an obviously broken one, and two real routes are
 *  needed instead:
 *
 *  1. **Structural** — when `f` is `N / (v − a)^k`, the factor is visible and the answer is
 *     exact by construction.  This is what covers non-rational numerators like `sin(v)/v²`.
 *  2. **Rational deflation** — divide `(v − a)` out of the denominator `m` times by
 *     synthetic division, rejecting if any step leaves a remainder (which would mean `a` is
 *     not a root to that multiplicity).
 *
 *  Anything else gives up rather than guessing.
 *
 *  Returns the regularised `g` **and the exponent actually used**, which need not be the
 *  requested `m`: see [[structuralRegularise]].
 */
private def regularise(f: _Expression, v: _Variable, point: _Expression, shifted: _Expression,
                       m: Int, env: Environment)(using Tier): Option[(_Expression, Int)] =
  structuralRegularise(f, shifted, m)
    .orElse(rationalRegularise(f, v, point, m, env).map(g => (g, m)))

/** Route 1: recognise `N / (v − a)^k` and cancel the factor symbolically.
 *
 *  **`k` may exceed the requested `m`, and that is not an error.**  The pole *order* and the
 *  denominator's *written power* are different numbers whenever the numerator also vanishes:
 *  `sin(v)/v²` has a simple pole, because `sin v ~ v`, yet clearing the denominator takes two
 *  factors.  Regularising by `k` and shifting by `k` yields the same series — the extra
 *  leading coefficients simply come out zero — so the request is honoured rather than
 *  refused, and the returned exponent says which was used.
 */
private def structuralRegularise(f: _Expression, shifted: _Expression,
                                 m: Int)(using t: Tier): Option[(_Expression, Int)] = f match
  case Ratio(n, d) =>
    // `N/(c·(v − a)ᵏ)` too, `c` free of the variable (F_0210): `1/(3x²)` missed this route and
    // went to the floating-point deflation.
    val (scale, rest) = d match
      case Product(c, r) if c.freeVars.intersect(shifted.freeVars).isEmpty && poleFactorPower(r, shifted).isDefined => (Some(c), r)
      case _ => (None, d)
    val num = scale.fold(n)(c => Ratio(n, c))
    poleFactorPower(rest, shifted).map { k =>
      if k <= m then (simplifyFully(Product(num, Power(shifted, t.n(m - k)))), m)
      else (num, k)
    }
  case _ => None

/** `Some(k)` when `d` is exactly `(v − a)^k`, for a positive integer `k`. */
private def poleFactorPower(d: _Expression, shifted: _Expression): Option[Int] =
  simplifyFully(d) match
    case Power(b, RuleValue(k)) if k.isWhole && k > 0 && sameExpression(b, shifted) => Some(k.toInt)
    case other if sameExpression(other, shifted)                                  => Some(1)
    case _                                                                        => None

/** Structural equality up to simplification: `a - b` collapses to a literal zero. */
private def sameExpression(a: _Expression, b: _Expression): Boolean =
  simplifyFully(Sum(a, Product(_Number(-1), b))) match
    case RuleValue(0.0) => true
    case _              => false

/** Route 2: divide `(v − a)` out of the denominator `m` times by synthetic division. */
private def rationalRegularise(f: _Expression, v: _Variable, point: _Expression,
                               m: Int, env: Environment): Option[_Expression] =
  point.eval(env) match
    case Right(_Number(a)) if a.isFinite =>
      rationalCoeffsIn(f, v, env).flatMap { (num, den) =>
        (1 to m).foldLeft(Option(den))((acc, _) => acc.flatMap(d => deflateExact(d, a)))
          .map(d => simplifyFully(Ratio(polyToExpr(num, v), polyToExpr(d, v))))
      }
    case _ => None

/** Divides `cs` by `(v − root)`, or `None` when that leaves a remainder.  The remainder is
 *  `p(root)`, judged against the terms that form it, `Σ|cᵢ||root|ⁱ` (F_0259): against
 *  `max(1, max|cᵢ|)` an absolute floor read `1e-8·x² − 2e-8` as vanishing at `1` and gave `laurent`
 *  a pole at a regular point. */
private def deflateExact(cs: Vector[Double], root: Double): Option[Vector[Double]] =
  if degreeOf(cs) < 1 then None      // cs is magnitude-trimmed (F_0125)
  else
    val desc      = cs.reverse
    val out       = desc.tail.scanLeft(desc.head)((acc, c) => acc * root + c)
    val remainder = out.last
    val terms     = cs.zipWithIndex.map((c, i) => math.abs(c) * math.pow(math.abs(root), i)).sum
    Option.when(math.abs(remainder) <= 1e-7 * terms)(out.init.reverse)

/** Rebuilds a dense coefficient vector as an expression in `v`. */
private def polyToExpr(cs: Vector[Double], v: _Variable): _Expression =
  val terms = cs.zipWithIndex.collect {
    case (c, 0) if c != 0.0 => _Number(c): _Expression
    case (c, 1) if c != 0.0 => Product(_Number(c), v): _Expression
    case (c, k) if c != 0.0 => Product(_Number(c), Power(v, _Number(k))): _Expression
  }
  if terms.isEmpty then _Number(0) else terms.reduceLeft(Sum.apply)

/** The Taylor coefficients of the regularised `g`, or `None` if any is not finite.
 *
 *  The finiteness check is the whole point: a surviving `(v − a)` in a denominator shows up
 *  here as a `NaN`, and emitting the series anyway would be worse than refusing.  A
 *  *symbolic* coefficient is fine — expanding about a free centre is meaningful — so only a
 *  concrete non-finite value rejects.
 */
private def laurentCoefficients(
    g: _Expression, v: _Variable, point: _Expression, order: Int, env: Environment
): Either[String, Vector[_Expression]] =
  powerSeries(g, v, point, order, env.limits.count(Limit.MaxDerivativeNodes)).flatMap { cs =>
    cs.zipWithIndex.collectFirst { case (c, k) if !isFiniteCoefficient(c, env) => k } match
      case Some(k) => Left(s"the coefficient of order $k is not finite")
      case None    => Right(cs)
  }

/** Whether a coefficient is usable.
 *
 *  **"Still symbolic" is not good enough**, and getting that wrong is how a bad series
 *  escapes.  `1.0 / 0.0` and `0.0 / 0.0` do not fold to a number — they stay `Left`, because
 *  `Ratio.eval` declines a zero denominator rather than producing an infinity.  A guard that
 *  accepted every `Left` therefore passed exactly the coefficients it existed to reject.
 *
 *  The distinction that matters is whether the residue is *genuinely* symbolic.  A
 *  coefficient with free variables is fine — expanding about a symbolic centre is
 *  meaningful.  A **closed** expression that still refused to fold is a failed computation,
 *  and it is rejected.
 */
private def isFiniteCoefficient(c: _Expression, env: Environment): Boolean =
  c.eval(env) match
    case Right(_Number(d))  => d.isFinite
    case Right(_)           => true
    case Left(residual)     => residual.freeVars.nonEmpty

/** Builds `Σ c_k · (v − a)^(k − m)` from coefficients indexed from `k = 0`. */
private def assembleLaurent(cs: Vector[_Expression], shifted: _Expression, m: Int)(using t: Tier): _Expression =
  val terms = cs.zipWithIndex.map { (c, k) =>
    val power = k - m
    if power == 0 then c
    else if power > 0 then Product(c, Power(shifted, t.n(power)))
    // A negative power is written as a division rather than `Power(_, -k)`, so the printed
    // form reads as a principal part and re-parses to the same tree.
    else Ratio(c, Power(shifted, t.n(-power)))
  }
  terms.reduceLeft(Sum.apply)


/** Highest Fourier order [[fourierSeries]] will compute.
 *
 *  Each order costs two definite integrations, so the work is linear in the order but the
 *  constant is large (Simpson uses `max(precision * 200, 100)` intervals per integral).
 *  Capped at the same 20 as [[MaxTaylorOrder]] and `Expand`'s power cap.  The **default** of
 *  [[core.Limit.MaxFourierOrder]] (F_0124), which [[fourierSeries]] reads from its environment.
 */
val MaxFourierOrder: Int = Limit.MaxFourierOrder.default.toInt


/** Expands `e` as a truncated Fourier series in `v` over one period, centred on zero.
 *
 *  `a₀/2 + Σ(k = 1 .. order) [ a_k·cos(kωv) + b_k·sin(kωv) ]` with `ω = 2π/T` and
 *
 *  {{{
 *  a_k = (2/T) ∫ f(t)·cos(kωt) dt      b_k = (2/T) ∫ f(t)·sin(kωt) dt
 *  }}}
 *
 *  both taken over `[−T/2, T/2]`.  The coefficients are computed **numerically**, by
 *  handing each integrand to `_DefIntegral` — which means this needs a real
 *  `Environment` (unlike [[taylorSeries]], which is purely symbolic) and that `period`
 *  must be a concrete positive number.
 *
 *  Coefficients are **not** thresholded.  A term that vanishes analytically — every sine
 *  coefficient of an even function, say — comes back at the integrator's noise floor
 *  rather than exactly zero, and is kept.  Chopping it would mean inventing an epsilon
 *  and silently discarding genuinely small coefficients; following the library's rule
 *  that cleanup is a *display* concern, the noise is left visible instead.
 *
 *  @param e      the expression to expand
 *  @param v      the expansion variable; free in the result, as in [[taylorSeries]]
 *  @param period the period `T`; must be finite and strictly positive
 *  @param order  the highest harmonic retained; must be in `0 .. MaxFourierOrder`
 *  @param env    environment used to evaluate the coefficient integrals
 *  @return the truncated series, or `None` when an argument is out of range or some
 *          coefficient integral does not reduce to a number
 */
def fourierSeries(
    e: _Expression, v: _Variable, period: Double, order: Int, env: Environment
): Option[_Expression] =
  if order < 0 || order > env.limits(Limit.MaxFourierOrder) then None
  else if !(period > 0.0) || period.isInfinite || period.isNaN then None
  else
    val halfT = period / 2.0
    val omega = 2.0 * math.Pi / period

    /** (2/T) times the integral of `e * weight` over one period, or None. */
    def coefficient(weight: _Expression): Option[Double] =
      _DefIntegral(Product(e, weight), v, _Number(-halfT), _Number(halfT)).eval(env) match
        case Right(_Number(d)) if d.isFinite => Some(2.0 / period * d)
        case _                                              => None

    /** The harmonic argument `k*omega*v`. */
    def harmonic(k: Int): _Expression = Product(_Number(k * omega), v)

    // a0/2 is the mean value over the period; the k >= 1 harmonics follow.
    coefficient(_Number(1)).flatMap { a0 =>
      val terms = (1 to order).foldLeft(Option(Vector[_Expression](_Number(a0 / 2.0)))) { (acc, k) =>
        acc.flatMap { built =>
          for ak <- coefficient(Cos(harmonic(k))); bk <- coefficient(Sin(harmonic(k)))
          yield built :+ Product(_Number(ak), Cos(harmonic(k)))
                       :+ Product(_Number(bk), Sin(harmonic(k)))
        }
      }
      terms.map(ts => simplifyFully(ts.reduceLeft(Sum.apply)))
    }

/** The Maclaurin coefficients `c_k = f⁽ᵏ⁾(0)/k!` for `k = 0 .. upTo`, as plain numbers.
 *
 *  Every coefficient must fold to a finite number in `env`; a symbolic one, or a
 *  derivative outside `derive`'s rule table, aborts the whole vector.  Used by
 *  [[padeApproximant]], which needs the coefficients numerically to solve a linear system.
 */
private def maclaurinCoefficients(
    e: _Expression, v: _Variable, upTo: Int, env: Environment
): Either[String, Vector[Double]] =
  powerSeries(e, v, _Number(0), upTo, env.limits.count(Limit.MaxDerivativeNodes)).flatMap { cs =>
    cs.zipWithIndex.foldLeft(Right(Vector.empty): Either[String, Vector[Double]]) { case (acc, (c, k)) =>
      acc.flatMap { built =>
        c.eval(env) match
          case Right(_Number(d)) if d.isFinite => Right(built :+ d)
          case _ => Left(s"the Maclaurin coefficient of order $k is not a finite number")
      }
    }
  }


/** The Padé approximant `[m/n]` of `e` about zero: the rational function `P/Q` with
 *  `deg P ≤ m`, `deg Q ≤ n` and `Q(0) = 1` whose Maclaurin series agrees with `e`'s
 *  through order `m + n`.
 *
 *  Often a far better approximation than the Taylor polynomial of the same total degree,
 *  because a rational function can model a nearby pole that no polynomial can.
 *
 *  Construction: normalising `q₀ = 1`, matching the series through order `m + n` gives the
 *  `n × n` linear system `Σ(j = 1..n) q_j·c_{m+k-j} = −c_{m+k}` for `k = 1..n` (with
 *  `c_i = 0` for `i < 0`), after which `p_k = c_k + Σ(j = 1..min(k,n)) q_j·c_{k-j}`.
 *
 *  The system is solved with `core._MatrixValue.inverse`, **not** `equation.solveSystem`:
 *  `equation` imports `scalar`, so reaching the other way would be a dependency cycle.
 *  `core` is the common layer both can use.
 *
 *  @param e   the expression to approximate
 *  @param v   the variable; free in the result
 *  @param m   the numerator degree
 *  @param n   the denominator degree
 *  @param env environment in which the coefficients must fold to numbers
 *  @return the rational approximant, or `None` when a degree is out of range, a
 *          coefficient will not reduce, or the system is singular (no `[m/n]` approximant
 *          exists in normal form)
 */
def padeApproximant(
    e: _Expression, v: _Variable, m: Int, n: Int, env: Environment
): Option[_Expression] =
  padeDetailed(e, v, m, n, env).toOption

/** [[padeApproximant]], with the reason when there is no approximant (F_0052 Decision A).
 *
 *  @param e   the expression to approximate
 *  @param v   the variable
 *  @param m   the numerator degree
 *  @param n   the denominator degree
 *  @param env environment in which the coefficients must fold to numbers
 *  @return the rational approximant, or why it was declined
 */
private[leonardo] def padeDetailed(
    e: _Expression, v: _Variable, m: Int, n: Int, env: Environment
): Either[String, _Expression] =
  val maxOrder = env.limits(Limit.MaxTaylorOrder)
  if m < 0 || n < 0 || m.toLong + n > maxOrder then
    Left(s"the degrees must be whole numbers summing to at most $maxOrder")
  else
    maclaurinCoefficients(e, v, m + n, env).flatMap { coeffs =>
      def c(i: Int): Double = if i < 0 then 0.0 else coeffs(i)

      // Denominator coefficients q_1..q_n; with n = 0 there is no system and Q = 1.
      val denominator: Option[Vector[Double]] =
        if n == 0 then Some(Vector.empty)
        else
          val a   = Array.tabulate(n * n)(idx => c(m + (idx / n + 1) - (idx % n + 1)))
          val rhs = Array.tabulate(n)(k => -c(m + k + 1))
          _MatrixValue(n, n, a).inverse
            .map(inv => inv.multiply(_MatrixValue(n, 1, rhs)).toVector)
            .filter(_.forall(d => d.isFinite))

      denominator.toRight(s"no [$m/$n] approximant exists: its linear system is singular").map { q =>
        // p_k = c_k + sum over j of q_j * c_{k-j}
        val p = (0 to m).map(k => c(k) + (1 to math.min(k, n)).map(j => q(j - 1) * c(k - j)).sum)
        def poly(cs: Seq[Double], constant: Double): _Expression =
          cs.zipWithIndex.foldLeft(_Number(constant): _Expression) { case (acc, (coef, i)) =>
            Sum(acc, Product(_Number(coef), Power(v, _Number(i + 1))))
          }
        val numerator   = poly(p.drop(1), p.head)
        val denominator = poly(q, 1.0)
        simplifyFully(Ratio(numerator, denominator))
      }
    }