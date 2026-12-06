---
title: Calculus
nav_order: 5
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Calculus
<div style="clear:both"></div>

*New to calculus at the prompt? **[R4 — Calculus](lessons/r4.md)** walks through derivatives,
integrals and limits in one short lesson, and **[L6 — The calculus API](lessons/l6.md)** does the
same from Scala. This page is the reference.*

**[Calculus](https://en.wikipedia.org/wiki/Calculus) here is symbolic first and numeric only where
it can be certified.** `derive`, `integrate`, `limit` and the series answer a formula when a rule
applies, exact on exact input; the definite integral, the limit's sampling tiers and the ODE
integrator fall back to numbers only with a check that the number is right — two quadrature grids
that must agree, samples that must approach the value, step doubling — and otherwise **leave the
call unevaluated**, with a REPL note saying why. Every operator names its variable explicitly; none
is inferred.

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.scalar.*

val x = _Variable("x")
val y = _Variable("y")
val env = new Environment()
```

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING: executes the REPL transcripts below, so they are the REPL's own output.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

## Symbolic differentiation

`derive(e, v)` returns the [derivative](https://en.wikipedia.org/wiki/Derivative) of `e` with
respect to `v` as an expression. The
[chain rule](https://en.wikipedia.org/wiki/Chain_rule),
[product rule](https://en.wikipedia.org/wiki/Product_rule), and
[quotient rule](https://en.wikipedia.org/wiki/Quotient_rule) are all handled:

```scala mdoc
derive(Power(x, _Number(3.0)), x).toString
```

```scala mdoc
// d/dx sin(x^2) = cos(x^2) * 2x   (chain rule)
derive(Sin(Power(x, _Number(2.0))), x).toString
```

```scala mdoc
// d/dx (x * exp(x)) = exp(x) + x*exp(x)   (product rule)
derive(Product(x, Exp(x)), x).toString
```

Combine with `simplify` or `simplifyFully` to reduce the result:

```scala mdoc
simplifyFully(derive(Product(x, Exp(x)), x)).toString
```

The rule table covers the elementary functions, the hyperbolic and reciprocal-trigonometric
families (`sinh`/`cosh`/`tanh`, `asinh`/`acosh`/`atanh`, `sec`/`csc`/`cot`, `sech`/`csch`/`coth`),
`abs` (`u·u'/abs(u)`), the special functions (`Gamma` through the
[digamma function](https://en.wikipedia.org/wiki/Digamma_function)), the integer parts and `step`
(zero between their jumps), `maximum`/`minimum` and `clamp` (through the step, the first argument
winning a tie), and an integral of the same variable (the
[fundamental theorem](https://en.wikipedia.org/wiki/Fundamental_theorem_of_calculus)). A series
node is differentiated as the polynomial it computes. Where no rule applies the result is the
`_Derivative` node itself — `derive(digamma(x), x)` needs trigamma, which the library does not
have — rather than a guess. Constants a rule invents are built in the expression's tier, so the
derivative of an exact expression stays exact.

```scala mdoc
// d/dx tanh(x) = sech(x)^2
derive(Tanh(x), x).toString
```

### Higher-order derivatives

`deriveN(e, v, n)` is the `n`-th derivative, and `derive(e, v1, v2, …)` differentiates left to
right, for [mixed partials](https://en.wikipedia.org/wiki/Partial_derivative):

```scala mdoc
// d²/dx² x^4 = 12x²
simplifyFully(deriveN(Power(x, _Number(4.0)), x, 2)).toString
```

```scala mdoc
// ∂²/∂x∂y (x²y)
simplifyFully(derive(Product(Power(x, _Number(2.0)), y), x, y)).toString
```

At the prompt `derive` takes exactly one variable, so a second derivative is written
`derive(derive(f, x), x)`.

### Evaluating a derivative numerically

```scala mdoc
val slope = derive(Sin(x), x)   // should be cos(x)
val envPi2 = new Environment(5, Map("x" -> _Number(math.Pi / 2)))
slope.eval(envPi2)               // cos(π/2) ≈ 0
```

**Expression `==` is structural**, so differentiating an antiderivative and comparing trees is not
a valid check: the derivative of `∫2x` is `2·(2x/2)`, equal to `2x` at every point and a different
tree. Compare numerically, at a few points, as the library's own tests do.

## Indefinite integration

`integrate(e, v)` returns an [antiderivative](https://en.wikipedia.org/wiki/Antiderivative), by a
symbolic rule table (linearity, power rule, `exp`/`sin`/`cos`, `1/x → ln(x)`, linear-argument
chain rule):

```scala mdoc
integrate(Power(x, _Number(2.0)), x).toString
```

```scala mdoc
integrate(Sin(x), x).toString
```

```scala mdoc
// ∫ 1/x dx = ln(x)
integrate(Ratio(_Number(1.0), x), x).toString
```

```scala mdoc
// Chain rule: ∫ sin(3x) dx = -cos(3x)/3
integrate(Sin(Product(_Number(3.0), x)), x).toString
```

The tiers behind it, each tried only when the earlier ones decline:

- [integration by parts](https://en.wikipedia.org/wiki/Integration_by_parts) for a polynomial
  times `exp`/`sin`/`cos`, and for `ln` and `atan` alone, choosing the parts by the LIATE order;
- [reduction formulae](https://en.wikipedia.org/wiki/Integration_by_reduction_formulae) for
  powers of `sin`, `cos`, `tan`, `sec`, `csc`, `cot`, `sinh` and `cosh`;
- full [partial fractions](https://en.wikipedia.org/wiki/Partial_fraction_decomposition) for a
  rational function with numeric coefficients, repeated and complex roots of any degree included,
  the multiplicities read by [square-free factorisation](https://en.wikipedia.org/wiki/Square-free_polynomial)
  rather than by root finding;
- non-linear [u-substitution](https://en.wikipedia.org/wiki/Integration_by_substitution),
  trigonometric and hyperbolic substitution, and the
  [tangent half-angle substitution](https://en.wikipedia.org/wiki/Tangent_half-angle_substitution)
  for any rational function of `sin` and `cos`;
- a data-driven table of about 64 entries from the standard references, **parameterised** so a
  symbolic constant is handled (`∫ k^x dx = k^x/ln(k)`), every entry carrying the linear chain rule
  and verified by a differentiate-back harness.

**Exact input gives an exact antiderivative**: the constants are built in the input's tier and a
rational function is decomposed over the rationals first, with radicals kept as exact square
roots; where that declines (a cubic factor with no rational root, say) the `Double` tier answers.

At the prompt under `exact on`, with each answer typeset under the transcript (the same
integrals in a default session answer with decimal constants):

```scala mdoc:passthrough
lesson.math("exact on", "integral(x*exp(x), x)", "integral(1/(x^2 + 1), x)", "integral(x^3*(1 + x^2)^(1/2), x)", "exact off")
```

Non-linear **u-substitution** closes `∫ f(g(x))·g'(x) dx`: the engine tries candidate inner
functions `g`, divides the integrand by `g'`, and integrates in `g` only when the quotient is free
of `x`.

```scala mdoc
// ∫ x·e^(x²) dx = e^(x²)/2   (u = x²)
integrate(Product(x, Exp(Power(x, _Number(2.0)))), x).toString
```

When every rule declines, the integrand is put into a standard form and tried again term by
term: constants are folded and moved out of a denominator, powers of one base are merged
(`2*x*x^(1/2)` is `2·x^(3/2)`), a reciprocal power is read as a negative one (`1/x^(3/2)`)
and a polynomial power is expanded. The textbook substitutions follow: `ln(u)` times a
function by parts (`ln(x)/x^2`), `sin(x)^m*cos(x)^n` with one odd power by `w = cos(x)` or
`sin(x)`, `sin(x)*cos(x)` as `sin(2x)/2`, `u = a*x + b` for a polynomial times a power of
`a*x + b` (`x*(1 - x)^(1/2)`), `w = x^2` for `x^3*(1 + x^2)^(1/2)`, `x = u^q` for
fractional powers (`x^(1/2)/(x^2 + x)`), `x = e^u` for `cos(ln(x))`, and
`exp(a*x)*sin(b*x)` / `cos` in closed form for any numeric slopes. None of this runs
for an integral that already closed, so no earlier answer changes.

The logarithm in an antiderivative is written `ln(u)`, not `ln|u|`: `integral(80/(16 - x^2), x)`
contains `ln(x - 4)`, which is complex on `(-4, 4)`. That is a correct antiderivative (it
differs from the real one by a constant), and a definite integral through it is real, since
the imaginary parts cancel.

Radical integrands close by
**[trigonometric](https://en.wikipedia.org/wiki/Trigonometric_substitution) /
[hyperbolic](https://en.wikipedia.org/wiki/Hyperbolic_substitution) substitution**, at any
half-integer power (`(4 - x^2)^(3/2)` included); `√(a²+x²)` and `√(x²−a²)` use the hyperbolic
substitution, so the result is written with the `asinh`/`acosh` functions:

```scala mdoc
// ∫ dx/√(x²+1) = asinh(x)
integrate(Ratio(_Number(1.0), Power(Sum(Power(x, _Number(2.0)), _Number(1.0)), _Number(0.5))), x).toString
```

Classic [non-elementary integrals](https://en.wikipedia.org/wiki/Nonelementary_integral)
are answered with their **named special functions** — the
[trigonometric integrals](https://en.wikipedia.org/wiki/Trigonometric_integral) `Si`/`Ci`,
the [exponential integral](https://en.wikipedia.org/wiki/Exponential_integral) `Ei`,
the [logarithmic integral](https://en.wikipedia.org/wiki/Logarithmic_integral_function) `li`,
the [Fresnel integrals](https://en.wikipedia.org/wiki/Fresnel_integral)
`fresnelS`/`fresnelC`, and the
[error function](https://en.wikipedia.org/wiki/Error_function) `erf` — symbolic nodes with
numeric kernels, so the antiderivative still evaluates:

```scala mdoc
// ∫ sin(x)/x dx = Si(x)
integrate(Ratio(Sin(x), x), x).toString
```

Unsupported forms are left as `_Integral` nodes (symbolic, not an error):

```scala mdoc
integrate(Power(x, x), x).toString    // x^x has no elementary antiderivative
```

## Definite integration

`integral(f, x, a, b)` — `_DefIntegral(e, v, lo, hi)` in Scala — answers `F(b) − F(a)` by the
fundamental theorem when the indefinite integral closes and its antiderivative is smooth across the
whole interval, **exact in exact mode**. Otherwise it integrates numerically by
[adaptive Simpson](https://en.wikipedia.org/wiki/Adaptive_Simpson%27s_method) on two incommensurate
grids that must agree, certified to five digits beyond the display precision — one grid alone can
alias an oscillating integrand into a confident wrong number. An integral across a pole, or one
that does not settle within its evaluation budget, stays unevaluated rather than answering a wrong
number:

```scala mdoc:passthrough
lesson.show("integral(x^2, x, 0, 1)", "integral(sin(x), x, 0, 2*pi)", "integral(exp(-x^2)*cos(x), x, 0, 1)", "integral(1/(x - 2), x, 0, 3)")
```

**An [improper integral](https://en.wikipedia.org/wiki/Improper_integral)** — an infinite limit,
or an endpoint the integrand is undefined at — is `lim F(b) − lim F(a)` when the antiderivative
closes and is smooth across the open interval, and a divergent one answers the infinity it has.
`∞ − ∞`, or an antiderivative with no limit at an end (`integral(sin(x), x, 0, inf)`), stays
unevaluated. A **complex-valued** integrand is integrated by its principal value, and a
[step function](https://en.wikipedia.org/wiki/Step_function) of a linear argument — `floor`,
`ceil`, `round` or `mod` of `a*x + b` — is split at its jumps and each piece integrated, exactly
on exact input (at most 1000 pieces):

```scala mdoc:passthrough
lesson.show("integral(exp(-x^2), x, -inf, inf)", "integral(ln(x), x, 0, 1)", "integral(1/x, x, 1, inf)", "integral(x^(1/3), x, -8, -1)", "integral(floor(x), x, 0, 3)", "integral(x*mod(x, 1), x, 0, 2)")
```

The limits are **children**, not binders: only `v` is bound, so a limit may be any expression
and may name other variables.  That is what gives iterated integration with variable limits
(`integral(integral(x*y, y, 0, x), x, 0, 1)`) for free — the inner limit is an ordinary free
occurrence of the outer variable, bound per sample by the outer pass.  In the grammar the
limits are full expressions too, so `integral(sin(x), x, 0, 2*pi)` is written as it reads.

The numeric path uses a compiled `Double ⇒ Double` closure when the integrand is free of
unresolvable nodes — no per-step allocation:

```scala mdoc
// ∫₀¹ x² dx = 1/3
_DefIntegral(Power(x, _Number(2.0)), x, _Number(0.0), _Number(1.0)).eval(env)
```

```scala mdoc
// ∫₀π sin(x) dx = 2
_DefIntegral(Sin(x), x, _Number(0.0), _Number(math.Pi)).eval(env)
```

```scala mdoc
// ∫₁ᵉ 1/x dx = 1  (ln e − ln 1)
_DefIntegral(Ratio(_Number(1.0), x), x, _Number(1.0), _Number(math.E)).eval(env)
```

## Limits

`limit(f, x, a)` is the [limit](https://en.wikipedia.org/wiki/Limit_of_a_function) of `f` as `x`
approaches `a`, two-sided by default; a fourth argument `+` or `-` asks for a
[one-sided limit](https://en.wikipedia.org/wiki/One-sided_limit), and `a` may be `inf` or `-inf`.
The engine tries direct substitution (accepted only where samples beside the point agree with
it), [L'Hôpital's rule](https://en.wikipedia.org/wiki/L%27H%C3%B4pital%27s_rule), structural rules
at infinity and sampling; what sampling cannot certify is read by a **limit algebra** — the limits
of the parts combined while the form is determinate, an
[indeterminate form](https://en.wikipedia.org/wiki/Indeterminate_form) at a point read from the
leading terms of two Taylor series, and one at infinity from growth classes (exponential, power,
logarithm). A `sum` with a symbolic bound is closed first, so the limit of a
[Riemann sum](https://en.wikipedia.org/wiki/Riemann_sum) is taken:

```scala mdoc:passthrough
lesson.show("limit(sin(x)/x, x, 0)", "limit((1 + 2/x)^x, x, inf)", "limit(n/2^n, n, inf)", "limit(((x + h)^2 - x^2)/h, h, 0)", "limit(sum(k, k, 1, n)/n^2, n, inf)", "limit(1/x, x, 0, +)")
```

With a free parameter the answer is generic, and the REPL notes what it assumed (the formula
under the transcript is the same answer typeset, as the browser REPL shows it with `latex on`):

```scala mdoc:passthrough
lesson.math("limit(x/(x - a), x, 2)")
```

At a jump the two-sided limit declines while each side answers; where only a complex principal
value exists (`ln(x)` at `-1`) that is the answer:

```scala mdoc:passthrough
lesson.show("limit(floor(x), x, 2)", "limit(floor(x), x, 2, -)", "limit(ln(x), x, -1)")
```

The numeric tiers sample at least six decades beyond the smallest and largest scales written in
the expression, so `limit(exp(-1e-20/x), x, 0, +)` is not read as `1`, and a decline is always the
call as written.

## Series

`taylor(f, x, a, n)` is the [Taylor polynomial](https://en.wikipedia.org/wiki/Taylor_series) of
order `n` about `a`, and `maclaurin(f, x, n)` the case `a = 0`. The coefficients come from
**truncated power-series arithmetic** — products, quotients and powers by their recurrences, the
elementary functions by their differential equations — so the work grows with the square of the
order and `taylor(tan(x), x, 0, 20)` is instant. Every coefficient is an expression: an exact input
keeps exact coefficients, a free parameter stays symbolic, and the centre may be symbolic. A
quotient that is `0/0` at the centre is cancelled first. The order is capped at 20, and the
variable stays free in the result, so the polynomial composes with `derive`, `integral` and the
rest:

```scala mdoc:passthrough
lesson.math("maclaurin(exp(x), x, 4)", "maclaurin(sin(x)/x, x, 6)", "taylor(ln(x), x, 1, 3)", "derive(maclaurin(sin(x), x, 5), x)")
```

A pole or a logarithm of zero at the centre has no Taylor series, and the call declines with a
note; the expansion such a point has is the [Laurent series](https://en.wikipedia.org/wiki/Laurent_series)
`laurent(f, x, a, m, n)`, `Σ cₖ(x − a)ᵏ` for `k = −m … n`; `m` may be omitted for a rational
function, whose pole order `singularities` reads. An [essential singularity](https://en.wikipedia.org/wiki/Essential_singularity) is
refused rather than truncated, since its principal part is infinite.
`pade(f, x, m, n)` is the [Padé approximant](https://en.wikipedia.org/wiki/Pad%C3%A9_approximant)
`[m/n]` about zero, and `fourierSeries(f, x, T, n)` the [Fourier series](https://en.wikipedia.org/wiki/Fourier_series)
of order `n` over one period `T` centred on zero — numeric coefficients, each a definite integral,
not to be confused with the Fourier *transform* `fourier`:

```scala mdoc:passthrough
lesson.show("taylor(1/x, x, 0, 3)", "laurent(cos(x)/x^2, x, 0, 2, 2)", "laurent(1/(x^2*(x - 1)), x, 0, 1)", "pade(exp(x), x, 1, 1)", "fourierSeries(x, x, 2*pi, 3)")
```

## Domain analysis

`domain(f, x)` is where `f` is defined, `differentiable(f, x)` where it is
[differentiable](https://en.wikipedia.org/wiki/Differentiable_function), and `singularities(f, x)`
the [singularities](https://en.wikipedia.org/wiki/Singularity_(mathematics)) of a rational
function with their orders — a `2×n` matrix of locations over orders, `0` for a
[removable](https://en.wikipedia.org/wiki/Removable_singularity) one, or `false` for provably none.
The answers are written in the language, as comparisons and connectives, and a third argument
`real` or `complex` selects the reading. Two rules make them trustworthy:

- **The analysis describes what the library computes**, not the analytic extension: `x^(2/3)` is
  defined for `x >= 0` because a negative base takes the principal complex value, and `asin` of a
  complex argument has an empty domain because the library leaves it unevaluated there.
- **An infinite exclusion set is never shortened into a list** that would read as complete:
  `domain(tan(x), x)` and `differentiable(floor(x), x)` stay symbolic.

Cut points come from the written factors, poles from square-free factorisation (a repeated root
is counted, never scattered), and under `exact on` the real roots are isolated exactly. A point a
function is differentiable at despite its pieces — `x*abs(x)` at `0` — is not excluded, and the
singularities of anything but a rational function are not listed at all, since a partial list
would read as complete:

```scala mdoc:passthrough
lesson.show("domain(ln(x - 2), x)", "domain(1/(x^2 - 1), x)", "domain(asin(x), x)", "differentiable(abs(x), x)", "differentiable(x*abs(x), x)", "singularities(1/((x - 1)^2*(x + 2)), x)", "singularities((x^2 - 1)/(x - 1), x)", "singularities(sin(x)/x, x)")
```

The REPL also uses the analysis to explain an answer: when a result stays unevaluated because the
point lies outside a function's domain, a note names the violated requirement.

## Vector calculus

The [gradient](https://en.wikipedia.org/wiki/Gradient) `grad`,
[divergence](https://en.wikipedia.org/wiki/Divergence) `div`,
[curl](https://en.wikipedia.org/wiki/Curl_(mathematics)) `curl`,
[Laplacian](https://en.wikipedia.org/wiki/Laplace_operator) `laplacian`,
[Jacobian](https://en.wikipedia.org/wiki/Jacobian_matrix_and_determinant) `jacobian` and
[Hessian](https://en.wikipedia.org/wiki/Hessian_matrix) `hessian` take a field followed by the
**ordered coordinate tuple** — the order is never inferred, because it fixes the order of the
result's components.  `grad`, `laplacian` and `hessian` take a scalar field, `div`, `curl` and
`jacobian` a vector field, which is an n×1 matrix.  `jacobian` and `hessian` are Cartesian only:
in a curvilinear system they need connection terms, and they stay symbolic rather than answer
the Cartesian formula. The result is evaluated in the environment, so a bound coordinate folds.

```scala mdoc
import it.grypho.scala.leonardo.vector.*
import it.grypho.scala.leonardo.matrix._Matrix

// grad(x^2 * y) = [2xy, x^2]^T
_Grad(Product(Power(x, _Number(2.0)), y), Vector(x, y)).eval(env).toExpression.toString
```

The coordinate-free identities hold, which makes them the natural property tests:
`curl(grad f) = 0`, `div(curl F) = 0`, and `laplacian` is *defined* as `div ∘ grad` so the two
cannot disagree.  Shapes that have no meaning — a `curl` outside three dimensions, a
component/coordinate count mismatch, a repeated coordinate — stay symbolic rather than being
guessed.

**Cartesian, [cylindrical](https://en.wikipedia.org/wiki/Cylindrical_coordinate_system) and
[spherical](https://en.wikipedia.org/wiki/Spherical_coordinate_system)** coordinates are all
supported, through *one* set of
[orthogonal-curvilinear](https://en.wikipedia.org/wiki/Orthogonal_coordinates) formulas
parameterised by the system's scale factors — Cartesian is simply the case where they are
all `1`:

```scala mdoc:silent
val r  = _Variable("r")
val th = _Variable("t")
val ph = _Variable("p")
val atPoint = new Environment(variables =
  Map("r" -> _Number(2.0), "t" -> _Number(0.7), "p" -> _Number(0.4)))
```

The [Newtonian potential](https://en.wikipedia.org/wiki/Newtonian_potential) is
[harmonic](https://en.wikipedia.org/wiki/Harmonic_function) away from the origin —
`∇²(1/r) = 0` — and that is a sharp check on the scale factors, since a single wrong one
breaks it.  The symbolic form does not visibly collapse (`simplify` does no common-factor
cancellation), so evaluate it:

```scala mdoc
_Laplacian(Ratio(_Number(1.0), r), Vector(r, th, ph), CoordinateSystem.Spherical).eval(atPoint)
```

`cylindrical` is `(r, θ, z)`; `spherical` is `(r, θ, φ)` with **θ the polar angle** (physics)
and `sphericalmaths` has **θ azimuthal and φ polar** (mathematics).  All are
three-dimensional, and the coordinates are identified by **position, not by name** — so the
two spherical keywords differ in argument *order*, not in naming.  Exchanging the last two
coordinates flips the handedness of the basis, so `curl`, a pseudo-vector, carries the
matching sign; the two conventions agree on the curl of the same physical field.

## Function sampling

`sample(e, v, lo, hi, n, env)` evaluates an expression over a uniform grid of
`n` points in `[lo, hi]`, returning `Vector[(Double, Double)]` with non-finite
results dropped (the REPL's `samples` command reports how many were):

```scala mdoc:silent
val pts = sample(Sin(x), x, 0.0, math.Pi, 5, env)
```

```scala mdoc
pts.length
```

```scala mdoc
pts.map { (xi: Double, yi: Double) => f"($xi%.4f, $yi%.4f)" }
```

The fast path compiles the expression to a `Double ⇒ Double` closure (no
per-step allocation). A fallback per-step `eval` handles non-compilable nodes
like `_Derivative`.

### Compiled closures over several variables

Code that evaluates the same model thousands of times — an optimiser's cost and Jacobian, a
controller's prediction — can compile it once. `compile(e, vars, env)` returns a closure over an
`Array[Double]` read in the order of `vars`, and `compileMatrix(m, vars, env)` does the same for
a matrix, returning its cells row-major. Both are built from the same table as the
one-variable form, so they decline exactly what it declines (`None`), and any other free name
must be bound in `env`. This is library API; the REPL needs none.

```scala mdoc:silent
val model = Sum(Product(Power(x, _Number(2.0)), y), Sin(y))
val fast  = compile(model, Seq(x, y), env)
```

```scala mdoc
fast.map(f => f(Array(2.0, 0.5)))
```

A Jacobian is a symbolic matrix once evaluated, so it compiles cell by cell:

```scala mdoc:silent
val field = _Matrix.ofRows(Vector(model), Vector(Product(x, y)))
val jac   = _Jacobian(field, Vector(x, y)).eval(env).left.toOption
val fastJ = jac.flatMap(j => compileMatrix(j, Seq(x, y), env))
```

```scala mdoc
fastJ.map(f => f(Array(2.0, 0.5)).toVector)
```

Measured on the JVM (F_0058), a compiled 3×3 Jacobian evaluates **7–10 times faster** than
walking the tree with `eval`, and within 1.3–1.6× of the same cells written by hand in Scala.
The remaining gap to hand-written code is the cost of the functions themselves (`exp`, `sin`,
`ln`), which compilation cannot remove.

The Syntax extension gives method-call form:

```scala mdoc:silent
import it.grypho.scala.leonardo.scalar.Syntax.*
val pts2 = Sin(x).sample(x, 0.0, math.Pi, 5, env)
```

```scala mdoc
pts2 == pts
```

## Differential equations

`ode(rhs, y, t, t0, y0, target)` solves the [initial value problem](https://en.wikipedia.org/wiki/Initial_value_problem)
`y' = rhs(t, y)`, `y(t0) = y0`, of an [ordinary differential equation](https://en.wikipedia.org/wiki/Ordinary_differential_equation),
and answers `y(target)`. A scalar equation is tried in closed form first: a linear one
`y' = a(t)·y + b(t)` by its exact solution or an
[integrating factor](https://en.wikipedia.org/wiki/Integrating_factor) (reusing `integrate`), a
[separable](https://en.wikipedia.org/wiki/Separation_of_variables) one `y' = f(t)·g(y)` by
separating the variables; only then numerically. A free initial value or target gives a formula:

```scala mdoc:passthrough
lesson.show("ode(-2*y, y, t, 0, 1, 1)", "ode(y^2, y, t, 0, 1, 0.5)", "ode(-k*y, y, t, 0, y0, T)")
```

When `y0` is a column the problem is a **system**: a constant-coefficient linear one closes
through the matrix exponential, and a **time-varying or nonlinear** one is integrated numerically.
The state may be one name bound to the whole column (`A(t)*y`, or components read with
`at(y, i, 1)`) or a **column of names**, each bound to its component, so a system reads as
written:

```scala mdoc:silent
import it.grypho.scala.leonardo.parser.Parser
import it.grypho.scala.leonardo.ode.*

def run(s: String) = Parser.parse(s) match
  case Parser.Success(e, _) => e.eval(env)
  case other                => sys.error(other.toString)
```

```scala mdoc
// x'' = -x as x' = v, v' = -x, from (1, 0): the answer is (cos 1, -sin 1)
run("ode([[v], [-x]], [[x], [v]], t, 0, [[1], [0]], 1)")
```

```scala mdoc
// Lotka-Volterra predator-prey, nonlinear
run("ode([[x - x*y], [x*y - y]], [[x], [y]], t, 0, [[2], [1]], 5)")
```

The answer is **certified by step doubling**: fourth-order
[Runge–Kutta](https://en.wikipedia.org/wiki/Runge%E2%80%93Kutta_methods) runs with `n` and `2n`
steps, and the state is returned only when the two agree within the tolerance `=` uses
(`0.5·10^-precision`), relative to the largest state component of the run — so a problem
written in other units is answered or refused alike.  An explicit method on a
[stiff](https://en.wikipedia.org/wiki/Stiff_equation) system produces a finite, confident and
wrong number; here it produces a refusal instead, and the node's `detailed` says why — the reason
the REPL appends as a note:

```scala mdoc
Parser.parse("ode([[-1000000 * (y - cos(t))]], [[y]], t, 0, [[0]], 1)") match
  case Parser.Success(s: _ODESystem, _) => s.detailed(env)
  case other                            => sys.error(other.toString)
```

The integrator is also public as a **step** and a **trajectory**, the method always named —
`euler`, `rk4`, or the adaptive
[Dormand–Prince](https://en.wikipedia.org/wiki/Dormand%E2%80%93Prince_method) `rk45`:
`odeStep(F, y, t, t0, y0, h, method)` is the state at `t0 + h`, and
`odeSolve(F, y, t, t0, y0, t1, h, method)` the trajectory, one row `[t, state…]` per output time,
`t1` always the last.  These are **not** certified: the step is the caller's choice, which is
what a controller simulation wants.  For `rk45`, `h` is the spacing of the output rows and the
steps between them are chosen to hold the tolerance.

```scala mdoc
run("odeSolve([[v], [-x]], [[x], [v]], t, 0, [[1], [0]], 0.3, 0.1, rk4)")
```
