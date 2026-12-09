---
title: Equations & Complex Numbers
nav_order: 7
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Equations & Complex Numbers
<div style="clear:both"></div>

*New to solving at the prompt? **[R5 — Equations](lessons/r5.md)** walks through `solve` and
its answers in one short lesson. This page is the reference.*

**A relation is an expression like any other, and `solve` answers in the language.** `x = 2*x + 1`
is an [equation](https://en.wikipedia.org/wiki/Equation) node, `x^2 > 4` an
[inequality](https://en.wikipedia.org/wiki/Inequality_(mathematics)); both evaluate to `true` or
`false` once their sides are concrete, and stay symbolic otherwise. `solve(relation, x)` returns
the solution set written as relations — `x = 2`, a row of them for several roots, `x < -2 or x > 2`
for an inequality — and leaves the call unevaluated when it cannot give the whole set: a root list
that could be missing a root is either completed, annotated as partial, or not given. Assignment
is `:=`; a bare `=` is always a relation.

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.scalar.*
import it.grypho.scala.leonardo.equation.*
import it.grypho.scala.leonardo.parser.Parser

val x = _Variable("x")
val env = new Environment()
```

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING: executes the REPL transcripts below, so they are the REPL's own output.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

## Equations

An `_Equation(lhs, rhs)` is a relation node. When both sides reduce to concrete
values, `eval` returns a `_Bool` using tolerance-based equality
(`|a − b| ≤ 0.5 × 10⁻ᵖ` at precision `p`), so floating-point noise does not
produce false negatives:

```scala mdoc
// 2x = 6 at x = 3 → true
val eq1 = _Equation(Product(_Number(2.0), x), _Number(6.0))
val envX3 = new Environment(5, Map("x" -> _Number(3.0)))
eq1.eval(envX3)
```

```scala mdoc
// sin(π) = 0 — true despite floating-point noise
_Equation(Sin(_Number(math.Pi)), _Number(0.0)).eval(env)
```

Equations with free variables stay symbolic:

```scala mdoc
eq1.eval(env)
```

Two **exact** values are equal when they agree to the working precision rather than exactly,
because every irrational in the exact tier is a reading at that precision: `(2^(1/2))^2 == 2` is
`true` in exact mode, and the REPL notes when the working precision, not exact equality, decided.
Matrices compare cell by cell under the same rules.

### Equality check (`==`)

`_EqualityCheck` has the same semantics as `_Equation` but is not accepted by
`solve`. Use it when you want a boolean result without the intent to solve:

```scala mdoc
Parser.parse("x^2 == x * x").get.eval(envX3)
```

When a side is not a number, `==` answers `true` if the difference of the two sides simplifies to
zero, as written or expanded, so `x^2 + 2*x == x*(x + 2)` is `true` with `x` free. Otherwise it
stays as written. It never answers `false` there, because a difference that does not simplify to
zero proves nothing: the library's simplification is not a canonical form. The check applies to
scalar algebra only. A side holding a matrix is compared cell by cell once the cells are numbers,
and `A*B == B*A` is never decided by commuting the product. A division by zero is never cancelled
away, so `1/0 == 2/0` stays as written.

### Comparisons

`<`, `>`, `<=`, `>=` and `!=` build `_Comparison` nodes, which reduce to `true` or `false` and
compose with `and`, `or` and `not` like any truth value. They use the same tolerance as `=`, so
exactly one of `<`, `==` and `>` holds for any two real numbers. They do not chain — `0 < x < 1`
is a parse error; write `0 < x and x < 1` — and complex numbers and matrices have no order, so a
comparison of them stays as written (`!=` still answers).

```scala mdoc
Parser.parse("x^2 > 8 and x != 4").get.eval(envX3)
```

## Solving equations

All solve examples use the `solve(…, v)` grammar, which builds a `_Solve` node
evaluated by calling the underlying `solve` algorithm. One solution is an equation `x = …`,
several a row of them, none the call itself. **At the REPL `solve` binds its answer**: one root is
assigned to the variable, so a following line substitutes it, and several bind as `x_1`, `x_2`, …;
a script that solves for the same name twice must `unset` it in between:

```scala mdoc:passthrough
lesson.show("solve(2*x + 6 = 0, x)", "x^2", "unset x", "solve(x^2 - 5*x + 6 = 0, x)", "x_2")
```

### Linear equations

```scala mdoc
// 2x + 3 = 7  →  x = 2
Parser.parse("solve(2*x + 3 = 7, x)").get.eval(env)
```

```scala mdoc
// Inline: a*x + b = 0 with concrete a, b
Parser.parse("solve(3*x - 6 = 0, x)").get.eval(env)
```

### Quadratic equations

For a [quadratic equation](https://en.wikipedia.org/wiki/Quadratic_equation) the
[discriminant](https://en.wikipedia.org/wiki/Discriminant) decides the case; 0, 1, or 2
real roots are returned, computed by the
[numerically stable form](https://en.wikipedia.org/wiki/Quadratic_equation#Avoiding_loss_of_significance)
of the quadratic formula rather than the textbook `(-b ± √Δ)/2a`:

```scala mdoc
// x² - 5x + 6 = 0  →  x = 2, x = 3
Parser.parse("solve(x^2 - 5*x + 6 = 0, x)").get.eval(env)
```

```scala mdoc
// x² + 1 = 0  →  no real roots
Parser.parse("solve(x^2 + 1 = 0, x)").get.eval(env)
```

A double root is recognised only when the discriminant is within its own rounding of zero, so
`x^2 - 0.6*x + 0.09 = 0` has the one root `0.3`, while two roots `10⁻⁶` apart stay two.

### Polynomials and rational functions

An equation that is a rational function of the unknown with numeric coefficients has **every**
real root found, of any degree, a repeated one included:

```scala mdoc
// (x - 1)²(x + 5) = 0  →  x = -5, x = 1
Parser.parse("solve((x - 1)^2*(x + 5) = 0, x)").get.eval(env)
```

The roots are read from the **factors as written**: each factor's roots are found alone and a
written power is a multiplicity, because multiplying the factors out is what makes close roots
indistinguishable — `(x - 1)*(x - 1.00001)` has its roots exactly in its factors, and only a
cancellation in its coefficients.  An inequality, `domain` and `singularities` read their points
the same way, so `solve((x - 1)*(x - 1.00001) > 0, x)` is `x < 1 or x > 1.00001`.  **What this does
not cover**: a polynomial of degree three or more typed already multiplied out, whose repeated roots
are found by a square-free factorisation with a tolerance — two of its roots closer than about
`10⁻⁵` of their size read as one.  Under `exact on` there is no such limit: the real roots of an
exact polynomial are counted and isolated with no floating point, a rational root or a quadratic
factor's [surd](https://en.wikipedia.org/wiki/Quadratic_irrational_number) comes back exact, and
any other root as a decimal read from its exact isolation:

```scala mdoc:passthrough
lesson.show("exact on", "solve(x^2 - 2*x - 1 = 0, x)", "solve(x^3 - 2*x^2 - x + 2 = 0, x)", "exact off")
```

### Equations an inverse function solves

An [invertible function](https://en.wikipedia.org/wiki/Inverse_function) of the unknown — `exp`,
`ln`, `log(…, b)`, a power `b^w` — is inverted after its constant terms and factors are peeled
off, and the inner equation goes back through the tiers. This finds roots far outside the numeric
scan below:

```scala mdoc:passthrough
lesson.show("solve(exp(-t/1000) = 1/2, t)", "unset t", "solve(3*2^(w + 1) = 48, w)", "unset w")
```

### Numeric fallback

[Transcendental equations](https://en.wikipedia.org/wiki/Transcendental_equation) that no tier
above solves fall back to a sign-change scan over
`[-100, 100]` followed by the
[bisection method](https://en.wikipedia.org/wiki/Bisection_method), keeping the 8 roots
**nearest 0**, in ascending order:

```scala mdoc
// sin(x) = 0.5  — the roots nearest 0: π/6, 5π/6, …
Parser.parse("solve(sin(x) = 0.5, x)").get.eval(env)
```

Such a list is never all of them, and at the prompt `solve` says so: a periodic equation (the
unknown only inside `sin`/`cos`/`tan`/… of linear arguments with one slope) gets a note naming its
period, and any other equation with more roots in the scan than were kept gets a note saying how
many were found.

When every tier declines, they are tried once more on the sides as they evaluate, so an equation
written through a node that computes a polynomial — `solve(det([[k, 1], [1, k]]) = 0, k)` — is
solved as that polynomial.

### Matrix equations (scalar unknown)

When both sides are matrices, `solve` finds a scalar unknown by decomposing the
equation into its per-cell scalar equations and keeping the value that satisfies
**every** cell (the intersection of the per-cell solution sets):

```scala mdoc
// each cell agrees on x = 3
Parser.parse("solve([[x, 2*x]] = [[3, 6]], x)").get.eval(env)
```

An inconsistent system — where different cells demand different values — has no
solution, so the node stays symbolic:

```scala mdoc
// cell 1 wants x = 1, cell 2 wants x = 2 → no common root
Parser.parse("solve([[x, x]] = [[1, 2]], x)").get.eval(env)
```

### Matrix equations (matrix unknown)

When the unknown is itself a **matrix** in a linear equation `A·X = B` (or `X·A = B`),
`solve` returns the unique solution `X = A⁻¹·B` via the inverse kernel. The known
matrices must be bound so the parser sees a plain product (a bare `X` is a scalar
variable syntactically):

```scala mdoc
val A = _MatrixValue(2, 2, Array(2.0, 0.0, 0.0, 2.0))
val B = _MatrixValue(2, 2, Array(4.0, 6.0, 8.0, 10.0))
val mEnv = new Environment(5, Map("A" -> A, "B" -> B))
// A·X = B  →  X = A⁻¹·B = [[2, 3], [4, 5]]
Parser.parse("solve(A * X = B, X)").get.eval(mEnv)
```

A singular (non-invertible) `A` has no unique solution and stays symbolic.

Beyond the one-sided shapes, `solve` also recognises an **affine term** and a
**two-sided product**. A constant matrix added on the unknown's side is peeled to
the right (`A·X + C = B` → `A·X = B − C`), and a matrix on each flank is handled by
inverting both (`A·X·D = B` → `X = A⁻¹·B·D⁻¹`):

```scala mdoc
val D = _MatrixValue(2, 2, Array(5.0, 0.0, 0.0, 5.0))
val B2 = _MatrixValue(2, 2, Array(10.0, 20.0, 30.0, 40.0))
val twoSidedEnv = new Environment(5, Map("A" -> A, "D" -> D, "B" -> B2))
// A·X·D = B  →  X = A⁻¹·B·D⁻¹ = [[1, 2], [3, 4]]
Parser.parse("solve(A * X * D = B, X)").get.eval(twoSidedEnv)
```

The coefficients may be symbolic `_Matrix` literals with free variables, in which
case the solution is a symbolic matrix expression (via cofactor expansion, capped at
6×6).

**General linear matrix equations** — the unknown appearing in several terms with
coefficients on different sides — are solved by
[Kronecker](https://en.wikipedia.org/wiki/Kronecker_product)
[vectorization](https://en.wikipedia.org/wiki/Vectorization_(mathematics)): each term
`s·L·X·R` contributes `s·(Rᵀ ⊗ L)` to a dense system over `vec(X)`. This covers the
[Sylvester equation](https://en.wikipedia.org/wiki/Sylvester_equation) `A·X + X·B = C`, the
[Lyapunov equation](https://en.wikipedia.org/wiki/Lyapunov_equation) `A·X + X·Aᵀ = C`, and
scalar coefficients like `2·X = B`:

```scala mdoc
// Sylvester: A·X + X·B = C with X = [[1, 0], [2, 1]] → C = [[9, 3], [14, 10]]
val sA = _MatrixValue(2, 2, Array(1.0, 2.0, 0.0, 3.0))
val sB = _MatrixValue(2, 2, Array(4.0, 1.0, 0.0, 5.0))
val sC = _MatrixValue(2, 2, Array(9.0, 3.0, 14.0, 10.0))
val sylvesterEnv = new Environment(5, Map("A" -> sA, "B" -> sB, "C" -> sC))
Parser.parse("solve(A * X + X * B = C, X)").get.eval(sylvesterEnv)
```

The system is solvable only when it is non-singular — for Sylvester, when `A` and
`−B` share no eigenvalue; otherwise the equation has no (unique) solution and the
solve node stays symbolic. Exact coefficients are solved over the rationals and the answer is
exact, up to 36 vectorized unknowns; numeric ones go through the dense kernel, up to 400.

### Linear systems

`solveSystem(equations, v₁, v₂, …)` solves a
[system of linear equations](https://en.wikipedia.org/wiki/System_of_linear_equations) via
[Gaussian elimination](https://en.wikipedia.org/wiki/Gaussian_elimination)
([partial pivoting](https://en.wikipedia.org/wiki/Pivot_element#Partial,_rook,_and_complete_pivoting)
for concrete coefficients, symbolic row reduction otherwise, and exact elimination over the
rationals when every coefficient is exact). The equations are a matrix literal, a row
`[[eq₁, eq₂]]` or a column `[[eq₁], [eq₂]]`; the column reads like a system on paper:

```scala mdoc
// x + y = 3, x - y = 1  →  x = 2, y = 1
Parser.parse("solveSystem([[x + y = 3], [x - y = 1]], x, y)").get.eval(env)
```

**There may be more equations than unknowns**, which is how *"is `b` a combination of these
vectors?"* is asked. A consistent system is solved; an inconsistent one stays unevaluated, and
the REPL names the equation that contradicts the ones before it:

```scala mdoc
// u = 1, v = 2, u + v = 3: consistent
Parser.parse("solveSystem([[u = 1], [v = 2], [u + v = 3]], u, v)").get.eval(env)
```

An over-determined system with numeric coefficients is solved by
[least squares](https://en.wikipedia.org/wiki/Least_squares) through a QR factorisation, and
consistency is decided against each equation's own terms at the display precision, so the verdict does not depend on the units the equations are written in.
Coefficients whose columns are **nearly dependent** at that precision are declined first: there
the least-squares fit has huge terms that cancel, and a residual the size of a real
contradiction would pass as small against them.  Exact coefficients holding surds of one radical
are eliminated over that radical, so `x = √2` beside `2x = √8` is solved, not read as a
contradiction.  Fewer equations than unknowns, a system that does not determine every unknown, a non-linear
one, and a symbolic system with more equations than unknowns all stay unevaluated, each with
its reason at the prompt.

## Inequalities

`solve` accepts the comparisons too, and the solution set is written in the language: a
comparison, an `and` for a bounded range, an `or` of two pieces, `true` for every real number or
`false` for none. The tiers are a constant relation, a linear one, an absolute value against a
bound, and a sign chart for every [rational function](https://en.wikipedia.org/wiki/Rational_function)
with numeric coefficients, its critical points being the zeros **and** the poles. A conjunction or
disjunction of relations is solved side by side and recombined:

```scala mdoc:passthrough
lesson.show("solve(-3*x + 6 >= 0, x)", "solve(x^2 - 4 > 0, x)", "solve(x^2 + 1 > 0, x)", "solve((x - 1)^2/(x - 2) >= 0, x)", "solve(abs(x - 3) < 2, x)", "solve(2*x > 2 and x < 5, x)")
```

**Dividing by a negative coefficient flips the relation**, so the coefficient's sign must be
known. It is read by a sign analysis rather than a literal test: `exp(a)*x > b` is solvable,
since `exp` is positive for every real argument, while `a*x > b` is refused rather than solved for
one sign of `a`, and stays unevaluated. A non-strict relation keeps an isolated zero
(`x = 1` above), and the chart reads the **written factors**, as `solve` does, so close roots stay
apart:

```scala mdoc:passthrough
lesson.show("solve(exp(a)*x > b, x)", "solve(a*x > b, x)", "solve((x - 1)*(x - 1.00001) > 0, x)")
```

Under `exact on` a rational function with exact coefficients is decided by an **exact sign
chart**: its real roots are counted by a [Sturm sequence](https://en.wikipedia.org/wiki/Sturm%27s_theorem)
and isolated with no floating point, so roots `10⁻¹⁰` apart stay two, and a rational root or a
quadratic factor's surd is an exact bound. `domain` and `singularities` (see
[Calculus](calculus.md)) read their points the same way.

```scala mdoc:passthrough
lesson.show("exact on", "solve(x^2 - 2 < 0, x)", "solve((x - 1)*(x - 1 - 1/10^10) < 0, x)", "exact off")
```

## Complex numbers

The imaginary unit `i` is a built-in constant (`_Complex(0, 1)`). Arithmetic
closes over the complex field:

```scala mdoc:silent
val i = _Complex.of(0, 1)
```

```scala mdoc
// i² = -1
Product(i, i).eval(env)
```

```scala mdoc
// (2 + 3i)(1 - i) = 5 + i
Product(_Complex.of(2, 3), _Complex.of(1, -1)).eval(env)
```

### [Euler's identity](https://en.wikipedia.org/wiki/Euler%27s_identity)

```scala mdoc
// e^(iπ) = -1
Exp(Product(i, _Number(math.Pi))).eval(env)
```

### Principal complex roots and logarithms

Negative bases with fractional exponents and logarithms of negative reals return their
[principal values](https://en.wikipedia.org/wiki/Principal_value) rather than staying
symbolic:

```scala mdoc
// √(-2) = i√2
Power(_Number(-2.0), _Number(0.5)).eval(env)
```

```scala mdoc
// ln(-1) = iπ
Ln(_Number(-1.0)).eval(env)
```

### Parsing complex literals

`3i` and `2 + 3i` parse directly:

```scala mdoc
Parser.parse("2 + 3i").get.eval(env)
```

```scala mdoc
Parser.parse("(1 + i)^4").get.eval(env)
```
