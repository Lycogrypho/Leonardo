---
title: Optimization
nav_order: 11
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Optimization
<div style="clear:both"></div>

Most optimization software is numeric: give it a starting point, get back a number. Leonardo
does that too, but its first job is the part a numeric library cannot do — **derive the
conditions an optimum must satisfy and solve them exactly**: every stationary point, its
classification, whether the function is convex at all, the Lagrange and
[Karush–Kuhn–Tucker](https://en.wikipedia.org/wiki/Karush%E2%80%93Kuhn%E2%80%93Tucker_conditions)
conditions.

One rule runs through the whole page: **an answer Leonardo cannot prove complete is not
given.** A list of stationary points is read as *all* of them, so a list missing one is a
confident wrong answer. Where the solver cannot be sure, the expression stays symbolic.

The numeric solvers keep the same rule in a numeric form. Each answers a point only after a
**certificate** — stationarity, the KKT conditions, a root's residual — is checked against the
tolerance `=` uses at the session precision, and otherwise declines with the reason as a note (a
`Left` carrying it, from Scala). Every certificate is measured against the terms it is made of, so
**a problem rescaled is answered alike**: an objective multiplied by `10⁻¹⁰`, or a variable
written in other units, moves neither the verdict nor, where the method allows it, the iteration
count. A fixed threshold on a quantity that scales with the input would be a claim about its units.

A baker does not take a cake out because the timer rang: she pushes in a skewer, and only a clean
skewer means it is done. An iteration that stops is the timer; the certificate is the skewer, and
when it comes out wet there is no answer to serve, only the reason.

![A single-panel cartoon in a home kitchen. A round cake sits in its tin on the counter beside a ringing kitchen timer. A cheerful baker in an apron and oven gloves holds up a thin wooden skewer whose tip is still covered in wet batter, while a smiling child waits at the counter with an empty plate and a fork. The caption reads: "The timer says it's done. The skewer decides."](art/optimization-comic.jpg)

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.optimize.*
import it.grypho.scala.leonardo.parser.Parser

val env = new Environment()
val x   = _Variable("x")
val y   = _Variable("y")

def e(src: String): _Expression = Parser.parse(src).get

// What the language prints for a call: the answer, or the call itself when it declines.
def run(src: String): String = e(src).eval(env).toExpression.toString
```

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING: executes the REPL transcripts below, so they are the REPL's own output.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

## Stationary points

`stationary(f, x, y, …)` solves `∇f = 0`. The answer has one row per point:

```scala mdoc
run("stationary(x^3 - 3*x + y^2, x, y)")
```

The gradient here is nonlinear, which is why this needs more than a linear-system solver.
Leonardo **eliminates**: it solves an equation that is linear in one unknown, or that has only
one unknown left, substitutes, and repeats. The subtle step is dividing by a coefficient that
depends on the other unknowns — the points where that coefficient is zero would silently
disappear, so the solver also follows that branch. Here, solving the first gradient component
for `x` divides by `2y`, and the branch `y = 0` is the one that finds `(0, 0)` and `(3, 0)`.
In exact mode a stationary point whose coordinates are rational is answered exactly (`x = 1`, not
`x = 1.0`); an irrational one comes back at the working precision:

```scala mdoc
run("stationary(x*y*(x + y - 3), x, y)")
```

When every component of the gradient couples the unknowns non-linearly, no such step applies.
The solver then computes a lexicographic
[Gröbner basis](https://en.wikipedia.org/wiki/Gr%C3%B6bner_basis) of the same equations, in
exact rational arithmetic. A lexicographic basis is triangular: one equation in the last unknown
alone, the others bringing in one unknown at a time, which the steps above then finish. Here
both components are cubic in `x` and `y`, and all nine points come back:

```scala mdoc
run("stationary(x^4 + y^4 + x^2*y^2 - 2*x^2 - 2*y^2, x, y)")
```

The basis is tried only where the steps give up, so it never changes an answer they give. It is
capped in size (24 elements), degree (24), coefficient length (4096 bits) and work (2000
reductions), because exact [Buchberger's algorithm](https://en.wikipedia.org/wiki/Buchberger%27s_algorithm)
can grow without bound; past a cap the call declines. A coefficient is never compared with a
tolerance there: a decimal coefficient is read as the binary fraction the `Double` holds, so the
basis is exact even for inexact input, and every candidate point is then verified against the
original equations.

When the set of points cannot be listed — a whole line of them, or infinitely many — the call
stays as it was written:

```scala mdoc
run("stationary((x - y)^2, x, y)")
run("stationary(sin(x), x)")
```

and `false` means there are provably none:

```scala mdoc
run("stationary(x + y, x, y)")
```

### Classifying a point

The [second-order test](https://en.wikipedia.org/wiki/Second_partial_derivative_test) reads the
signs of the [Hessian](https://en.wikipedia.org/wiki/Hessian_matrix)'s eigenvalues at the point
(zero judged relative to the largest, so rescaling `f` never moves the verdict), so what it finds is a **local** minimum or
maximum: `2x³ − 6xy + 3y²` has a local minimum at `(1, 1)` and no minimum at all, being
unbounded below.

```scala mdoc:silent
val f = e("x^3 - 3*x + y^2")
```

```scala mdoc
classifyStationary(f, Vector(x, y), Map("x" -> 1.0, "y" -> 0.0), env)
classifyStationary(f, Vector(x, y), Map("x" -> -1.0, "y" -> 0.0), env)
classifyStationary(e("x^4"), Vector(x), Map("x" -> 0.0), env)
```

`Degenerate` is not a failure: at a singular Hessian the test genuinely cannot decide — `x⁴`
has a minimum at the origin and `x³` an inflection, with the same zero Hessian. At the REPL the
classification is appended to `stationary`'s answer as a note:

```scala mdoc:passthrough
lesson.show("stationary(x^3 - 3*x + y^2, x, y)")
```

Unlike `solve`, `stationary` does not bind its answer: several points cannot all be the value
of `x`.

## Convexity

`convex(f, x, y, …)` decides whether `f` is a
[convex function](https://en.wikipedia.org/wiki/Convex_function), and answers `true` only with a
proof and `false` only with a witness:

```scala mdoc
run("convex(x^2 + y^2, x, y)")
run("convex(x^4 + y^2, x, y)")
run("convex(x*y, x, y)")
```

The proof is that **every principal minor** of the symbolic Hessian is non-negative. Not just
the leading ones: those prove a matrix *definite*, and convexity needs only *semidefinite* —
`diag(0, −2)` has leading minors `0` and `0` and is not convex. There are `2ⁿ` principal minors,
so `convex` takes at most six variables (`Limit.MaxConvexityVariables`).

Two refusals are worth knowing. `1/x²` has a positive second derivative everywhere it exists,
but it does not exist at `0`, and a function on a domain with a hole is not convex; and `x·ln x`
is negatively curved at `x = −1`, where it is not a real number — so neither gets an answer:

```scala mdoc
run("convex(1/x^2, x)")
run("convex(x*ln(x), x)")
```

## Equality constraints

`lagrange(f, [[g1], [g2]], x, y, …)` finds the stationary points of `f` on the surface
`g₁ = 0, g₂ = 0, …` by
[Lagrange multipliers](https://en.wikipedia.org/wiki/Lagrange_multiplier). A constraint may be
written as an expression meaning `= 0`, or as an equation; a single one needs no matrix:

```scala mdoc
run("lagrange(x + y, [[x^2 + y^2 - 2]], x, y)")
run("lagrange(x + y, x^2 + y^2 = 2, x, y)")
```

The multipliers are solved for and then dropped from the answer.

## Inequality constraints

`kkt(f, g, h, x, y, …)` **states** the Karush–Kuhn–Tucker conditions of

> minimise `f` subject to `g ≤ 0` and `h = 0`

as one conjunction you can read, check, or hand to `solve`. The convention — minimisation,
`g ≤ 0` — matters, because the sign of every multiplier depends on it. Pass `0` for a group
you do not have:

```scala mdoc:silent
val conditions = e("kkt(x^2 + y^2, 1 - x - y, 0, x, y)").eval(env).toExpression
```

```scala mdoc
conditions.toString
```

The multiplier is named `mu0` here, avoiding any name the problem already uses. The conditions
hold exactly at the optimum `(1/2, 1/2)` with `mu0 = 1`:

```scala mdoc
conditions.eval(env.withBinding("x", _Number(0.5)).withBinding("y", _Number(0.5))
                   .withBinding("mu0", _Number(1)))
```

Solving them is library API, by trying every set of active constraints:

```scala mdoc
kktPoints(e("x^2 + y^2"), e("1 - x - y"), e("0"), Vector(x, y), env)
```

A KKT point is a *candidate*: necessary for a minimum, not sufficient on a non-convex problem.
There are `2ᵐ` active sets for `m` inequalities, so `kktPoints` takes at most ten
(`Limit.MaxKKTInequalities`).

## Numerical minimisation

When there is no closed form, `minimize` iterates from a starting point. The variables are
written as a column — the shape of the starting point and of the answer — and the method is
**always named**, because two methods can stop at different points of the same function:

```scala mdoc
run("minimize((1 - x)^2 + 100*(y - x^2)^2, [[x], [y]], [[-1.2], [1]], bfgs)")
```

| method | what it is |
|---|---|
| `gd` | [steepest descent](https://en.wikipedia.org/wiki/Gradient_descent) with a [backtracking](https://en.wikipedia.org/wiki/Backtracking_line_search) (Armijo) line search; projected under bounds |
| `newton` | [Newton's method](https://en.wikipedia.org/wiki/Newton%27s_method_in_optimization) on the symbolic Hessian; declines where the Hessian is not positive definite rather than modifying it |
| `bfgs` | [BFGS](https://en.wikipedia.org/wiki/Broyden%E2%80%93Fletcher%E2%80%93Goldfarb%E2%80%93Shanno_algorithm) with a strong-[Wolfe](https://en.wikipedia.org/wiki/Wolfe_conditions) line search |
| `pbfgs` | **projected** BFGS with an active set, for box constraints — named for what it is, not L-BFGS-B |

The example is the [Rosenbrock function](https://en.wikipedia.org/wiki/Rosenbrock_function) from
its classic start. Bounds are two more columns before the method, with `inf` where there is none;
only `gd` and `pbfgs` take them, and `bfgs` or `newton` given bounds declines and names the two
that do:

```scala mdoc
run("minimize((1 - x)^2 + 100*(y - x^2)^2, [[x], [y]], [[-1.2], [1]], [[-inf], [-inf]], [[0.5], [inf]], pbfgs)")
```

**An answer is certified.** The iteration runs until the point is stationary to a tight target,
and it is then checked against the tolerance `=` uses at the current precision. Stationarity is
measured as a **pure number** — the change the gradient still predicts over the distance
travelled, relative to the decrease achieved — so the verdict does not depend on the units of
`f` or of any variable: `1e-10*(x - 3)^2` and `1e10*(x - 3)^2` are answered alike, where a bound
on the gradient's size would certify the first at its starting point. Under bounds it reads the
*projected* gradient, which vanishes at a constrained minimum where the gradient does not.
**An answer is a minimiser, not merely a stationary point**: where the gradient vanishes exactly
— a start at the top of `x^4 - 2*x^2` — the curvature is checked too, and a maximum or a saddle
is refused. A point that fails is not returned. Instead the call stays symbolic, and the REPL
says why:

```scala mdoc:passthrough
lesson.show("minimize(x + y, [[x], [y]], [[0], [0]], bfgs)")
```

The gradient is the symbolic derivative, and Newton's Hessian the symbolic Hessian, evaluated at
each iterate. A call takes at most 100 variables and 2000 iterations (`Limit.MaxMinimizeVariables`,
`Limit.MaxMinimizeIterations`); at the iteration cap the certificate still decides, so gradient
descent on the Rosenbrock function declines there rather than answer a point it has not reached.
The same reason is available to a program as a `MinimizeFailure`:

```scala mdoc
minimize(e("x^2 - y^2"), Vector(x, y), Vector(0.5, 0.5), None, MinimizeMethod.Newton, env)
```

## Quadratic programming

`qp(H, f, A, b, lb, ub)` minimises **`½ zᵀHz + fᵀz` subject to `A z ≤ b` and `lb ≤ z ≤ ub`**
— the `½` and the `≤` stated first, because the literature writes both conventions and a
silent choice would make every answer wrong for half its readers. `qp(H, f, A, b, Aeq, beq, lb,
ub)` adds `Aeq z = beq`. A group that is absent is written `0` (the `kkt` convention), an absent
bound `-inf` / `inf`, and a number for `lb` or `ub` applies to every variable. It is the problem
a linear [model-predictive controller](https://en.wikipedia.org/wiki/Model_predictive_control)
solves every cycle — a [quadratic program](https://en.wikipedia.org/wiki/Quadratic_programming).

```scala mdoc:passthrough
lesson.show("qp([[1, -1], [-1, 2]], [[-2], [-6]], [[1, 1], [-1, 2], [2, 1]], [[2], [2], [3]], 0, inf)")
```

The note names the constraints holding with equality at the answer — which input is saturated,
which limit binds — the information an experimenter wants from the active set.

**On exact data the answer is exact.** Under `exact on`, with every operand exact and `H` positive definite, the
active set the solver found is taken as a hypothesis: its KKT system is solved over the rationals and certified
exactly (each inequality multiplier non-negative, every constraint satisfied) before it replaces the decimal
answer, so `qp([[2, 0], [0, 2]], [[-2], [-5]], [[1, 2]], [[3]], 0, 10)` is `[[2/5], [13/10]]`. A certificate that
fails, a semidefinite `H`, or work past `Limit.MaxExactMatrixWork` keeps the decimal answer.

For a **positive definite** `H` — every MPC Hessian `ΓᵀQΓ + R` with `R` definite — the solver
is the **Goldfarb–Idnani dual [active-set method](https://en.wikipedia.org/wiki/Active-set_method)**:
it starts from the unconstrained minimum, needs no feasible starting point, and finds infeasibility
by itself. That verdict is numerical — a nearly singular `H` can make a reachable constraint look
unreachable — so before `Infeasible` is answered the exact linear program below decides, and a
problem it finds feasible is finished by the primal method from its point. A merely **semidefinite**
`H`, where some direction costs nothing, goes to the **primal active-set method** instead. It
starts from a feasible point, and follows a direction
of zero curvature until a constraint stops it, or reports the problem `Unbounded` when none
does. `H = 0` is a linear program. Neither method regularises `H`, which would solve a
different problem. The start is the **smallest feasible point**, itself a definite QP the dual
method solves, so a semidefinite `qp` accepts as many variables as a definite one. The exact
linear program below is still what **proves** a semidefinite problem infeasible, and what starts
one whose smallest point cannot be found; there `qp` inherits `lp`'s caps — 40 variables, 80 rows
of `A` and `Aeq`, coefficients of 2048 bits — and past them it declines and says that the linear
program did. Where a semidefinite problem has many optimal points, the one answered is the one
its start leads to: optimal and certified, but not chosen among the others. Like `minimize`, an answer is **certified**: the KKT conditions are checked,
relative to the problem's scale, against the tolerance `=` uses, and a point that fails is not
returned.

**The variables' units do not matter.** The problem is solved with each variable in its own length — from
`H`'s diagonal for a variable with curvature (a Jacobi scaling), from its rows for one without — every
length a power of two, so the scaling and its undoing are exact and a variable on a bound stays exactly on
it; the answer is then certified again in the original units. The certificate reads each variable at the
size its own cost, curvature and rows give it, never at the size of the largest variable or the farthest
bound, so a variable written in units of `10⁻⁴` beside one in units of `10⁴` is answered as if both were
written alike. A constraint with a very large right-hand side, or a bound at `±10¹²` (an output bound
written as "no bound"), does not loosen the test of the others.

```scala mdoc:passthrough
lesson.show("qp(eye(2), [[0], [0]], [[1, 0], [-1, 0]], [[-1], [-1]], -inf, inf)",
            "qp([[1, 0], [0, 0]], [[-2], [-1]], [[1, 1]], [[3]], 0, inf)",
            "qp([[1, 0], [0, 0]], [[0], [-1]], 0, 0, -inf, inf)")
```

A program calls `qpSolve`, which returns the active set with the answer; passing it back as
`warm` for the next, nearly identical problem saves the iterations (never the answer, which is
unique). That is how a control loop uses it; the REPL has no loop, so it does not offer it. A
controller that solves one problem per cycle with new data also keeps the parts that do not change
— `H` checked and factored, every constraint's normal — through
[`mpcQpPrepared`](control.md#from-a-program-the-mpc-building-blocks), which solves to the same bits
as a fresh `qpSolve`. A refusal is a `QpFailure` naming the reason: `NotConvex`, `Infeasible`,
`Unbounded`, `MaxIterations`, `Uncertified` with the residual, or `FeasibleStart` when the linear
program that starts a semidefinite problem declined. The caps are 500 variables, 2000 constraint
rows (bounds included) and 2000 active-set changes.

```scala mdoc
val h = _MatrixValue(2, 2, Array(1.0, -1.0, -1.0, 2.0))
val a = Some((_MatrixValue(3, 2, Array(1.0, 1.0, -1.0, 2.0, 2.0, 1.0)), Vector(2.0, 2.0, 3.0)))
val inf = Double.PositiveInfinity
val first = qpSolve(h, Vector(-2.0, -6.0), a, None, Vector(0.0, 0.0), Vector(inf, inf), Set.empty, env)
val next  = qpSolve(h, Vector(-2.1, -5.9), a, None, Vector(0.0, 0.0), Vector(inf, inf),
                    first.toOption.fold(Set.empty[QpConstraint])(_.active.toSet), env)
```

## Nonlinear least squares

`lsqfit` finds the parameters that make a model fit data best — the ones minimising the sum of
squared residuals `‖r(p)‖²`. The **curve-fit form** takes the model, its independent variable,
the data and the parameters as a column of names with a starting point:

```scala mdoc:passthrough
lesson.show("T := transpose(tabulate(k, k, 0, 10))",
            "Y := transpose(tabulate(2*exp(-0.5*k), k, 0, 10))",
            "lsqfit(a*exp(b*t), t, T, Y, [[a], [b]], [[1], [0]])")
```

The **residual form** takes the residual column itself, for a fit that is not one curve through
one data set. Over data it is written cell by cell, because `Y - a*exp(b*T)` with `T` a column
stays an unevaluated product:

```scala mdoc:passthrough
lesson.show("lsqfit(transpose(tabulate(at(Y, k, 1) - a*exp(b*at(T, k, 1)), k, 1, 11)), [[a], [b]], [[1], [0]])")
```

Bounds are two more arguments (`-inf`/`inf` for none, a number applying to every parameter),
and the trailing word `cov` answers the row `[[p, C]]` with the covariance
`C = σ²·(RᵀR)⁻¹`, `σ² = ‖r‖²/(m − n)`, for tuple assignment. There is none — `false` in its
place — when there are as many residuals as parameters, or when a bound is active, since the
linearised approximation it rests on does not hold at a boundary.

**How it is solved, and when it answers.**
[Levenberg–Marquardt](https://en.wikipedia.org/wiki/Levenberg%E2%80%93Marquardt_algorithm), each
step solved by QR of the augmented Jacobian — never `JᵀJ`, which squares the condition number — and scaled by the
Jacobian's column norms, so the iteration is the same whatever units a parameter is written in.
A point is answered only if every Jacobian column is orthogonal to the residual within the
precision's tolerance (a cosine, so the test has no units either), or the residual is at the
rounding level of an exact fit. A far start that stalls is declined, never answered; so is a
fit whose parameters are not **[identifiable](https://en.wikipedia.org/wiki/Identifiability)**,
judged by the rank of the column-normalised Jacobian, so a parameter's units alone never make it
look unidentifiable. A residual that depends on `a + b` only has a whole line of minimisers, and
any one point would be arbitrary:

```scala mdoc:passthrough
lesson.show("lsqfit((a + b)*t, t, T, Y, [[a], [b]], [[1], [1]])")
```

A program calls `curveFit` or `lsqfit`, whose `LsqResult` carries the iterations, the residual
norm, the covariance and which parameters a bound holds. The curve form compiles the model and its
gradient once and loops over the samples, so it is the faster of the two on long data. A fit is held
to 100 iterations and to `m·n² ≤ 4·10⁵` (residuals times parameters squared, `Limit.MaxLsqWork`),
measured at about two seconds in a browser.

## Nonlinear equations

`nsolve(F, [[x], [y]], x0)` finds a root of a **square** nonlinear system — `n` equations in `n`
unknowns — from a starting point. `F` is a column whose cells are expressions meaning `F_i = 0`, or
equations `l = r`; the unknowns are a column of names, `minimize`'s shape:

```scala mdoc:passthrough
lesson.show("nsolve([[x^2 + y^2 = 4], [x - y]], [[x], [y]], [[1], [0]])")
```

Two more arguments bound the unknowns (`-inf`/`inf` for none, a number applying to every unknown),
and a root outside the box is not a root of the bounded problem.

**How it is solved, and when it answers.**
[Powell's dogleg](https://en.wikipedia.org/wiki/Powell%27s_dog_leg_method)
[trust region](https://en.wikipedia.org/wiki/Trust_region) — the Newton step while it
fits the region, the steepest-descent step of `‖F‖²` when the region is smaller, and the path
between the two otherwise — with the Jacobian's columns scaled so the iteration is the same in
whatever units an unknown is written. A point is answered only if **every equation vanishes against
the size of its own terms** at the precision's tolerance (so a tiny equation is not certified by
being tiny) and the Jacobian there is nonsingular, which is what makes the root isolated. The point
where `‖F‖²` is smallest but not zero — what a least-squares fit would return — is declined:

```scala mdoc:passthrough
lesson.show("nsolve([[x^2 + 1], [y - 1]], [[x], [y]], [[0.7], [0]])")
```

The iteration aims far below the tolerance — at `10⁻¹⁰` of each equation's terms, then one more
Newton step kept only if it lowers `|F|` — and the certificate decides afterwards, so a root is
answered to the digits Newton's convergence gives rather than to the displayed ones.

A program calls `nsolve(F, vars, x0, bounds, env)` on expressions, or
`nsolve(f, jacobian, scale, x0, lo, hi, env)` on numeric callbacks for the system, its Jacobian
(row-major) and each equation's term size — what the certificate measures against, since a
callback carries no terms of its own. Either answers a `RootResult` or a `RootFailure`
(`SingularJacobian`, `NotARoot` with the residual, `MaxIterations`, …). A start already at the root
answers in no iterations, so the previous step's solution is the warm start of the next.

## Linear programming

`lp(f, A, b, lb, ub)` is [linear programming](https://en.wikipedia.org/wiki/Linear_programming):
it minimises **`fᵀx` subject to `A x ≤ b` and `lb ≤ x ≤ ub`**, `qp`'s shape
without the Hessian: an absent group is `0`, an absent bound `-inf` / `inf`, and `lp(f, A, b, Aeq,
beq, lb, ub)` adds equalities. The note gives the optimal value and the binding constraints:

```scala mdoc:passthrough
lesson.show("lp([[-3], [-5]], [[1, 0], [0, 2], [3, 2]], [[4], [12], [18]], 0, inf)")
```

That is `max 3x + 5y`, written as a minimisation of its negative. **It is solved exactly**: the
two-phase [simplex method](https://en.wikipedia.org/wiki/Simplex_algorithm) runs over the
rationals, so every decision a floating-point simplex makes with a tolerance — is this reduced
cost negative, is this ratio a tie — is made exactly. An infeasible or an unbounded problem is
therefore *proved* so, not suspected, and reaching the end of the iteration is itself the
certificate of optimality; [Bland's rule](https://en.wikipedia.org/wiki/Bland%27s_rule) (the
lowest index enters, the lowest index leaves on a tie) rules out cycling on a degenerate problem;
and in exact mode the answer is exact. A decimal coefficient is read as the binary fraction its
`Double` holds, and the answer rounded once at the end:

```scala mdoc:passthrough
lesson.show("exact on", "lp([[-1], [-1]], [[3, 1], [1, 3]], [[1], [1]], 0, inf)", "exact off",
            "lp(1, [[1], [-1]], [[1], [-2]], -inf, inf)")
```

The tableau is kept **fraction-free**: integer rows over one common denominator, each pivot an
exact integer division (every entry is a minor of the basis), since a fraction pays a gcd on every
operation and that, more than the numbers' size, is what made a rational simplex slow. The cost of
exactness is still the size the integers grow to, so the call takes at most 40 variables, 80
constraints, 20000 pivots and coefficients of 2048 bits, and its time is bounded by a count of
the arithmetic done (`Limit.MaxLpWork`, about two seconds in a browser); past any of them it
declines and says so. When the
optimum is not unique, the vertex Bland's rule reaches is returned. A program calls `lpSolve`,
whose `LpResult` carries the value and the active set.

## Constrained nonlinear programming

`nlp(f, [[x], [y]], x0, g, h, method)` minimises `f` subject to **`g ≤ 0` and `h = 0`** — the
`kkt` convention, minimisation with `g ≤ 0` — from the starting point `x0`. Each group is a
column, one constraint, or `0` when there is none, and a cell may be written as a relation;
`lb` and `ub` before the method add bounds. The method is always named. `sqp` is
[sequential quadratic programming](https://en.wikipedia.org/wiki/Sequential_quadratic_programming):
one `qp` per step on the constraints linearised at the current point, an `ℓ₁` merit function
deciding the step. The other, `auglag`, is an
[augmented Lagrangian](https://en.wikipedia.org/wiki/Augmented_Lagrangian_method), minimising a
penalised objective with multiplier estimates that improve each round. The acceptance problem of the MPC requirement, `min x + y` on
the disc `x² + y² ≤ 2`:

```scala mdoc:passthrough
lesson.show("nlp(x + y, [[x], [y]], [[1], [0]], x^2 + y^2 <= 2, 0, sqp)")
```

The note names the inequality that binds and its multiplier `μ`, the sensitivity of the
optimum to that constraint: `∇f + μ∇g = 0` there, with `μ ≥ 0`. Equalities and bounds combine:

```scala mdoc:passthrough
lesson.show("nlp(x^2 + 2*y^2, [[x], [y]], [[0], [0]], 0, x + y = 3, auglag)",
            "nlp((1 - x)^2 + 100*(y - x^2)^2, [[x], [y]], [[-1.2], [1]], 0, 0, -inf, [[0.5], [inf]], sqp)")
```

**What is answered is a *local* KKT point**, as with `minimize`: on a non-convex problem the
two methods, or two starting points, may stop at different ones. Either way the point is
**certified** before it is returned: stationarity of the Lagrangian, feasibility, `μ ≥ 0` and
complementarity, each measured against the terms it is made of, so the verdict does not change
when the objective or a variable is rescaled. Both methods also **iterate** with each variable in
its own length — its start or its bound width, else its size relative to the others read off the
constraints — so a problem rescaled by any factor from `10⁻⁶` to `10⁶` takes the same number of
iterations. SQP keeps its Hessian positive definite by Powell's damped BFGS update, so every
subproblem is a `qp` the Goldfarb–Idnani solver accepts. A call takes at most 100 variables, 200
SQP iterations and 50 augmented-Lagrangian rounds. A
problem whose constraints admit no point is declined, not answered:

```scala mdoc:passthrough
lesson.show("nlp(x^2, [[x]], 0, [[x + 1], [1 - x]], 0, sqp)")
```

A program calls `nlpSolve`, whose `NlpResult` carries the multipliers of both groups and the
active inequalities; `qpSolve`'s `QpResult` now carries its multipliers too, which is what
the SQP iteration reads.

## Derivative-free minimisation (uncertified)

Everything above answers only what it can certify. One function, for programs only, does not:
`minimizeDerivativeFree(f, x0, lo, hi[, integer], method, env)` minimises a Scala callback
`Array[Double] => Double` that has no formula and no gradient — a closed-loop simulation scoring a
controller's tuning, say — and its answer says so by its **type**: an `UncertifiedMinimum`, never the
`MinimizeResult` `minimize` returns.

- `PatternSearch` ([compass search](https://en.wikipedia.org/wiki/Pattern_search_%28optimization%29))
  polls one step along each coordinate, moves on any decrease and
  halves the steps when none helps. For a smooth objective the steps shrink to a stationary point;
  for a non-smooth one there is no such promise. It accepts **integer coordinates** (a set of
  indices, in the overload that takes one), whose step never falls below 1 and whose bounds are
  rounded inwards.
- `NelderMead` ([Nelder–Mead](https://en.wikipedia.org/wiki/Nelder%E2%80%93Mead_method)) moves a simplex, each trial point projected into the bounds. It has no convergence
  result at all, even on smooth convex functions, and takes no integer coordinates.

Steps and the stopping tolerance are measured in each variable's own scale — its bound width, else
`|x0|`; a real variable with neither declines, since it has no scale to measure a step in — so
rescaling a variable by a power of two rescales the path exactly. The answer carries the point, its
value, the evaluations spent, the final step and why the search stopped. The search is deterministic, counts its
evaluations against `Limit.MaxDerivativeFreeEvaluations` (an exhausted budget is a `Left` carrying
the best point so far), and is not designed for a noisy objective, on which both methods may stop
early.

## Bayesian optimisation (uncertified)

When each evaluation is the cost — a whole simulation per candidate — pattern search spends too many.
`bayesianMinimize(f, lo, hi, evaluations, initial, acquisition, seed, env)`, for programs only, fits a
[Gaussian process](https://en.wikipedia.org/wiki/Gaussian_process) to the points evaluated so far and
spends each new evaluation where the process predicts most improvement
([Bayesian optimisation](https://en.wikipedia.org/wiki/Bayesian_optimization)). The box must be
finite; `initial` points come from a seeded Latin hypercube, and the acquisition is always named:
`ExpectedImprovement`, or `LowerConfidenceBound(κ)`, which explores more as `κ` grows. The answer
is a `BayesianMinimum` — the best point evaluated and every point and value of the run — uncertified by
its type, as `minimizeDerivativeFree`'s is. On the Branin function it gets below `0.3980` (the minimum
is `0.397887`) in 40 evaluations, where pattern search needs 65 to do as well.

The run is **deterministic**: every random choice comes from the library's own generator and the seed,
so the same call gives the same run every time, and the same initial design on the JVM and in the
browser; after it the two platforms' `exp` and `log` may steer the runs slightly apart. It works in the box
scaled to the unit cube, so rescaling a variable rescales the run, and a non-finite value of `f` stays in
the history while the surrogate sees the worst finite value instead. Each step refits the process, so
the run is held to `Limit.MaxBayesianEvaluations` (50 by default: about half a second of the run's own
work in a browser for two variables and 1.5 s for five, beside the evaluations themselves).

A ten-argument form adds two things. `integer`, the set of variables that take whole values only: each
whole value owns an equal share of the cube, the run never evaluates a point twice, and a box of integers
only stops once every point in it has been evaluated. `noise`, `ObjectiveNoise.Deterministic` or `Noisy`: with
`Noisy` the answer is the evaluated point the process predicts lowest, reported with that prediction,
rather than the lowest value observed, which noise makes too optimistic. `BayesianMinimum` and
`UncertifiedMinimum` share the trait `UncertifiedOptimum` (the point, its value and the evaluation count).

## Learning a fuzzy controller from data: ANFIS (uncertified)

`anfis(inputs, output, antecedents, xs, ys, settings, env)`, for programs only, fits a first-order Sugeno
[fuzzy controller](logic.md) to samples by [ANFIS](https://en.wikipedia.org/wiki/Adaptive_neuro_fuzzy_inference_system)'s
hybrid rule:

- **Model:** the rules are the antecedents given, each `variable is term` or a conjunction of them, and every
  term is a Gaussian.
- **Each epoch:**
  - solves the rules' linear consequents by least squares, with QR and never the normal equations;
  - moves the Gaussians' means and spreads one normalised gradient step of the squared error. A mean moves in
    widths of its universe and a spread in log units, so a spread stays positive and the same settings behave
    the same in any units. The least squares also reads each input in its universe's width, and the gradient never
    squares a spread, so inputs measured around `1e-170` or `1e170` fit as well as around 1.
- **Step length:** a step that does not lower the training error is halved, and one that does is tried 10 %
  longer next time.
- **Held-out samples:** the last `validation` fraction of the samples is held out, rounded down (`0.29` of 100
  samples is 29, although `100 · 0.29` is `28.999…` in `Double`). The epoch with the least error on them is
  kept, the later one on a tie, so the last when no held-out sample fires a rule.

The answer is an `AnfisFit`: the controller (under the product t-norm), its root-mean-square error on the
training and the held-out samples, the epochs made, the one kept, and why it stopped (`EpochsDone`,
`Converged` or `BudgetSpent`). It is uncertified by its type, since the error is not convex in the premises.

A fit is held to `Limit.MaxAnfisWork`, about 3 s of work in a browser. When another epoch would pass it, the
fit keeps the best parameters so far. A fit whose first evaluation alone would pass it declines.

The process is available on its own, in `statistics`: `gpFit(x, y, kernel, hyper, env)` conditions a
process with the squared-exponential or a Matérn (3/2, 5/2) kernel on data and predicts a mean and a
variance anywhere, by one Cholesky factorisation, never an inverse. Its variances are relative to the
data's own, so the units of the outputs do not matter, and `gpFitHyper` (in `optimize`) finds the
length scales and variances by maximising the likelihood from a few seeded starts — a local search on a
function that is not convex, so also uncertified.

## Raising a cap

Every solver here stops at a budget — a dimension, an iteration count, a coefficient's size —
and declines past it rather than run without end. The defaults were measured for the browser
REPL, where a frozen tab cannot be interrupted. A program with time to spare raises one on its
`Environment` (`Limit` lists them all); the answer is certified exactly as before, only the
amount of work allowed changes. For a linear program the time is bounded by `MaxLpWork`, a
count of the exact arithmetic done (about two seconds in a browser); the dimension caps only
check the input. Here a linear program one variable past `MaxLpVariables`:

```scala mdoc
val wide = e(s"lp(ones(${MaxLpVariables + 1}, 1), 0, 0, 1, inf)")
wide.eval(env).isRight                                                     // declined at the default
wide.eval(env.withLimit(Limit.MaxLpVariables, MaxLpVariables + 1)).isRight // answered
```

The REPL and the browser keep the defaults.

## Where to go next

- The full grammar of every call is on the [cheat sheet](cheatsheet.md#optimization).
- The design decisions — why elimination rather than a linear solver, why projected BFGS rather
  than L-BFGS-B — are summarised in the [architecture](architecture.md) page.
