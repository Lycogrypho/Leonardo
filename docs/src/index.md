---
title: Leonardo
nav_order: 1
---

<p style="text-align:center"><img src="Banner.svg" alt="Leonardo" style="max-width:100%;width:100%"/></p>

Leonardo is a [Scala](https://en.wikipedia.org/wiki/Scala_(programming_language)) 3 symbolic
mathematics library and [Computer Algebra System](https://en.wikipedia.org/wiki/Computer_algebra_system)
(CAS). It parses mathematical expressions into an immutable
[abstract syntax tree](https://en.wikipedia.org/wiki/Abstract_syntax_tree) and evaluates them either
numerically — when all variables are bound — or symbolically, returning a simplified
expression tree. It needs no Python runtime, no foreign binary and no interop layer: just a
dependency line, on the [JVM](https://en.wikipedia.org/wiki/Java_virtual_machine) or, compiled by
Scala.js, in a web browser, with identical answers on both.

Named after [Leonardo Pisano](https://en.wikipedia.org/wiki/Fibonacci), known as Fibonacci, the author of the [Liber Abaci](https://en.wikipedia.org/wiki/Liber_Abaci).

## Try it in your browser

**[Open the browser REPL](https://lycogrypho.github.io/Leonardo/app/){: .btn .btn-primary }**

The whole system compiled to JavaScript — no install, no sign-up, no server. Differentiate,
integrate, solve, invert a matrix, take a Laplace transform, or plot a function. Sessions are
saved in your own browser and a link carries its session in the
[URL fragment](https://en.wikipedia.org/wiki/URI_fragment), so nothing you type ever leaves the tab.

## What sets it apart

- **Exact when asked.** With `exact on`, literals are exact
  [rational numbers](https://en.wikipedia.org/wiki/Rational_number) read as written, square roots
  stay exact [surds](https://en.wikipedia.org/wiki/Quadratic_irrational_number) (`1 ± √2`), `pi`
  and `e` stay symbols, and every other transcendental is computed to a settable working precision
  in [arbitrary-precision arithmetic](https://en.wikipedia.org/wiki/Arbitrary-precision_arithmetic).
  Calculus, linear algebra, inequalities and domains stay exact on exact input.
- **Declines rather than guesses.** An operation outside what the library can compute is returned
  unevaluated, and at the prompt a note says why. The numeric methods — `minimize`, `qp`,
  `lsqfit`, `nlp`, `nsolve`, the ODE integrator, the SVD, the definite integral — check their own
  answer against a stated tolerance, and an answer that fails the check is a decline, never a
  number.
- **Units-invariant numerics.** A numerical test compares a quantity with the terms that form it,
  never with a fixed absolute threshold, so a rank, a double root or a converged minimum does not
  change when the input is written in other units; a
  [badly conditioned](https://en.wikipedia.org/wiki/Condition_number) textbook formula is replaced
  by a stable one.
- **A tool for AI assistants.** `leonardo-mcp` serves the REPL over the
  [Model Context Protocol](https://en.wikipedia.org/wiki/Model_Context_Protocol), so a client
  built on a [large language model](https://en.wikipedia.org/wiki/Large_language_model) delegates
  symbolic, exact and certified numeric work to Leonardo instead of computing in-model.
- **Executed documentation.** Every example on this site, every lesson transcript and the cheat
  sheet's *Result* column are run when the site is built, so a changed answer fails the build.

Here is a session, run when this page was built:

```scala mdoc:silent
import it.grypho.scala.leonardo.cli.Session

val session = Session()
```

```scala mdoc
session.execute("solve(x^2 - 4 > 0, x)")
session.execute("maclaurin(1/x, x, 3)")
session.execute("exact on")
session.execute("0.1 + 0.2")
session.execute("solve(y^2 - 2*y - 1 = 0, y)")
```

The second answer is a refusal with its reason: `1/x` has no Maclaurin series, because its
constant term is undefined at `0`.

## Getting Leonardo

The library, for Scala 3.3 LTS on [Maven Central](https://central.sonatype.com/artifact/it.grypho/leonardo_3):

```scala
libraryDependencies += "it.grypho" %% "leonardo" % "@VERSION@"
```

The REPL, with nothing to clone or build — [coursier](https://get-coursier.io/) fetches it and starts
a session:

```
cs launch it.grypho:leonardo-repl_3:@VERSION@ -M it.grypho.scala.leonardo.cli.repl
```

The MCP server for an AI assistant: see [MCP server](mcp.md). Since 3.9.0 every module needs
**JDK 25**; 3.8.x runs on Java 8. [Getting Started](getting-started.md) has the
details.

## Quick start

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.scalar.*
import it.grypho.scala.leonardo.parser.Parser
```

Parse an expression and [differentiate](https://en.wikipedia.org/wiki/Derivative) it symbolically:

```scala mdoc
val expr = Parser.parse("x^3 + 2*x").get
val d    = derive(expr, _Variable("x"))
simplify(d).toString
```

Evaluate it numerically at `x = 2`:

```scala mdoc
val env = new Environment(5, Map("x" -> _Number(2.0)))
d.eval(env)
```

## Features

| Domain | Capability |
|--------|------------|
| **Parsing** | [Recursive descent](https://en.wikipedia.org/wiki/Recursive_descent_parser); implicit multiplication, multi-character names, right-associative `^` |
| **Algebra** | `+` `-` `*` `/` `^`; the trigonometric, hyperbolic and reciprocal functions and their inverses, `exp`, `ln`, `log`, `abs`; `floor`, `ceil`, `round`, `mod`; `pi`, `e`, `eulergamma`, `goldenratio` (kept as symbols), `i`, `inf`; integers in any base from 2 to 36 |
| **Calculus** | Symbolic differentiation, limits, finite and closed-form `sum`/`product`, indefinite integration (a verified rule table, parts, partial fractions, substitutions), definite and improper integration (by the antiderivative, or certified adaptive quadrature) |
| **Simplification** | Single-pass structural reduction; fixpoint `simplifyFully`; like terms and common factors collected by the REPL's `simplify` |
| **Matrices** | Symbolic `_Matrix` + dense `_MatrixValue`; arithmetic, `det`, `inv`, the decompositions (`lu`, `qr`, `eig`, `jordan`, `chol`, `svd`), block matrices, `norm`, `dot`, `cross`, `trace`, `rank`, `pinv` |
| **Equations** | `_Equation` relation; `solve` (linear exact, quadratic, numeric bisection, inequalities, matrix unknowns); `solveSystem`, with more equations than unknowns solved when consistent |
| **Complex** | `_Complex(re, im)`; full field arithmetic; `exp log sin cos tan` on complex args; principal roots |
| **Transforms** | Laplace, the two-sided and causal Fourier transforms, inverse Laplace, the one-sided z-transform and its inverse, `dft`/`idft`/`conv` |
| **Series** | Taylor and Maclaurin, numeric Fourier series, Padé approximants, Laurent series about a pole |
| **Logic** | Boolean, [three-valued](https://en.wikipedia.org/wiki/Three-valued_logic) (Kleene), symmetric ternary and [fuzzy](https://en.wikipedia.org/wiki/Fuzzy_logic) — one shared rule table; simplification, `cnf`/`dnf`, minimal forms `mindnf`/`mincnf`, `equivalent`, truth tables, defuzzification |
| **Probability & statistics** | Distributions as first-class values; `expect`/`variance` by linearity; Bayes' theorem and conjugate posteriors; seeded sampling and PRBS; descriptive and order statistics, regression by QR (ridge and weighted too), recursive least squares, t, proportion, variance and independence tests, ANOVA |
| **Optimization** | Stationary points solved and classified; convexity; Lagrange and KKT conditions; certified numeric `minimize`, `qp`, `lsqfit`, `nlp` and `nsolve`; exact `lp` |
| **Vector calculus** | `grad div curl laplacian` in Cartesian, cylindrical, and spherical coordinates; `jacobian hessian` in Cartesian |
| **Control** | Transfer-function algebra, poles and stability, the Routh table, step/impulse response, Bode/Nyquist, the root locus, state space, controllability and pole placement, discretisation, linearisation, ARX identification, MPC prediction matrices, LQR and the Kalman filter |
| **ODEs** | Initial-value problems: closed forms where possible, linear systems by the matrix exponential, certified Runge–Kutta for nonlinear systems |
| **Exact arithmetic** | Opt-in rational tier, square roots kept as exact surds (`√13`), arbitrary-precision transcendentals and a user-settable working precision; `rationalize` brings a decimal back |
| **Intervals** | `[lo, hi]` values of [interval arithmetic](https://en.wikipedia.org/wiki/Interval_arithmetic) with rigorous, outward-rounded bounds through arithmetic and the elementary functions; a comparison of overlapping intervals answers `unknown` |
| **Domain analysis** | `domain`, `differentiable` and `singularities`: where an expression is defined, where it is differentiable, and its poles with their orders |
| **Special functions & sequences** | The factorial and gamma family, `erf`, `digamma`, the incomplete gamma and beta, the special integrals `Si`/`Ci`/`Ei`/`li`/Fresnel; Fibonacci and its relatives, `binom`, `catalan`, `harmonic`, `tabulate` |
| **Number theory** | `gcd`, `lcm`, primality with proof, factorisation, the totient, prime counting, modular inverses, the Chinese remainder theorem, continued fractions, Bernoulli, Stirling, Bell and partition numbers |
| **LaTeX** | Any result rendered as [LaTeX](https://en.wikipedia.org/wiki/LaTeX) on a second channel, typeset by the browser REPL |
| **Sampling** | `sample(e, v, lo, hi, n)` → `Vector[(Double, Double)]`; compiled `Double ⇒ Double` fast path |
| **REPL** | Interactive session in a terminal or a browser: bindings, functions with parameters, session scripts, shareable links, plots |
| **MCP server** | The REPL as a tool an AI assistant calls over the Model Context Protocol (`leonardo-mcp`) |

## New here? Start with a lesson

Twenty-three short lessons, each ending in an exercise, and every example on them is executed when this
site is built. Two branches, by what you are holding:

- **[Lessons: at the prompt](lessons/repl.md)** — the REPL, in a terminal or in your browser.
  Nothing to install; [R1](lessons/r1.md) opens in the browser REPL.
- **[Lessons: in your program](lessons/library.md)** — Leonardo as a library in your own Scala.
  Starts at [L1](lessons/l1.md) with a dependency line.

The pages below are the *reference*: they answer "what does this do?", where a lesson asks
"how do I get started?".

## Pages

- [Getting Started](getting-started.md) — add to your project, first expressions
- [Features](features.md) — the complete feature reference
- [Expressions & Evaluation](expressions.md) — the AST and dual eval model
- [Calculus](calculus.md) — differentiation, integration, sampling
- [Matrices](matrix.md) — the matrix domain
- [Equations](equations.md) — relations, solver, complex numbers
- [Logic](logic.md) — boolean, three-valued, symmetric ternary, and fuzzy logic
- [Sequences](sequences.md) — Fibonacci and friends, and the generic tabulator
- [Number theory](numbertheory.md) — divisors, primes, modular arithmetic, counting sequences
- [Control Systems](control.md) — transfer functions, stability, response, discretisation
- [Optimization](optimization.md) — stationary points, convexity, constrained and numeric optimisation
- [Interactive REPL](repl.md) — session commands and scripts
- [Browser REPL](https://lycogrypho.github.io/Leonardo/app/) — the same REPL, in your browser
- [Cheat sheet](cheatsheet.md) — every REPL command on one page
- [MCP server](mcp.md) — Leonardo as a tool for an AI assistant
- [Architecture](architecture.md) — package diagram and design decisions
- [Developer Guide](developer.md) — onboarding reference for contributors
- [Lessons: at the prompt](lessons/repl.md) · [Lessons: in your program](lessons/library.md) —
  the guided path through both of the above

## Licence

Leonardo is licensed under the
[Apache License, Version 2.0](https://www.apache.org/licenses/LICENSE-2.0) —
Copyright 2023-2026 Cosimo Attanasi. Use, modification and redistribution are permitted,
including in closed-source and commercial work, provided the licence and copyright notices
are kept and changes are stated.
