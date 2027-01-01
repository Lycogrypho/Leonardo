<p align="center"><img src="docs/src/Banner.svg" alt="Leonardo" width="100%"/></p>

[![CI](https://github.com/Lycogrypho/Leonardo/actions/workflows/ci.yml/badge.svg)](https://github.com/Lycogrypho/Leonardo/actions/workflows/ci.yml)
[![Maven Central](https://img.shields.io/maven-central/v/it.grypho/leonardo_3.svg?label=Maven%20Central)](https://central.sonatype.com/artifact/it.grypho/leonardo_3)
[![Docs](https://github.com/Lycogrypho/Leonardo/actions/workflows/pages.yml/badge.svg?branch=main)](https://lycogrypho.github.io/Leonardo/)
[![Scaladoc](https://img.shields.io/badge/scaladoc-API-blue.svg)](https://lycogrypho.github.io/Leonardo/api/index.html)
[![License](https://img.shields.io/badge/license-Apache%202.0-green.svg)](LICENSE)
[![Scala](https://img.shields.io/badge/scala-3.3%20LTS-red.svg)](https://www.scala-lang.org/)


## Introduction

Leonardo is a [Scala](https://en.wikipedia.org/wiki/Scala_(programming_language)) 3 symbolic math library and [Computer Algebra System](https://en.wikipedia.org/wiki/Computer_algebra_system) (CAS). The name is an homage to [Leonardo Pisano](https://en.wikipedia.org/wiki/Fibonacci), commonly known as Fibonacci, the Italian mathematician and author of the [Liber Abaci](https://en.wikipedia.org/wiki/Liber_Abaci): with his works he introduced [Hindu–Arabic numerals](https://en.wikipedia.org/wiki/Hindu%E2%80%93Arabic_numeral_system) and mathematical notation to the Western world.

**Where it fits.** Scala is well served for *numerical* work — [Spire](https://github.com/typelevel/spire) for generic numerics, [Breeze](https://github.com/scalanlp/breeze) for linear algebra — but symbolic mathematics has meant reaching outside the language, to [SymPy](https://www.sympy.org/) on Python or [Symja](https://github.com/axkr/symja_android_library) on Java. Leonardo fills that slot natively: it parses a formula into an [abstract syntax tree](https://en.wikipedia.org/wiki/Abstract_syntax_tree), differentiates and integrates it, solves it symbolically, and keeps `1/3` exactly `1/3`, with no Python runtime, no foreign binary, and no interop layer — just a dependency line. The same library runs on the [JVM](https://en.wikipedia.org/wiki/Java_virtual_machine) and, compiled by Scala.js, in a [web browser](https://en.wikipedia.org/wiki/Web_browser), with identical answers on both.

This project was loosely inspired by the Scala project [Cascala/Galileo](https://github.com/cascala/galileo), though the codebase has been completely rewritten from scratch and Leonardo is now basically unrelated to Galileo.

**[▶ Try Leonardo in your browser](https://lycogrypho.github.io/Leonardo/app/)** — explore every feature right now: the whole CAS compiled to JavaScript, with no install, no sign-up and no server. Nothing you type leaves the tab.

**[▶ Use Leonardo from your AI assistant](#the-mcp-server)** — since 3.9.0, `leonardo-mcp` lets Claude Desktop, Claude Code and any other [Model Context Protocol](https://en.wikipedia.org/wiki/Model_Context_Protocol) client hand its mathematics to Leonardo, instead of computing it in-model where [language models](https://en.wikipedia.org/wiki/Large_language_model) are unreliable. Every answer is Leonardo's own: exact, certified, or declined with the reason.

## A first look

Four independent examples from an actual session. The REPL needs no project and no build, so
you can run them yourself in the browser or with the single `cs launch` command in
[Installation](#installation) below:

```
leonardo> solve(x^2 - 4 > 0, x)        -- an inequality; the answer is a union
((x < -2.0) or (x > 2.0))

leonardo> domain(ln(x - 2), x)         -- where is this expression defined?
(x > 2.0)

leonardo> curl([[-y], [x], [0]], x, y, z)   -- a vector field is just a matrix
[[0.0], [0.0], [2.0]]

leonardo> exact on                     -- switch off floating point entirely
exact = on
leonardo> 0.1 + 0.2                    -- not 0.30000000000000004
3/10
leonardo> fib(100)                     -- exact well past what a Double can hold
354224848179261915075
```

**[▶ Try Leonardo in your browser](https://lycogrypho.github.io/Leonardo/app/)**

## Main characteristics

Full detail for every entry below is in the [feature reference](https://lycogrypho.github.io/Leonardo/features.html).

### Features

<ul>
<li>
<details>
<summary><i>Expression parsing</i></summary>

A [recursive-descent parser](https://en.wikipedia.org/wiki/Recursive_descent_parser) over `scala-parser-combinators`, with implicit multiplication (`3sin(a)`), unary minus in any operand position, multi-character names, and the constants `pi`, `e`, `eulergamma`, `goldenratio`, `i` and `inf` (the named ones kept as symbols).

</details>
</li>
<li>
<details>
<summary><i>Dual evaluation</i></summary>

Every expression evaluates to a number when its variables are bound and to a simplified expression tree when they are not.

This simple rule is the spine of the library: nothing throws when an answer is not yet available, it simply stays symbolic. In code it is an `Either`: `Right` with a value, `Left` with the most-reduced expression.

</details>
</li>
<li>
<details>
<summary><i>Numbers</i></summary>

- [Complex numbers](https://en.wikipedia.org/wiki/Complex_number) throughout: `i` is the [imaginary unit](https://en.wikipedia.org/wiki/Imaginary_unit), and a fractional power or the logarithm of a negative number is its [principal value](https://en.wikipedia.org/wiki/Principal_value) (`(-4)^0.5` is `2.0i`).
- Integers that remember their base: `0xFF`, `0b1011`, `0o17`, `tobase(n, b)` for any [radix](https://en.wikipedia.org/wiki/Radix) from 2 to 36, and [balanced ternary](https://en.wikipedia.org/wiki/Balanced_ternary); `A := 0xFF` still prints `0xFF` after a save and reload, while `A + 1` is the plain number `256.0`.
- Integer parts and the remainder, `floor`, `ceil`, `round` and `mod`, exact on exact input; `round` takes a tie mode (`away`, `even`, `up`, `down`) or truncates (`zero`), and rounds to a number of decimals (`round(0.125, 2, even)` is `0.12`).

</details>
</li>
<li>
<details>
<summary><i>Exact arithmetic</i></summary>

When `exact` is set on, literals become exact [rational numbers](https://en.wikipedia.org/wiki/Rational_number) read as written, so `0.1 + 0.2` is exactly `3/10` (not the [floating-point](https://en.wikipedia.org/wiki/Floating-point_arithmetic) `0.30000000000000004`) and `det` of the 3×3 [Hilbert matrix](https://en.wikipedia.org/wiki/Hilbert_matrix) is exactly `1/2160`.

Square roots stay exact [surds](https://en.wikipedia.org/wiki/Quadratic_irrational_number) (`√13`, typed back with `√`), so a quadratic's roots (`1 ± √13`), a 2-norm and a Cholesky factor come back exact. `pi`, `e` and the other named constants stay symbols (`sin(pi/6)` is `1/2`), and the remaining transcendentals are [arbitrary-precision](https://en.wikipedia.org/wiki/Arbitrary-precision_arithmetic) rather than `Double`, carried to a settable working precision (30 digits by default), so raising it genuinely sharpens `sin` and `exp`. Calculus, `det`/`inv`/`lu`/`solveSystem`, inequalities and domains stay in the exact tier on exact input; the iterative decompositions (`qr`, `eig`, `svd`) work in `Double`. A decimal returns to the exact tier only on request, with `rationalize`, which the REPL offers when an answer's decimals look exact; `dyadic` shows instead the exact binary value a decimal is stored as (`dyadic(0.1)` is `3602879701896397/36028797018963968`). `decimal(x, n)` writes any answer to `n` decimals (`decimal(exp(1), 50)`), and `digits(x)` is the size of an exact answer, a measure of what it costs that is the same on every machine.

`exact` is off by default, because exactness comes with a performance price and for normal use the floating-point path is enough; with it off the `Double` path is unchanged.

</details>
</li>
<li>
<details>
<summary><i>Interval arithmetic</i></summary>

`[lo, hi]` is a value of [interval arithmetic](https://en.wikipedia.org/wiki/Interval_arithmetic), with rigorous, outward-rounded bounds:

- Arithmetic, powers and the elementary functions return an interval guaranteed to contain every possible result: for example, `sin([0, pi])` finds its maximum inside the interval.
- Comparisons answer `unknown` when overlapping ranges cannot decide them, and exact endpoints stay exact.

</details>
</li>
<li>
<details>
<summary><i>Declines rather than guesses</i></summary>

An operation outside what the library can actually compute returns unevaluated instead of approximating, and at the prompt a note says why (`maclaurin(1/x, x, 3)` declines because the coefficient of order 0 is undefined at the centre).

The numeric methods are **certified**: `minimize`, `qp`, `lsqfit`, `nlp`, `nsolve`, the ODE integrator, the SVD and the definite integral check their own answer against a stated tolerance, and an answer that fails the check is a decline, never a number.

A confidently wrong answer is treated as the worst possible outcome, worse than no answer at all.

</details>
</li>
<li>
<details>
<summary><i>Units-invariant numerics</i></summary>

A numerical test is made against the size of the terms it compares, never against a fixed absolute threshold, so a verdict (a rank, a double root, a converged minimum, a certified QP) does not move when the input is written in other units. The textbook formula is replaced where it is [badly conditioned](https://en.wikipedia.org/wiki/Condition_number): QR rather than the normal equations, two-pass variance, the stable quadratic formula, `erfc` rather than `1 - erf`.

</details>
</li>
<li>
<details>
<summary><i>LaTeX output</i></summary>

With `latex` set on, every result is also rendered as typeset-ready [LaTeX](https://en.wikipedia.org/wiki/LaTeX).

The work is a precedence pass rather than a transcription: `(a+b)/(c+d)` comes out as `\frac{a + b}{c + d}` with both pairs of parentheses *gone*, and every node without a rule degrades to `\mathrm{…}`, so the emitter is plain where it is incomplete.

The printed answer is unchanged — the LaTeX version travels on a second channel, which the browser REPL typesets.

</details>
</li>
<li>
<details>
<summary><i>Clean API</i></summary>

No mutable state in the API: expressions and `Environment` are immutable and `withBinding` returns a copy, so evaluation is safe to share across threads (the only shared state is a set of bounded, thread-safe memo caches). Work and size budgets are configurable per environment.

</details>
</li>
<li>
<details>
<summary><i>Performance</i></summary>

Rounding happens only at display time, so no precision is lost mid-computation.

Free-variable sets are cached per node, and `derive`/`simplify` are [memoised](https://en.wikipedia.org/wiki/Memoization) behind bounded thread-safe caches.

Definite integrals compile the integrand to a `Double => Double` [closure](https://en.wikipedia.org/wiki/Closure_(computer_programming)) where they can, and the same compiler turns a model or a Jacobian over several variables into a closure for code that evaluates it thousands of times.

</details>
</li>
<li>
<details>
<summary><i>JVM and browser</i></summary>

The library and the REPL are cross-built with Scala.js, and the test suites run on both the JVM and Node. The [browser REPL](https://lycogrypho.github.io/Leonardo/app/) is that build: the whole CAS in one cached download, with plotting, a math editor and links that carry a session.

</details>
</li>
<li>
<details>
<summary><i>A tool for AI assistants</i></summary>

`leonardo-mcp` serves the REPL over the [Model Context Protocol](https://en.wikipedia.org/wiki/Model_Context_Protocol), so an assistant built on a [large language model](https://en.wikipedia.org/wiki/Large_language_model) delegates symbolic and exact or certified numeric work to Leonardo instead of computing in-model. More: [MCP server](https://lycogrypho.github.io/Leonardo/mcp.html).

</details>
</li>
<li>
<details>
<summary><i>Checked compatibility, executed documentation</i></summary>

A patch release promises [binary compatibility](https://en.wikipedia.org/wiki/Binary-code_compatibility), and MiMa checks it against the previous release on every build. The documentation site's examples, the lesson transcripts and the cheat sheet's *Result* column are executed when the site is built, so a changed answer fails the build until the page is updated.

</details>
</li>
</ul>

### Domains

Each domain is a package that imports `core`, the shared foundation, while `core` imports none of them; the domains are kept as independent of each other as possible.

<ul>
<li>
<details>
<summary><i>Scalar algebra and calculus</i></summary>

[Differentiation](https://en.wikipedia.org/wiki/Derivative), [limits](https://en.wikipedia.org/wiki/Limit_of_a_function) (one- and two-sided, at infinity, with the assumptions a symbolic answer made stated), finite and closed-form `sum`/`product`, definite [integration](https://en.wikipedia.org/wiki/Integral) (by the antiderivative where it is smooth on the interval, improper integrals by its limits, otherwise certified [adaptive Simpson](https://en.wikipedia.org/wiki/Adaptive_Simpson%27s_method)), and indefinite integration through a layered engine:

- a rule table of ~64 verified entries
- [integration by parts](https://en.wikipedia.org/wiki/Integration_by_parts)
- trigonometric-power reduction
- full rational [partial fractions](https://en.wikipedia.org/wiki/Partial_fraction_decomposition)
- [u-substitution](https://en.wikipedia.org/wiki/Integration_by_substitution)
- [trigonometric](https://en.wikipedia.org/wiki/Trigonometric_substitution)/hyperbolic substitution
- [Weierstrass half-angle substitution](https://en.wikipedia.org/wiki/Tangent_half-angle_substitution)
- and, when those decline, a normalised retry with the textbook substitutions.

Also the order functions: element-wise `maximum`/`minimum`, the reductions `max`/`min`, `clamp` and the smooth `softplus`, with derivatives at their kinks stated rather than guessed.

More: [Expressions](https://lycogrypho.github.io/Leonardo/expressions.html) · [Calculus](https://lycogrypho.github.io/Leonardo/calculus.html).
</details>
</li>
<li>
<details>
<summary><i>Matrices</i></summary>

[Matrix](https://en.wikipedia.org/wiki/Matrix_(mathematics)) literals of arbitrary expressions, which collapse to dense `Double` kernels once every cell is numeric (exact cells stay exact in exact mode), with all the standard operations:

- [determinant](https://en.wikipedia.org/wiki/Determinant), inverse, trace, integer powers and the [matrix exponential](https://en.wikipedia.org/wiki/Matrix_exponential) `expm`
- the shape `size`
- `dot`/`cross` products
- `norm` (1, 2, inf, Frobenius, vector p-norms)
- the decompositions [`lu`](https://en.wikipedia.org/wiki/LU_decomposition)/[`qr`](https://en.wikipedia.org/wiki/QR_decomposition), the [eigenvalues and eigenvectors](https://en.wikipedia.org/wiki/Eigenvalues_and_eigenvectors) `eigen`/`eig`, and the [Jordan form](https://en.wikipedia.org/wiki/Jordan_normal_form) `jordan` (exact, blocks included, when every eigenvalue is rational)
- the [Cholesky factor](https://en.wikipedia.org/wiki/Cholesky_decomposition) `chol`, which refuses any matrix that is not symmetric positive definite
- the [singular value decomposition](https://en.wikipedia.org/wiki/Singular_value_decomposition) `svd`, with `pinv`, `rank`, `cond` and the `nullspace`/`orth` bases
- block assembly: `hcat`, `vcat`, `blkdiag`, [`kron`](https://en.wikipedia.org/wiki/Kronecker_product), `repmat`, `submatrix`.

More: [Matrices](https://lycogrypho.github.io/Leonardo/matrix.html).
</details>
</li>
<li>
<details>
<summary><i>Equations</i></summary>

- `solve` for a scalar or a *matrix* unknown, including the [Sylvester](https://en.wikipedia.org/wiki/Sylvester_equation) and [Lyapunov](https://en.wikipedia.org/wiki/Lyapunov_equation) forms via Kronecker vectorization
- [inequalities](https://en.wikipedia.org/wiki/Inequality_(mathematics)), whose answer is a union of intervals, and absolute values against a bound
- `solveSystem` for [linear systems](https://en.wikipedia.org/wiki/System_of_linear_equations), with more equations than unknowns solved when consistent and the contradicting equation named when not.

More: [Equations](https://lycogrypho.github.io/Leonardo/equations.html).
</details>
</li>
<li>
<details>
<summary><i>Logic</i></summary>

[Boolean](https://en.wikipedia.org/wiki/Boolean_algebra), [three-valued](https://en.wikipedia.org/wiki/Three-valued_logic) Kleene, symmetric ternary and [fuzzy logic](https://en.wikipedia.org/wiki/Fuzzy_logic) share one rule table: the classical truth tables emerge as a special case of the more general ones. Also simplification, `cnf`/`dnf`, the minimal forms `mindnf`/`mincnf`, `equivalent(f, g)` over every assignment, truth tables, membership curves, hedges and defuzzification; at the prompt, a Mamdani or Sugeno fuzzy inference system written with `fis(...)` and stepped with `evalfis(...)`; in a program, the same controller, and interval type-2 controllers type-reduced by Karnik–Mendel.

More: [Logic](https://lycogrypho.github.io/Leonardo/logic.html).
</details>
</li>
<li>
<details>
<summary><i>Probability and statistics</i></summary>

- [probability distributions](https://en.wikipedia.org/wiki/Probability_distribution) as first-class values, their CDFs in closed form or by exact summation, never by numerical integration
- a linearity rule table for `expect`/`variance`
- descriptive statistics that stay exact, medians, [quantiles](https://en.wikipedia.org/wiki/Quantile) and sorting
- inference: [t-tests](https://en.wikipedia.org/wiki/Student%27s_t-test), proportion, variance and [chi-squared tests](https://en.wikipedia.org/wiki/Chi-squared_test), [ANOVA](https://en.wikipedia.org/wiki/Analysis_of_variance) and [confidence intervals](https://en.wikipedia.org/wiki/Confidence_interval)
- [regression](https://en.wikipedia.org/wiki/Linear_regression) by QR (ordinary, [ridge](https://en.wikipedia.org/wiki/Ridge_regression) and weighted) and [recursive least squares](https://en.wikipedia.org/wiki/Recursive_least_squares_filter) with forgetting
- [Bayes' theorem](https://en.wikipedia.org/wiki/Bayes%27_theorem) over a finite set of hypotheses (exact on exact input) and [conjugate posteriors](https://en.wikipedia.org/wiki/Conjugate_prior) for the Beta–Binomial, Gamma–Poisson and Normal–Normal pairs
- seeded sampling from any distribution and maximal-length [PRBS](https://en.wikipedia.org/wiki/Pseudorandom_binary_sequence) signals, reproducible across the JVM and the browser.

</details>
</li>
<li>
<details>
<summary><i>Optimization</i></summary>

- every [stationary point](https://en.wikipedia.org/wiki/Stationary_point) of a function, solved symbolically (with a [Gröbner basis](https://en.wikipedia.org/wiki/Gr%C3%B6bner_basis) where elimination gives up) and classified
- [convexity](https://en.wikipedia.org/wiki/Convex_function) proved or refuted
- [Lagrange multipliers](https://en.wikipedia.org/wiki/Lagrange_multiplier) and the [Karush–Kuhn–Tucker conditions](https://en.wikipedia.org/wiki/Karush%E2%80%93Kuhn%E2%80%93Tucker_conditions)
- a numeric `minimize` ([gradient descent](https://en.wikipedia.org/wiki/Gradient_descent), Newton, [BFGS](https://en.wikipedia.org/wiki/Broyden%E2%80%93Fletcher%E2%80%93Goldfarb%E2%80%93Shanno_algorithm), projected BFGS for bounds) that answers only with a certified point
- `qp`, a convex [quadratic-programming](https://en.wikipedia.org/wiki/Quadratic_programming) solver under linear constraints — the problem a [model-predictive controller](https://en.wikipedia.org/wiki/Model_predictive_control) solves every cycle
- `lsqfit`, [nonlinear least squares](https://en.wikipedia.org/wiki/Non-linear_least_squares) by [Levenberg–Marquardt](https://en.wikipedia.org/wiki/Levenberg%E2%80%93Marquardt_algorithm) that fits a model to data and answers only a certified, identifiable fit
- `lp`, exact [linear programming](https://en.wikipedia.org/wiki/Linear_programming) over the rationals
- `nlp`, constrained nonlinear programming by [SQP](https://en.wikipedia.org/wiki/Sequential_quadratic_programming) or an [augmented Lagrangian](https://en.wikipedia.org/wiki/Augmented_Lagrangian_method), answering a certified KKT point
- `nsolve`, a root of a square nonlinear system by [Powell's dogleg](https://en.wikipedia.org/wiki/Powell%27s_dog_leg_method) trust region, certified equation by equation against its own terms
- in the library, [Bayesian optimisation](https://en.wikipedia.org/wiki/Bayesian_optimization) over a [Gaussian-process](https://en.wikipedia.org/wiki/Gaussian_process) surrogate for an expensive black-box objective, and [ANFIS](https://en.wikipedia.org/wiki/Adaptive_neuro_fuzzy_inference_system), a first-order Sugeno fuzzy controller learnt from samples; both answers uncertified by type.

More: [Optimization](https://lycogrypho.github.io/Leonardo/optimization.html).
</details>
</li>
<li>
<details>
<summary><i>Vector calculus</i></summary>

[`grad`](https://en.wikipedia.org/wiki/Gradient), [`div`](https://en.wikipedia.org/wiki/Divergence), [`curl`](https://en.wikipedia.org/wiki/Curl_(mathematics)), [`laplacian`](https://en.wikipedia.org/wiki/Laplace_operator), [`jacobian`](https://en.wikipedia.org/wiki/Jacobian_matrix_and_determinant), [`hessian`](https://en.wikipedia.org/wiki/Hessian_matrix) over an explicit ordered coordinate tuple; the first four in Cartesian, [cylindrical](https://en.wikipedia.org/wiki/Cylindrical_coordinate_system) and both [spherical](https://en.wikipedia.org/wiki/Spherical_coordinate_system) conventions, `jacobian` and `hessian` in Cartesian coordinates. A vector field is an `n×1` matrix.

More: [Calculus](https://lycogrypho.github.io/Leonardo/calculus.html).
</details>
</li>
<li>
<details>
<summary><i>Transforms and differential equations</i></summary>

- [Laplace](https://en.wikipedia.org/wiki/Laplace_transform), [Fourier](https://en.wikipedia.org/wiki/Fourier_transform) (two-sided and causal, declining where the integral does not converge), inverse Laplace and the one-sided [z-transform](https://en.wikipedia.org/wiki/Z-transform) and its inverse over a symbolic rule table
- the [discrete Fourier transform](https://en.wikipedia.org/wiki/Discrete_Fourier_transform) and [convolution](https://en.wikipedia.org/wiki/Convolution)
- first-order [initial-value problems](https://en.wikipedia.org/wiki/Initial_value_problem) solved in closed form where possible (linear, separable) and by [Runge–Kutta](https://en.wikipedia.org/wiki/Runge%E2%80%93Kutta_methods) otherwise
- constant-coefficient linear systems solved by the matrix exponential
- time-varying or nonlinear systems solved by Runge–Kutta, certified by step doubling
- the integrator is also public as a step and a trajectory.

</details>
</li>
<li>
<details>
<summary><i>Control systems</i></summary>

Transfer functions are ordinary expressions rather than a carrier type, with:

- interconnection
- poles and zeros
- stability, and the Routh table
- step and impulse response
- Bode and Nyquist
- the root locus
- state space, with controllability and observability
- pole placement by Ackermann's formula
- linearisation of a nonlinear model at an operating point
- ARX identification of a black-box model from recorded data
- discrete-time simulation
- discretisation by seven named methods (holds, Tustin prewarped or not, impulse invariance, matched pole-zero, Euler)
- MPC prediction matrices
- the discrete Riccati equation with LQR
- the Kalman filter, with its noise covariances estimated from a record by autocovariance least squares (in a program).

More: [Control Systems](https://lycogrypho.github.io/Leonardo/control.html).
</details>
</li>
<li>
<details>
<summary><i>Series</i></summary>

- Taylor and Maclaurin
- numeric Fourier series
- Padé approximants
- Laurent series about a pole.

</details>
</li>
<li>
<details>
<summary><i>Special functions and sequences</i></summary>

- the factorial and gamma family with `erf`, `digamma` and the incomplete gamma and beta
- Fibonacci and its relatives over one shared recurrence, plus a generic `tabulate`.

- number theory: proven primality, factorisation, `gcd`, the totient, prime counting, modular inverses, the
  [Chinese remainder theorem](https://en.wikipedia.org/wiki/Chinese_remainder_theorem), continued fractions, and the
  Bernoulli, Stirling, Bell and partition numbers.

More: [Sequences](https://lycogrypho.github.io/Leonardo/sequences.html), [Number theory](https://lycogrypho.github.io/Leonardo/numbertheory.html).
</details>
</li>
<li>
<details>
<summary><i>Domain analysis</i></summary>

`domain`, `differentiable` and `singularities` report where an expression is defined, describing what the library computes rather than what is mathematically true.

</details>
</li>
</ul>


## Installation

Leonardo is published to Maven Central for **Scala 3.3 LTS** and needs **JDK 25** or later (3.8.x
and earlier run on Java 8). The library is what you almost always want:

```scala
libraryDependencies += "it.grypho" %% "leonardo" % "3.9.1"
```

The interactive REPL is a second artifact: a standalone program that drives Leonardo from the
command line. It depends on `leonardo`, so this line replaces the one above rather than
joining it:

```scala
libraryDependencies += "it.grypho" %% "leonardo-repl" % "3.9.1"
```

To simply *try* the REPL, nothing needs to be cloned, built or added to a project — with
[coursier](https://get-coursier.io/) installed, one command fetches it and starts a session:

```
cs launch it.grypho:leonardo-repl_3:3.9.1 -M it.grypho.scala.leonardo.cli.repl
```

### The MCP server

The third artifact, `leonardo-mcp`, serves the REPL to an AI assistant over the Model Context
Protocol, through standard input and output: it runs locally and opens no network connection. The
assistant gets an `evaluate` tool for any REPL line, typed `simplify`, `derive`, `integrate`,
`solve` and `limit` tools, `scala_value` for a result as Scala source, `latex` for it as LaTeX
source, and the grammar as a resource. Each connection has its own session, and every request is bounded by a timeout.

With coursier, `latest.release` always starts the newest release:

```
cs launch it.grypho:leonardo-mcp_3:latest.release -M it.grypho.scala.leonardo.mcp.leonardoMcp --java-opt --sun-misc-unsafe-memory-access=allow
```

To register it with Claude Code, put `claude mcp add leonardo --` in front of that command. Each
GitHub Release also carries a runnable `leonardo-mcp-<version>.jar`, for
`java --sun-misc-unsafe-memory-access=allow -jar leonardo-mcp-<version>.jar`. The option only
silences a JDK 25 warning about the Scala runtime. Client configuration, the tools in detail and
the limits: the [MCP page](https://lycogrypho.github.io/Leonardo/mcp.html).

### First steps in code

The REPL is a convenience; the library is the deliverable. Parse a string into an expression
tree, transform it symbolically, and evaluate it only when you choose to:

```scala
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.scalar.*
import it.grypho.scala.leonardo.parser.Parser

val f  = Parser.parse("x^3 + 2*x").get          // ((x ^ 3.0) + (2.0 * x))
val df = simplify(derive(f, _Variable("x")))    // ((3.0 * (x ^ 2.0)) + 2.0)

df.eval(new Environment(5, Map("x" -> _Number(2.0))))
// Right(14.0)      -- bound: a value

df.eval(new Environment())
// Left(((3.0 * (x ^ 2.0)) + 2.0))   -- unbound: the reduced expression, not an error

integrate(Parser.parse("sin(x)^2").get, _Variable("x"))
// (((-1.0 * (sin(x) * cos(x))) / 2.0) + (0.5 * x))
```

That `Either` is the whole design: `Right` when every variable is bound, `Left` carrying the
most-reduced form when they are not. Nothing throws because an answer is not yet available.

See [Getting Started](https://lycogrypho.github.io/Leonardo/getting-started.html) for the
import conventions and a fuller tour.

## Documentation

📖 **[Documentation site](https://lycogrypho.github.io/Leonardo/)** — guides with executed examples, two series of lessons, and the full Scaladoc API reference:

- [Getting Started](https://lycogrypho.github.io/Leonardo/getting-started.html)
- [Features](https://lycogrypho.github.io/Leonardo/features.html)
- [Cheat Sheet](https://lycogrypho.github.io/Leonardo/cheatsheet.html)
- [REPL Guide](https://lycogrypho.github.io/Leonardo/repl.html)
- The domain pages: [Expressions](https://lycogrypho.github.io/Leonardo/expressions.html), [Calculus](https://lycogrypho.github.io/Leonardo/calculus.html), [Matrices](https://lycogrypho.github.io/Leonardo/matrix.html), [Equations](https://lycogrypho.github.io/Leonardo/equations.html), [Logic](https://lycogrypho.github.io/Leonardo/logic.html), [Sequences](https://lycogrypho.github.io/Leonardo/sequences.html), [Number theory](https://lycogrypho.github.io/Leonardo/numbertheory.html), [Control Systems](https://lycogrypho.github.io/Leonardo/control.html), [Optimization](https://lycogrypho.github.io/Leonardo/optimization.html)
- Lessons [at the prompt](https://lycogrypho.github.io/Leonardo/lessons/repl.html) and [in your program](https://lycogrypho.github.io/Leonardo/lessons/library.html)
- [Architecture](https://lycogrypho.github.io/Leonardo/architecture.html)
- [Developer Guide](https://lycogrypho.github.io/Leonardo/developer.html)
- [Scaladoc API](https://lycogrypho.github.io/Leonardo/api/index.html)

## Interactive REPL

The same command language runs in three places: the
[browser app](https://lycogrypho.github.io/Leonardo/app/), which adds plotting (`plot`, `points`,
`bode`, `nyquist`, `rlocus`, `hist`, and figures drawn with `curve`, `arrows` and `polygon`) and a
math editor; the `cs launch` line above; and, from a
clone, the `sbt repl` alias.

```
leonardo> x := 3.001           -- bind a value (constant right-hand side)
leonardo> f := sin(x) + x      -- define a function (free variables ⇒ definition)
leonardo> f                    -- evaluate against current bindings
3.14113
leonardo> derive(f, x)         -- differentiation works through definitions
0.00987
leonardo> 10 * x = 2 * x + 1   -- bare "=" is an equation: true/false once bound
false
leonardo> 10 * x == 2 * x + 1  -- "==" is an equality check: same eval, not solvable
false
leonardo> h := x^2 = 4         -- bind a named equation
leonardo> solve(h, x)           -- pass a named equation to solve
[[x = -2.0, x = 2.0]]
leonardo> solve(10 * x = 2 * x + 1, x)  -- inline equation still works
x = 0.125
leonardo> limit(sin(x)/x, x, 0) -- L'Hôpital: 1.0
leonardo> limit(1/x, x, 0, +)  -- one-sided: inf
leonardo> limit(atan(x), x, inf) -- limit at ∞: π/2
leonardo> laplace(sin(2*t), t, s) -- Laplace transform: 2/(s² + 4)
leonardo> fourier(exp(-abs(t)), t, w) -- Fourier transform: 2/(1 + w²)
leonardo> invlaplace(2/(s^2+4), s, t) -- inverse Laplace: sin(2*t)
leonardo> ode(y, y, t, 0, 1, 1)   -- solve y'=y, y(0)=1 at t=1: 2.71828 (e)
leonardo> simplify x + 0       -- structural simplification (ignores bindings)
x
leonardo> C := A * B           -- with A, B matrices: simplify C executes the
leonardo> simplify C           -- multiplication and simplifies each element
leonardo> g := consolidate(f + f)  -- freeze the simplified+evaluated result (not late-bound)
leonardo> precision 8          -- set decimal precision
leonardo> env                  -- list precision, bindings, definitions
leonardo> :save session.txt    -- write current state to a replayable script
leonardo> :load session.txt    -- replay a session script
leonardo> quit
```

Three rules are worth knowing before the first session:

- **`:=` assigns, and bare `=` is always an equation**, so `x = 2*x + 1` is a relation to
  evaluate, never a binding.
- **A right-hand side with free variables is a late-bound definition**: redefining `f` changes
  every `g` defined in terms of it. `consolidate(expr)` freezes a result instead.
- **`:save` writes the session** (precision, bindings, definitions) as a script that `:load`
  replays; in the browser both use the browser's own storage.

The [REPL Guide](https://lycogrypho.github.io/Leonardo/repl.html) covers every command, the
display settings (`pretty`, `latex`, `colors`), line editing and history in the terminal, and
differentiating with respect to a definition.

## Planned Features

Candidate domains under consideration. They are placeholders rather than commitments,
listed roughly by effort-to-value:

- **Number theory** — primes, `primepi`, continued fractions, modular arithmetic and the
  classical integer functions; the cheapest of the open domains and already half-specified.
- **Queueing theory** — the half of operational research still open; its other half, exact
  linear programming (`lp`), has shipped, and general MILP solving stays outside the library.
- **Quaternions** — a seventh sibling of `_Number` on the established value pattern, with
  non-commutative multiplication as the design risk to be handled deliberately.
- **Tensor algebra** — generalising the matrix domain to N dimensions, with contraction and
  Einstein summation.


## Licence

Leonardo is licensed under the **[Apache License, Version 2.0](LICENSE)**.

```
Copyright 2023-2026 Cosimo Attanasi

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0
```

You may use, modify and redistribute Leonardo — including in closed-source and commercial
work — provided you keep the licence and copyright notices and state what you changed. The
licence also grants an express patent licence from every contributor. See [`NOTICE`](NOTICE)
for the attribution notice you must carry when redistributing, and for the third-party
dependency inventory (all permissive: Apache-2.0, BSD and MIT).

Leonardo was released under GPL-3 until 2026-09-06; the relicence was made by the sole
copyright holder to let the library be used from projects under any licence.

## Credits

Leonardo's logo and banner were created with Inkscape from the following elements:

- **Rotunda Pommerania font** by Peter Wiegel — free for commercial use (available at 1001fonts.com)
- **Fibonacci's portrait** — vectorized from "I benefattori dell'umanità" (vol. VI, Firenze: Ducci, 1850), sourced from Wikimedia Commons and used under Creative Commons license
