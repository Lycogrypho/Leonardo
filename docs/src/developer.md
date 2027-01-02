---
title: Developer Guide
nav_order: 16
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Leonardo Developer Guide
<div style="clear:both"></div>

This guide is a complete onboarding reference for developers new to the Leonardo codebase.
It covers architectural decisions, recurring programming patterns, algorithm references, code
conventions, the platform traps, the build and release steps, and a step-by-step recipe for
adding new features.

---

## Table of contents

 1. [Project overview](#project-overview)
 2. [Package layering](#package-layering)
 3. [Core abstractions](#core-abstractions)
 4. [Dual evaluation model](#dual-evaluation-model)
 5. [Generic traversal: children / rebuild](#generic-traversal-children--rebuild)
 6. [Marker traits](#marker-traits)
 7. [Environment and precision](#environment-and-precision)
 8. [Recurring design patterns](#recurring-design-patterns)
 9. [Algorithm modules](#algorithm-modules)
10. [Memoisation](#memoisation)
11. [The parser](#the-parser)
12. [The REPL and Session](#the-repl-and-session)
13. [Algorithm references](#algorithm-references)
14. [Code conventions](#code-conventions)
15. [How to add a new AST node](#how-to-add-a-new-ast-node)
16. [How to add a new integration rule](#how-to-add-a-new-integration-rule)
17. [How to add a new domain package](#how-to-add-a-new-domain-package)
18. [Test conventions](#test-conventions)
19. [Build system](#build-system)
20. [Releasing](#releasing)

---

## Project overview

Leonardo is a [Scala 3](https://en.wikipedia.org/wiki/Scala_(programming_language))
[computer algebra system](https://en.wikipedia.org/wiki/Computer_algebra_system).  It parses a
string into an [abstract syntax tree](https://en.wikipedia.org/wiki/Abstract_syntax_tree) (AST),
then either evaluates the tree (when all variables are bound) or returns a simplified symbolic
expression.  The library covers scalar algebra and calculus, series and limits, matrix algebra,
equation and inequality solving, integral transforms (Laplace, Fourier, z-transform, the DFT),
ODEs and ODE systems, logic (boolean through fuzzy), probability and statistics, domain analysis,
vector calculus, optimization, control systems, sequences, [interval
arithmetic](https://en.wikipedia.org/wiki/Interval_arithmetic), and an opt-in exact tier over the
rationals and quadratic surds.

Three artifacts publish: `it.grypho:leonardo` (the library, sources in `core/`),
`it.grypho:leonardo-repl` (the `cli` package, sources in `repl/`, the only module with JLine)
and `it.grypho:leonardo-mcp` (the [Model Context
Protocol](https://en.wikipedia.org/wiki/Model_Context_Protocol) server, sources in `mcp/`, JVM
only; it publishes since 3.9.0).  The library and the REPL cross-build for the
[JVM](https://en.wikipedia.org/wiki/Java_virtual_machine) and Scala.js; the `web`, `docs` and
`tools` projects publish nothing.

Read the [architecture page](architecture.md) for the high-level layering diagram and the
[expressions page](expressions.md) for user-facing usage examples.

---

## Package layering

Dependencies point **inward** toward `core`; no inner package imports an outer one.

```
core           _Expression, _Value, Environment, _Number, _Bool, _MatrixValue, …
  ↑
scalar         Sum, Product, Ratio, Power, functions, Derive, Integrate, Simplify, …
  ↑
── the domain packages, each importing core + scalar (some also one another, one-way): ──
matrix         _Matrix, MatSum, MatProduct, decompositions, expm, chol, svd, norm, blocks
equation       _Equation, _Comparison, _Solve, SolveSystem     (also imports matrix, logic)
transform      Laplace, Fourier, inverse Laplace, z-transform, dft, conv  (also imports matrix)
ode            _ODE, SolveODE, SolveODESymbolic
logic          connectives, Kleene/fuzzy rule table, CNF/DNF, minimal forms, defuzzification
probability    distributions, moments by linearity, Bayes  (also imports equation, logic)
statistics     descriptive stats, regression, inference        (also imports matrix, probability)
domain         rendering of the domain analysis into relations (also imports matrix, equation,
                                                                 logic)
vector         grad/div/curl/laplacian/jacobian/hessian        (also imports matrix)
numbertheory   gcd, primes, factorisation, crt, cfrac, bell    (also imports matrix)
optimize       stationary points, convexity, qp, lsqfit, nlp,  (also imports matrix, equation,
               nsolve, lp                                        vector, logic)
control        transfer functions, state space, MPC, ARX, LQR   (also imports matrix, transform,
                                                                 vector, statistics, optimize;
                                                                 a leaf)
  ↑
parser         Parser — string → AST; imports every domain
latex          ToLatex — AST → LaTeX source; display only     (also imports transform, matrix)
  ↑
cli            Session, the REPL; the leonardo-repl module      imported only by mcp
  ↑
mcp            the MCP server; the leonardo-mcp module          nothing imports it
```

**`latex` sits beside `parser` for the same reason `parser` is there.**  A renderer that has
to match on `scalar.Sin` and `matrix._Matrix` cannot live in `core`, which imports no domain.
So a domain-aware renderer is *above* every package, as `parser` is, or *distributed across*
the nodes, as `toString` is — there is no third place, and a `toLatex` extension in `core`
beside `toExpression` is therefore impossible however obvious it sounds.

Every cross-domain arrow is one-way (`equation` imports `logic`, never the reverse;
`statistics` imports `probability`, never the reverse; `optimize` never imports `control`).
The library is **one sbt module**, so the compiler does not enforce this — a cycle between two
packages of `core/` compiles — and the arrows are kept by review and by the layering diagram.
There is exactly one exception, recorded rather than imitated: `scalar`'s `tabulate` builds its
row as a `matrix._Matrix` while `matrix` imports `scalar`.  Only the module boundaries are
enforced by sbt: `core/` cannot see `cli`, so a test that needs a `Session` lives in `repl/`.

When a lower layer needs a higher one, the answer is never a new import.  Either the
capability is **injected** (pattern 5 below), or the lower layer computes a **neutral result**
that the higher one renders: the domain analysis in `scalar` returns a `DomainSet`, and the
`domain` package turns it into `_Comparison`/`and`/`or` nodes, because a relation node lives in
`equation`, which `scalar` cannot import.

---

## Core abstractions

Every node in the expression tree is a Scala `case class` (or `case object`) that extends
`_Expression`.  The naming convention is that AST-node files and types are prefixed with `_`
(`_Expression.scala`, `_Operation.scala`, …); unprefixed files are algorithm modules
(`Derive.scala`, `Simplify.scala`, …).

### `_Expression`

```scala
trait _Expression:
  def eval(env: Environment): Either[_Expression, _Value]
  def children: List[_Expression]
  def rebuild(newChildren: List[_Expression]): _Expression
  lazy val freeVars: Set[String] = children.flatMap(_.freeVars).toSet
```

`_Expression` is the root.  Every node must implement all three methods.

### `_Value`

```scala
trait _Value extends _Expression
```

Concrete, fully-reduced results: `_Number(d)`, `_Complex(re, im)`, `_MatrixValue(…)`,
`_Bool(b)`, and the richer siblings `_Truth`, `_Rational`, `_Surd`, `_Based`, `_Interval` and
the distributions.  A free variable like `_Variable("x")` is **not** a `_Value`; it is a
symbolic atom.  Nor is a named constant: `_Constant` (`pi`, `e`, `eulergamma`, `goldenratio`)
is an expression that evaluates to its `Double` outside exact mode and stays a symbol inside
it, so `pi/2` keeps its exact meaning.

`_Expression` is **not sealed** — nodes live in twelve packages — so a package may define a
node private to itself (the REPL's display-only `Rendered`, below) without adding published
surface.

---

## Dual evaluation model

`eval` has two outcomes:

| Return | Meaning |
|---|---|
| `Right(v: _Value)` | All variables were bound; the node collapsed to a concrete value |
| `Left(e: _Expression)` | Some variable is still free; `e` is the most-reduced symbolic form |

Implementation skeleton:

```scala
override def eval(env: Environment): Either[_Expression, _Value] =
  val ra = a.eval(env)
  val rb = b.eval(env)
  (ra, rb) match
    case (Right(_Number(x)), Right(_Number(y))) => Right(_Number(x + y))  // numeric path
    case _                                      => Left(Sum(ra.toExpression, rb.toExpression))
```

The `toExpression` extension (defined in `core._Expression`) collapses `Either[_Expression, _Value]`
back to `_Expression` when rebuilding symbolic nodes from partially-reduced operands.

**Fixpoint convention.** Functional nodes (`_Integral`, `_Derivative`, `_Limit`, `_Laplace`,
`_ODE`, …) stay symbolic by returning `Left(this)` when no rule fires.  They check for the
fixpoint *before* recursing, so returning the same node guarantees termination.

---

## Generic traversal: children / rebuild

`children` lists the sub-expressions that algorithms recurse into.  `rebuild` reconstructs
the same node shape with replacement children.  Together they enable generic traversal
without matching every case in every algorithm:

```scala
// Substitute every variable in any node type:
case class Substitute(definitions: Map[String, _Expression]) extends (_Expression => _Expression):
  def apply(e: _Expression): _Expression =
    val substituted = e.rebuild(e.children.map(this))
    substituted match
      case _Variable(name) => definitions.getOrElse(name, substituted)
      case other           => other
```

**Binder variables** (the differentiation variable in `_Derivative`, the integration variable
in `_Integral`, etc.) are intentionally **excluded** from `children` so `Substitute` and
`Analysis.dependsOn` do not recurse into them.  `rebuild` carries binder positions through
unchanged, as the extra first argument by convention.

### Rebuilding to RENDER (issue F_0035)

The pair also solves a problem that looks like it needs a printer. `toString` is an override on
~125 node types, so a node **cannot be printed** with its children replaced by strings — which
is why the REPL's display settings (session precision, `pretty`) once reached only results that
were a single value or a bare matrix, and any composite silently fell back to `toString` and
its fixed `DefaultPrecision`.

The answer is not to print differently but to **rebuild first**: replace each leaf whose printed
form depends on the setting with a display-only node carrying the wanted text, then `toString`
the rebuilt tree. Every composite's own printed form is reused, so none is defined twice.

```scala
// cli.Session, simplified
private case class Rendered(text: String) extends _Expression:
  def eval(env: Environment)                               = Left(this)
  def children: List[_Expression]                          = Nil
  def rebuild(newChildren: List[_Expression]): _Expression = this
  override def toString: String                            = text

def substituted(e: _Expression): _Expression = leafText(e) match
  case Some(text) => Rendered(text)
  case None       => e.rebuild(e.children.map(substituted))
```

Two properties make this cheap, and both are worth knowing before reaching for the pattern
again. `_Expression` is **not sealed**, so such a node is private to the package that needs it
and adds nothing to the published API. And `rebuild` is total — every implementation in the
codebase constructs from `List[_Expression]` directly, with no cast and no index beyond the
list it is handed — so substituting a foreign node type is safe.

---

## Marker traits

### `_ElementWise`

Tagging a node with `_ElementWise` tells algorithm passes (derive, simplify, expand,
integrate) that they may legally distribute over `children` and `rebuild` the same shape.
Only mathematically linear containers qualify — `_Equation` is linear (`d/dx (lhs = rhs)` =
`d/dx(lhs) = d/dx(rhs)`); `Product` is not (it requires the product rule).

The members today are the matrix literal `_Matrix`, `MatSum`, `Transpose`, `_Equation` and
`_EqualityCheck`.  **`_Comparison` is deliberately not one**: distributing `2 * (x < 1)` is
valid only for a positive multiplier, and a negative one flips the relation.

### `_MatrixShaped`

Narrower than `_ElementWise`, on purpose: only the symbolic matrix literal mixes it in.
Exposes `rows` and `cols`, its `children` being the cells in row-major order.  This lets
`scalar._Function` distribute `exp(A)`, `sin(A)`, … over a symbolic matrix argument, and
`latex` render one, without importing the `matrix` package.

### `_MatrixProductShaped`, `_MatrixSumShaped`

Shape traits exposing `left`/`right`, mixed into `matrix.MatProduct` and `MatSum` so that `ode`
recognises a literal system `A·y + b` without importing `matrix`.  A trait was chosen over a
registered recogniser, which would have been the library's first global mutable registry and
would fail silently when not installed.

### `NamedFunction` (in `scalar`)

Carries a function node's `name` and one inherited `toString`, `name(child, child, …)`.  The
name is stated per node, never derived: `Exp` prints `exp`, `Gamma` prints `Gamma`, `Tg` prints
`tan`, so no rule on the class name is right for all three.

### Design rule

Marker traits live in `core` so all domain packages can opt in without circular imports.
**To give a published hierarchy a new obligation, add a trait and mix it in — never an
abstract member on the base class**: an abstract member obliges every external subclass to
supply it, which is a [binary](https://en.wikipedia.org/wiki/Binary-code_compatibility) break
MiMa reports, and an abstract `val` is no escape, since it compiles to the same abstract
accessor.

---

## Environment and precision

`Environment` is an immutable map from variable names to `_Value`s plus a `precision` field.

```scala
val env = new Environment()                       // empty, DefaultPrecision = 5
val env2 = env.withBinding("x", _Number(3.14))   // scoped copy — original unchanged
```

`eval` always accepts an `Environment`; it does not modify global state.  Passing
`withBinding` into recursive `eval` calls is how binder variables are scoped during
`_DefIntegral`, `_ODE`, etc.

`Environment` carries seven fields — `precision`, the variable bindings, `symmetricLogic`,
`semantics`, `workingPrecision` (the digits an irrational is approximated to in exact
mode, a different quantity from the display precision), `limits` (the work and size
budgets, pattern 6) and `exactMode` (the session's exact mode, so a pass working on letters
alone builds exact constants) — all but the first two added as *defaulted* parameters so
existing call sites keep compiling (see [Recurring design patterns](#recurring-design-patterns),
pattern 4).  The last two also kept the published five- and six-argument constructors as
auxiliary ones: a new parameter on a published constructor removes the old signature, a binary
break MiMa reports.

`Environment.DefaultPrecision = 5` is the single source of truth for rounding, and one
point is easy to get wrong: **rounding is a display concern only**.  `_Number.eval` is
`Right(this)` and never rounds — the only `_Number.round` call sites are in `toString`
and `display(p)`, and the same holds for `_Complex` and `_Truth`.  A computation
therefore carries full `Double` precision from end to end; `precision` decides only how a
result is *shown*.

Where `precision` changes **semantics** is in tolerances and accuracy requests, never in
rounding a computed value:

- the equality tolerance in `equation.compareSides` (`0.5 · 10⁻ᵖ`), which is what makes
  `sin(pi) = 0` evaluate to `true` despite the floating-point residue;
- the numeric definite integral, certified to `10⁻⁽ᵖ⁺⁵⁾` of `∫|f|`, and the scalar ODE
  step count, scaled by `precision / DefaultPrecision`;
- the certificates of the numeric solvers (`minimize`, `qp`, `nlp`, `lsqfit`, `nsolve`), each
  checked against `0.5 · 10⁻ᵖ` of the problem's own magnitudes.

So raising `precision` can make a numeric answer more accurate or make a solver decline; it
never truncates a value already computed.

A related trap: `_Number.toString` is fixed at `DefaultPrecision` and ignores the session
setting, so anything rendered through it — rather than through `Session.formatExpression`
or `truthCell` — will print at 5 decimals however the session is configured.

---

## Recurring design patterns

These eight patterns recur across the domains.  Recognising them is usually enough to
predict how a new feature should be built, and most review comments on this codebase come
down to one of them.

### 1. Sibling value types with a collapsing factory

When a richer numeric domain is added, it becomes a **sibling** of the simpler one rather
than replacing it, and its companion carries a smart `of` factory that **collapses back to
the simpler type whenever nothing is lost**:

```scala
_Complex.of(3.0, 0.0)   // _Number(3.0)   — a zero imaginary part is just a real
_Truth.of(1.0)          // _Bool(true)    — a crisp degree is just a boolean
_Truth.of(0.3)          // _Truth(0.3)    — genuinely graded, so it stays
```

The payoff is that **every `case _Number(x)` and `case _Bool(b)` already written keeps
firing**.  Adding complex numbers did not invalidate the real fast path, and adding fuzzy
degrees did not invalidate the boolean one.  The constructors are `private`, so `of` is the
only route in and the invariant cannot be broken from outside.

Do this rather than widening the existing type in place — the latter is a rewrite of every
pattern match in the library.  Worked examples: `core/_Complex.scala` and `core/_Truth.scala`.

### 2. Widening readers

The dual of pattern 1.  Where a factory narrows on the way *out*, a reader **widens on the
way in**, so one rule table serves every value in the tower:

```scala
asTruth(_Bool(true))   // Some(1.0)
asTruth(_Truth(0.3))   // Some(0.3)
asTruth(_Number(2))    // None  -> the node stays symbolic
```

This is the `Int` → `Double` analogy: you do not write `+` twice, you widen the `Int`.
Because of it the boolean, Kleene and fuzzy logics share *literally* one implementation of
`And` — the boolean truth table is not a special case in the code, it is a special case of
the arithmetic.

### 3. Domain errors stay symbolic — the "Asin convention"

A function that cannot produce a correct concrete answer returns `Left` (stays symbolic)
rather than guessing, throwing, or propagating a non-finite value:

| Situation | Result |
|---|---|
| `ln(0)`, `x/0` | stays symbolic — not `-Infinity`, not `NaN` |
| `fact(171)` | stays symbolic — `171!` overflows a `Double` |
| `Gamma(0)` | stays symbolic — a pole |
| `asin` of a complex argument | stays symbolic — outside the implemented domain |
| `trimf` with out-of-order feet | stays symbolic — not a curve |

Numeric kernels signal this by returning `Option[Double]`; the node maps `None` to
`Left(this)`.  A symbolic result is a *useful* answer — the user can see what did not
reduce — whereas an infinity silently poisons everything downstream.

### 4. Defaulted `Environment` fields for behaviour toggles

New evaluation modes are added as **defaulted** fields on `Environment`, never as new node
types or forked packages:

```scala
class Environment(val precision:        Int                 = Environment.DefaultPrecision,
                  private val variables: Map[String, _Value] = Map(),
                  val symmetricLogic:   Boolean             = false,
                  val semantics:        LogicSemantics      = LogicSemantics.MinMax,
                  val workingPrecision: Int                 = Environment.DefaultWorkingPrecision,
                  val limits:           Limits              = Limits.Default,
                  val exactMode:        Boolean             = false)
```

Defaulting keeps roughly 500 existing positional call sites compiling untouched, and the
default path stays byte-identical, which makes "the whole existing suite still passes" a
meaningful check rather than a coincidence.  `withBinding` must thread **every** field
through, or a mode silently evaporates inside a scoped evaluation.

Put a knob here — not in `cli` — when a *bound variable* has to participate.  A
parse-time-only encoding would convert literals but not `a` after `a := 0`.

### 5. Injected passes to preserve layering

`logic` may not import `scalar`, yet `simplifyLogic` must simplify scalar sub-expressions
nested inside connectives.  Rather than weaken the layering, the pass is **injected**:

```scala
simplifyLogic(e, simplifyLeaf = scalar.simplifyFully)   // the REPL supplies it
simplifyLogic(e)                                        // default: identity
```

The caller that already depends on both packages (`cli`) supplies the missing capability.
Reach for this whenever a lower layer needs a higher one's behaviour.

### 6. Give-up guards and hard caps

Every algorithm that can blow up carries an explicit bound, and exceeding it returns the
input **unchanged** rather than a wrong or enormous answer:

| Guard | Where | Bound |
|---|---|---|
| `MaxTaylorOrder` | `Series.scala` | 20 |
| power expansion | `Expand.scala` | 20 |
| `MaxNormalFormClauses` | `NormalForm.scala` | 1024 (checked *before* materialising) |
| `MaxTruthTableVars` / `MaxKleeneTableVars` | `TruthTable.scala` | 16 / 10 |
| `MaxSymbolicDim` | `_MatrixOperation.scala` | 6 |
| `MaxDepth` | `Parser.scala` | 200 (the shallowest platform, Node, decides) |

**A work or size budget is a `core.Limit`, read through `env.limits`** (F_0124). The defaults
are the values above, measured for the browser REPL where a frozen tab cannot be interrupted,
and a library caller with time to spare raises one without a rebuild:

```scala
val generous = new Environment().withLimit(Limit.MaxQpVariables, 2000)
qpSolve(h, f, ineq, eq, lb, ub, Set.empty, generous)
```

The published constant (`optimize.MaxQpVariables`) stays as the default, defined as
`Limit.MaxQpVariables.default`, so there is one definition. **Only budgets are limits, never
tolerances**: raising a budget only lets a slow case finish, and every answer is still
certified; the one tolerance a caller sets, the certificate's, comes from `precision`. The
REPL and the browser keep the defaults. **Add a new cap as a `Limit`**, never as a fresh
hard-coded `Max…`. Every package reads its budgets this way (65 cases of `enum Limit` in
`core/Limits.scala` today; a new one is appended, so no ordinal moves). Where a public function has no
`Environment` it gains an overload taking `Limits` (`expand(e, limits)`, `taylorSeries(…,
limits)`, `dlsim(…, limits)`), never a defaulted parameter. A few caps stay fixed by design,
each with its reason beside it: `collect`'s power cap and `MaxRationalDegree`, the integrator's
search parameters, the transform tables' power caps, `MaxRewriteSteps`. The maintainer's design
notes keep the inventory.

**A budget is checked against the work the operation actually does**, which is rarely its
output size.  `conv` once checked only its `n + m − 1` output cells while its products are
`n·m`; an exact fraction's cost is its gcd reduction, not its size (two 2¹⁸-bit integers
multiply in 0.15 s on Node where two fractions of that size take 64 s), so exact arithmetic is
held to an estimate of the unreduced result each operation builds; a kernel over the
rationals is held *cumulatively* (`core.ExactBudget`), since each of its steps can be within a
per-operation budget while the whole run is not.

Alongside the size caps sit **content** guards, which abort when a sub-result is not good
enough to build on: `hasDerivative` in `Series.scala` refuses to emit a Taylor polynomial
whose coefficients still contain an unevaluated `_Derivative`, exactly as `hasIntegral` in
`SolveODESymbolic.scala` refuses a solution containing an unevaluated `_Integral`.  A
partial answer that *looks* complete is worse than an honest symbolic one.

### 7. Binders versus free variables

Most `_Functional` nodes take a variable that is a **binder** — it is excluded from
`children` so `substitute` cannot rewrite it, and it does not appear in the result:
`derive(e, x)`, `integral(e, x)`, `defuzz(e, v, lo, hi)`.

`_Taylor` is the deliberate exception, and it is worth understanding before adding another
series node.  Its variable is the *expansion* variable: it appears **free in the result**,
which is a polynomial in `(v − point)` — the role `_Laplace`'s output variable plays.  It
is still kept out of `children` and carried through `rebuild`, because `substitute` must
not rewrite the variable an expansion is taken in.  So the two questions are independent:

- *in `children`?* — can `substitute` and friends rewrite it?
- *free in the result?* — does it survive into the output?

### 8. Protecting the variable namespace

Grammar keywords are reserved, which permanently removes them as variable names.  For
`sin` or `defuzz` that is free; for a name mathematicians actually bind it is not.

`gamma` and `beta` are among the most common variable names in physics and statistics, and
`ParserTest` documents `alpha + beta` parsing as two variables.  So the functions are
spelled **`Gamma(z)` and `Beta(x, y)`** — capitalised, and reserved in that form only.  The
grammar is case-sensitive, so the lowercase names stay available.  `lgamma` needs no such
treatment: nobody binds it.

Weigh this whenever a new keyword is added.  Names that merely *start* with a reserved word
(`gamma1`, `betaX`, `sina`) are always still legal.

**Reserve a word when a production needs it, never in anticipation of one.**  The control
domain once reserved `routh` alongside its four real keywords, but `routhTable` was then a
library function with no grammar production — so the word was taxed from every user and bought
nothing, and the reservation was released.  When the table did reach the prompt (F_0139) it came
under its Scala name, `routhTable(G, s)`: `routh` had shipped as a free name by then, and
reclaiming a released word breaks every saved script that uses it.  The asymmetry is what makes this worth getting
right at the time: a reservation that has not yet appeared in a published release can be
dropped for free, while reclaiming a name users have bound breaks their saved scripts.  If a
production is merely *planned*, leave the name alone until it exists.

**The same problem runs the other way when an algorithm invents a name of its own.**  The
Laplace-to-Fourier substitution needs a frequency variable, u-substitution needs a `u`, and
zero-order-hold discretisation needs both a time variable and a sample index.  Writing any of
them as a literal `_Variable("__t")` makes the tier unsafe for an input that happens to carry
a parameter of that name: it is substituted along with the invented one, and a constant gain
quietly becomes time-varying.  Use `scalar.freshVar(reserved, prefix)`, passing the input's
own `freeVars` as `reserved` — the pigeonhole argument in its doc guarantees the search
succeeds.

Parsed input cannot collide, since the variable regex is alphanumeric and cannot produce a
leading underscore.  **That is not a reason to skip it**, for two reasons the ZOH case
illustrates.  The library API is public, so an expression built programmatically
can hold any name at all.  And the argument for *why* a particular collision cannot happen
usually turns out to rest on some **other** tier's current limitation — there, the
inverse-Laplace tier's numeric-coefficient requirement, which its own documentation calls a
boundary rather than a law.  Safety that depends on a neighbour's incompleteness lapses
silently the day the neighbour improves.  Generating the name costs a line and removes the
coupling; where that reasoning is load-bearing, pin the assumption with a test that fails
when it stops holding.

---

## Algorithm modules

All algorithm modules in `scalar/` are package-level functions (Scala 3 top-level `def`).
They do not form a class or object hierarchy — they are imported where needed:

| File | Entry points |
|---|---|
| `Derive.scala` | `derive(e, v)`, `deriveN(e, v, n)`, `derive(e, v1, v2, ...)` |
| `Integrate.scala` | `integrate(e, v)` (dispatcher; tiers in `IntegrateParts`, `IntegrateRational`, `IntegrateExactRational`, `IntegrateSubstitution`, `IntegrateNormalize`) |
| `Simplify.scala`, `SimplifyAlgebra.scala` | `simplify(e)`, `simplifyFully(e)`; like terms and common factors for the REPL's `simplify` |
| `Series.scala`, `PowerSeries.scala` | `taylorSeries`, `maclaurinSeries`, `fourierSeries`, `padeApproximant`, Laurent series |
| `Limit.scala`, `LimitAlgebra.scala` | the limit tiers, and the algebra of extended values they fall back on |
| `Domain.scala`, `Singularity.scala`, `Sign.scala` | where an expression is defined and differentiable, its poles, the sign of an expression |
| `Polynomial.scala`, `Factored.scala`, `ExactRealRoots.scala` | polynomial arithmetic and square-free factorisation; real roots read from the written factors; exact roots by [Sturm sequences](https://en.wikipedia.org/wiki/Sturm%27s_theorem) |
| `Rounding.scala`, `Staircase.scala` | `floor`/`ceil`/`round`/`mod`, and the definite integral of a staircase by its pieces |
| `Sequences.scala`, `ClosedSums.scala`, `MinMax.scala` | sequence kernels; `sum` in closed form ([Faulhaber](https://en.wikipedia.org/wiki/Faulhaber%27s_formula), geometric); the order functions |
| `Rewrite.scala`, `IntegralRules.scala` | the pattern unifier and the data-driven table of integrals |
| `Expand.scala` | `expand(e)` — over a term map, like terms folded; bounded by `MaxExpandWork` and `core.MaxExpressionDepth` |
| `Normalize.scala` | `collect(e, v)`, `normalize(e, v)` |
| `Analysis.scala` | `dependsOn(e, v)` |
| `Substitute.scala` | `substitute(e, definitions)` |
| `Compile.scala` | `compile(e, v, env)`, `compile(e, vars, env)`, `compileMatrix(m, vars, env)`; `evaluatorOf(cells, vars, env)`, internal, whose values are `eval`'s own at every point |
| `Sample.scala` | `sample(e, v, lo, hi, n, env)` |
| `Limit.scala` | `evalLimit(e, v, point, dir, env)` |

`Syntax.scala` wraps all of these as extension methods on `_Expression` so callers can write
`e.derive(v)` instead of `derive(e, v)`.  Import with `import scalar.Syntax.*`.

---

## Memoisation

`derive` and `simplify` are memoised via `Memo[K, V]` — a bounded `ConcurrentHashMap`
with clear-on-overflow eviction.

```scala
private val deriveMemo = new Memo[(_Expression, String, Boolean), _Expression](10000)
```

The `Boolean` is the numeric tier: one subterm differentiates to different constants inside an
exact and an inexact expression, so the tier is part of the key (`simplify`'s memo is keyed
the same way).  Memoisation is semantically transparent because:
- Both functions are **pure** in their arguments, the tier included.
- `_Expression` nodes are [immutable](https://en.wikipedia.org/wiki/Immutable_object) `case class`
  instances — structural equality and hashCode are correct by default.
- Results depend on no bindings: the algorithms take no `Environment`, only the tier decided
  from one.

**A key's hash is kept on the node** for the four operations (`KeptHash` in `_Operation.scala`): the
synthesized `hashCode` walks the whole subtree, so looking up every node of a sum of `n` terms cost
`n²`.  The value is the synthesized one.  The other nodes still hash afresh, down to the nearest
operation; a field on `_Expression` itself would serve them too, but the trait is published, and a
field there breaks binary compatibility.  `equals` still walks both trees, on a hit between two
distinct ones.  The cache is `private[leonardo]`, invisible to library callers.

---

## The parser

`parser/Parser.scala` extends `JavaTokenParsers` (scala-parser-combinators, a
[parser combinator](https://en.wikipedia.org/wiki/Parser_combinator) library).  It uses
[recursive descent](https://en.wikipedia.org/wiki/Recursive_descent_parser) with explicit
priority levels — the logic connectives bind loosest, then the relations, then arithmetic:

```
topLevel   → logicExpr                    (not > and > xor > or > implies > iff; iff does not chain)
equationExpr → expr [relop expr]          (relop: >= <= != == > < = — longest first)
expr       → ["+" | "-"] simpleExpr
simpleExpr → term (("+"|"-") term)*
term       → signedPower (("*"|"/") signedPower | implicit signedPower)*
power      → factor ["^" signedPower]
factor     → function | functional | matrix | interval | value | "(" expr ")" | "√" factor
```

Key parser decisions:
- **Right-associative `^`**: `power` recurses into itself on the right to get `2^3^2 = 512`.
- **Implicit multiplication**: `3sin(x)` and `3x` are both legal; the implicit operand is
  unsigned (`3-2` is subtraction, not `3 * (-2)`).
- **Word-boundary guards**: `pi`, `e`, `i` are always constants; reserved names like
  `sin`, `derive`, `solve` cannot be variable names.
- **A bounded construct takes a full expression in every slot**: `integral`, `defuzz`, `ode`,
  `taylor`, `pade`, `laurent`, `tabulate`, `sum` and `product` all read their limits with
  `guardedExpr`, which carries the nesting-depth guard.  The integral and `defuzz` read a
  signed *atom* until F_0040, which made `integral(sin(x), x, 0, 2*pi)` a parse error at the
  `*` — when adding a construct, reach for `guardedExpr` and not for a narrower production.
- **Matrix dispatch**: when one operand is structurally a `_Matrix` or `_MatrixOperation`,
  `+`/`-`/`*` build `MatSum`/`MatProduct`/`MatScale` instead of scalar nodes.  This is
  purely structural at parse time; runtime dispatch handles the remaining ambiguity.

- **A leading sign belongs to the first term**: `-1 - 1` is `-2` and `-x + y` is `(-x) + y`.
  Until 3.8.2 the sign applied to the whole sum, and a test pinned the wrong answer as though
  it were the design — which is how it survived three years.  A test that pins surprising
  behaviour must say whether it is the design or a defect being tolerated.
- **There is no "unknown identifier" error.**  An unrecognised name is a perfectly good
  variable and juxtaposition is multiplication, so `sqrt(x)` parses as the product of a free
  `sqrt` with `x` — the same tree as `sqrt * x`.  Anything that wants to know whether a name
  was written as a call must read the input text, and any reader of another notation must
  validate names against `ReservedWords` itself.

**Adding a new function to the parser.**  The grammar is a tree of `lazy val`s on the `Parser`
singleton; a function is one more alternative in `function`, a binder-carrying construct one
more in `functional`:

```scala
"sinh("  ~> guardedExpr <~ ")"   ^^ Sinh.apply   |
```

Read every argument with `guardedExpr`, which carries the nesting-depth guard.  Where two
arities share a keyword, list the longer form first, or the shorter matches and then chokes on
the comma.  A keyword must start with a letter: `factor` tries the ~330 keyword productions
only when a letter comes next (`letterAhead`), which made a large matrix literal parse several
times faster.  And add the word to `ReservedWords` — the `CheckReservedWords` guard fails
otherwise — weighing pattern 8 first: a released reservation cannot be taken back.

---

## The REPL and Session

`cli/Repl.scala` is the interactive shell.  The session logic lives entirely in
`Session.execute(line: String): String` — a pure function with no IO — so it is fully
testable without starting the REPL.

Session state is a handful of private fields inside `Session`, and an `Environment` is built
from them for each evaluation:
- `bindings: Map[String, _Value]` — value bindings (numbers, matrices, booleans);
- `definitions: Map[String, _Expression]` — symbolic expressions, late-bound, which
  `Environment` cannot hold since it holds only `_Value`s;
- `parameters` — the parameter lists of definitions written `f(x, y) := …`;
- the settings (`precision`, `pretty`, `latex`, `exact`, `logic`, `colors`, `names`).

Assignment is `:=`; a bare `=` is always an equation.  Late-bound definitions are substituted
via `scalar.substitute` at use time, so redefining a dependency retroactively changes all
late-bound expressions that mention it.  After substitution the tree is re-dispatched through
the parser's own `+` and `*` builders (`Parser.redispatch`), because the parser chooses matrix
or scalar nodes by operand *shape*, which a substituted matrix literal only now reveals.  An
application `f(a, b)` of a parameterised definition is rewritten in the input **text** before
parsing, since the parsed tree keeps no trace of a call.

`consolidate(expr)` is the explicit freeze operation: it substitutes current definitions,
simplifies, and stores the result as a frozen expression body that no later redefinition
can change.

`Session.resolveMatrixOps` re-types scalar `Sum`/`Product`/`Ratio` over matrix-shaped
operands into `MatSum`/`MatProduct`/`MatScale` before simplify/expand.  This is necessary
because the parser cannot always determine at parse time whether a variable will be bound
to a matrix.

**`simplify e` is never less reduced than `e`.**  `simplifyFully` is structural — it folds
constants and identities but never calls `eval`, where a node computes itself — so the
command first evaluates every node bottom-up in an environment carrying the session's
precisions but **no bindings**.  `simplify` therefore differs from evaluation only in ignoring
bindings; without that pass `derive(sin(x), x)` answered `cos(x)` while `simplify derive(sin(x),
x)` answered itself.

**`script` serialises losslessly, and display never reaches it.**  `toString` is fixed at the
default precision, which is right for `:save` only for values that print in full.  `script`
rebuilds each definition with every leaf value replaced by its lossless serialisation (all of a
`Double`'s digits, an exact rational as `n/d`, bracketed where a bare fraction would re-parse
differently), and writes each value under the `exact` mode it must be re-parsed in.  The same
script is the `:save` file, the browser's stored session and the share link, so a lossy one
would silently reproduce a session computing different numbers.

**`Session.settings` is `script`'s header as data.**  Both read one `settingPairs` list of
`(command, argument)` pairs, so a `:save` script and the browser's settings panel cannot
disagree about what the session is set to — and because each pair *is* the command that
restores it, a panel can write a new value back as `execute(s"$k $v")` with no per-setting
knowledge.  **Adding a setting means adding a pair**, which gets it saved, listed and
offered as a control at once; the order in that list is the order a script replays, so
`exact precision` must stay before `exact`.  `script` writes the `exact` pair *around* the
values rather than before them: each value goes under the mode it must be parsed in (`exact
off` for a `Double`, `exact on` for an exact value), since exact mode is a parse-time decision.

**A reader for another notation validates names itself; it never delegates the refusal.**
`cli.AsciiMath` turns MathLive's AsciiMath into grammar text, and its whitelist is
`Parser.ReservedWords` — the same surface the REPL's own call-syntax note uses, so the two
cannot disagree about what a function is.  Handing unrecognised text to `Parser.parse` in the
hope of an error would produce a silent product instead, for the reason above.  The calculus binders
and the reductions convert, the differential or the subscript delimiting each so nothing is
guessed; what it cannot convert it **refuses by name**, quoting the grammar's spelling (`oint`,
the transform braces, a `lim` without its `(x->a)`).  That choice is
why reading AsciiMath is a rewrite table rather than a parser — the arithmetic core already
*is* this grammar, and only the notation around it differs.

**A diagnostic is appended to the answer, never folded into evaluation.**  Three now follow
this shape — 3.3 slice F's domain note, and F_0030's two name notes — and the discipline is what
makes them safe to add: the library's results stay byte-identical, so nothing that already
worked can begin to fail.  Two rules come with it.  **A note must clear `Session.lastLatex`**,
because the formula would otherwise be offered as the answer while saying less than the text
(F_0020; the browser shows it beside the text since F_0031, but a consumer may still show it
alone).  And **a note must be suppressed while `load` replays a script**, whose output is a
transcript rather than a result.

**F_0030's call-syntax check reads the input text, not the parsed result**, and that is forced
rather than chosen: `term`'s implicit and explicit arms both call `mkMul`, so `sqrt(x)`,
`sqrt * x` and `sqrt x` are the *identical* AST.  Whether a name was written as a call is
information the parser has already discarded.  Anything else that wants it — an importer, a
linter, F_0017's reader — must look at the text too.  The whitelist is `Parser.ReservedWords`
rather than a second list of function names: it is a superset, so the check under-warns
slightly, which is the safe direction, and it cannot drift from the grammar.  Writing that
check is what revealed `consolidate` had never been reserved, though every other REPL command
word was.

**`latex on` is a second output channel, not a second format.**  `execute` returns exactly the
same text either way; `Session.lastLatex` carries `latex.ToLatex` of the same result.  The
asymmetry is forced: a terminal cannot typeset, so rerouting the answer would leave it showing
markup.  Three commands fill the channel — bare evaluation, `simplify`, `expand` — all through
one `withLatex(e)(text)` wrapper, so what is shown and what is rendered cannot drift; and
`execute` clears it first, so it describes the current command or nothing at all.  **Adding a
command that produces an expression means wrapping its result in `withLatex`**, which is the
only thing to remember here.

**The condition is not "an expression was produced" but "the text says nothing the formula
does not"**, because a consumer may show the formula in place of the text.  So `load` clears the
channel after a script — its output is a transcript, and typesetting the last line would drop
every other one — and `evaluate` skips it when a domain note is appended, since the note is
prose absent from the rendering.  A new command whose text carries anything the rendering
omits belongs in that list.

**`pretty on` is also a notation, and it is a display, never a format.**  `cli.Conventional`
writes answers, matrix cells, the `simplify`/`expand` output and the definition echo with the
fewest brackets and a binary minus (`4 - k*k`).  It writes only the infix nodes (`Sum`,
`Product`, `Ratio`, `Power`, the matrix operations, the relations); every other node is rebuilt
over its children's text and keeps its own `toString`, so a node added later displays correctly
with no change.  `toString`, `script`, share links and the LaTeX channel are untouched, and
`ConventionalTest` holds that the text re-parses to the same value.  **A node that prints infix
without brackets must be added to `Conventional`**, or its operands may lose brackets they need.

**A figure is data before it is a picture.**  `Session.figurePlot` reads the drawing commands
(`plot`, `points`, `bode`, `nyquist`, `rlocus`, `hist`, `curve`, `arrows`, `polygon`, layers
separated by `;`) into `cli.Figure` layers, from the same sampled data the commands use, never
from printed text.  Two renderers draw them: `cli.Svg` a static SVG (published through the one
method `Session.figure(lines*)`, which the lessons call at build time) and `web.PlotSpec` the
same layers with Plotly.  The SVG must be byte-identical on both platforms, so every number
reaches it through `_Number.render` or a `BigDecimal`.

**`cli.ShareEncoding` is published API.**  The run-link fragment format — the key, the
32000-character cap, an `encodeURIComponent` re-implemented from code points — is shared by the
browser and the lesson helper, and the course repository builds its links through the released
artifact, so MiMa protects it.  A session too long to carry yields no link, never a truncated
one, since half a script reloads as a valid but different session.

---

## Algorithm references

### Symbolic differentiation

Standard chain rule, product rule, quotient rule, and known derivatives.  The rule table is
in `Derive.scala`; memoised per `(expression, variable-name)` pair.

### Indefinite integration

Multi-tier, split across six files.  `Integrate.scala` holds the entry point, the `resolve`
dispatcher and the compiled `integrateImpl` table; the tiers themselves live beside it.  Like
`derive`, the integrator threads a numeric tier, so exact input gets exact constants:

| Tier | Technique | Lives in |
|---|---|---|
| Linear chain rule | `∫f(a·v+b)dv = F(a·v+b)/a` | `Integrate.scala` |
| Integration by parts | `∫u dv = u·V − ∫V du`, [LIATE heuristic](https://en.wikipedia.org/wiki/Integration_by_parts#LIATE_rule) | `IntegrateParts.scala` |
| Power reduction | `∫sinⁿ`/`∫cosⁿ`, `∫tanⁿ`/`∫secⁿ`/`∫cscⁿ`/`∫cotⁿ`, `∫sinhⁿ`/`∫coshⁿ` | `IntegrateParts.scala` |
| Rational functions, exactly | The same decomposition over the rationals (spire's `Rational`), radicals kept exact; tried first | `IntegrateExactRational.scala` |
| Rational functions | Long division → square-free factorisation → undetermined coefficients | `IntegrateRational.scala` |
| u-substitution | `∫f(g(v))·g'(v)dv`, via the decidable "free of v" test | `IntegrateSubstitution.scala` |
| Trig/hyperbolic substitution | `√(a²−v²)`, `√(a²+v²)`, `√(v²−a²)` at any half-integer power | `IntegrateSubstitution.scala` |
| Weierstrass | `t = tan(v/2)` for a rational function of `sin`/`cos` | `IntegrateSubstitution.scala` |
| Data-driven table | Pattern-matched `RewriteRule`s | `IntegralRules.scala` |
| Standard forms after give-up | Normalise (fold constants, merge powers, expand), then the textbook substitutions term by term | `IntegrateNormalize.scala` |

References: [integration by parts](https://en.wikipedia.org/wiki/Integration_by_parts),
[reduction formulas](https://en.wikipedia.org/wiki/Reduction_formula),
[partial fractions](https://en.wikipedia.org/wiki/Partial_fraction_decomposition#Application_to_symbolic_integration),
[Weierstrass substitution](https://en.wikipedia.org/wiki/Weierstrass_substitution).

**Dispatch order matters and is all in `resolve`.**  The compiled table runs first; only when
it gives up (`containsIntegral`) are the table and then the substitution tiers consulted, in
increasing generality.  That ordering is what guarantees a new tier can never change an
integral that already closes.

The rational tier reads multiplicity from `squareFreeFactors` (`Polynomial.scala`) rather
than from root-finding — the QR iteration behind `polyRoots` does not converge on a repeated
root — and only the resulting square-free parts reach
[the companion matrix](https://en.wikipedia.org/wiki/Companion_matrix).

#### The data-driven table and parameterised rules

After every compiled tier declines, `integrate` consults the table in `IntegralRules.scala`
— a `List[RewriteRule]` run through the unifier in `Rewrite.scala` (a small
[term-rewriting](https://en.wikipedia.org/wiki/Rewriting) engine).  It is
tried *last*, so nothing that already integrates can change.  The integration variable is a
pattern hole `?v` that may bind a linear `a·v + b`; the engine divides the result by the
slope, so each rule gains its chain-rule case from one place.

A rule's `condition` is `(Map[String, _Expression], _Variable) => Boolean` — the bindings
**and the integration variable**.  Threading the variable is what lets a rule
speak about a *parameter*: `∫ dv/(a² + v²) = atan(v/a)/a` requires the hole `a` to be free of
`v`, and `∫ aᵛ dv = aᵛ/ln(a)` requires the same plus an admissible base.  Build a guard from
the combinators — `freeOf`, `isNumeric`, `isPositiveInteger`, `nonZero`, `distinct` —
composed with `&&`.  `nonZero` reads as *not provably zero*, so a symbolic parameter passes
while a literal `0` is refused; the `aᵛ` numeric guard additionally requires `> 0` and `≠ 1`
so the rule never emits a `1/0`-shaped result.

### Definite integration

`_DefIntegral.eval` tries, in order (F_0281):

1. **A staircase by its pieces** — an integrand holding `floor`/`ceil`/`round`/`mod` of a
   linear argument is split at its jumps and each piece integrated by the tiers below
   (`Staircase.scala`), exact on exact input.
2. **The fundamental theorem** — when `integrate` closes and the antiderivative `F` is
   differentiable on the open interval (`differentiableDomainOf(F)` covers it) and continuous at
   both ends, `F(b) − F(a)`; exact on exact input.
3. **A domain check** — when the integrand's real domain resolves to intervals and `[a, b]` is not
   inside one (a pole, a gap), the integral declines.
4. **Certified adaptive Simpson** —
   [Wikipedia — adaptive Simpson's method](https://en.wikipedia.org/wiki/Adaptive_Simpson%27s_method),
   each panel refined until it agrees with its halves to `10⁻⁽ᵖ⁺⁵⁾` of `∫|f|` (floored at
   `10⁻¹³`), run from two incommensurate grids (32 and 43 panels) that must agree — a local
   estimate is blind to an oscillation every panel aliases alike — and held to
   `Limit.MaxQuadratureEvaluations`, shared with every integral nested inside.

The numeric path compiles the integrand to a `Double => Double` closure via `Compile.compile`
where it can (a tree-evaluated sample is charged 40 evaluations).  An infinite endpoint, or one
the antiderivative is undefined at, is read as the antiderivative's one-sided limit from inside,
and a complex-valued integrand (a principal value such as `x^(1/3)` for negative `x`) is
answered by an antiderivative certified against the integrand at interior points.

### Limit computation (`Limit.scala`, `LimitAlgebra.scala`)

Four tiers, most specific first, then two fallbacks:

1. **Direct substitution** — bind `v = point` and evaluate.
2. **L'Hôpital's rule** — for 0/0 or ∞/∞ forms, differentiate numerator and denominator
   (up to 5 times).  [Wikipedia — L'Hôpital's rule](https://en.wikipedia.org/wiki/L%27H%C3%B4pital%27s_rule)
3. **Structural rules at ±∞** — polynomial degree comparison, `exp`/`ln`/`atan` shapes.
4. **Epsilon perturbation** — sample at `point ± 10ε`, `point ± ε` and `point ± 0.001ε`, all three
   agreeing within a relative tolerance of 1e-5 (three since F_0276: where every digit is lost the
   two nearest collapse to one constant and agree).  Direct substitution, tier 1, is accepted only
   where the samples beside the point agree with it or approach it.  For two-sided limits both flanks must agree with each other
   as well.  `ε` is capped six decades below the smallest scale written in the expression,
   and the samples at ±∞ start beyond its largest one (F_0257): where a numeric tier samples
   is a claim about the units, and a fixed `ε` steps over a feature narrower than itself.
5. **The algebra of limits** (`LimitAlgebra.scala`), when every tier declines: extended values
   (a finite limit with the side it is approached from, or `±∞`) combined while determinate,
   `0/0` from the leading terms of two Taylor series, growth classes at infinity.  A function's
   value at the limit of its argument is taken only for the functions known to be continuous
   where defined — an allowlist, because `limit(floor(x), x, 2)` once answered `2.0`.  An answer
   that assumed something (that `2 - a != 0`) records it, and the REPL notes it.
6. **A principal complex value**, where the real tiers declined: `limit(ln(x), x, -1)` is `iπ`.

### Simplification

Single-pass bottom-up structural rewriting (`simplify`); fixpoint iteration (`simplifyFully`).
No Knuth–Bendix completion — rules are hard-coded and termination is guaranteed by the
fixed rule set.  `SimplifyAlgebra.scala` collects like terms, reads `sin² + cos²` and cancels
common factors; it is applied only by the REPL's `simplify` command and to the answer of a
`derive`, never inside `simplifyFully`, whose fixpoint every pass runs, so no existing printed
form moves.

### Expression compilation (`Compile.scala`)

Traverses the AST once and emits a Scala closure `Double => Double`.  Returns `None` for
any node shape it cannot compile.  Used as the O(1)-per-sample fast path inside
the definite integral's adaptive Simpson and `sample`.

### Normalization (`Normalize.scala`)

`collect(e, v)` extracts dense polynomial coefficients in `v` using:
- Addition → zip-add coefficient vectors
- Multiplication → convolution (polynomial multiplication)
- Constant denominators → divide-through coefficients
- Integer literal powers ≤ 20 → expand via convolution

`normalize(e, v)` rebuilds from the folded coefficients, combining like terms.

### Equation solving (`Solve.scala`)

Tiers, most specific first:

| Shape | Method |
|---|---|
| Matrix unknown — structured forms (`A·X=B`, etc.) | Inverse kernel or cofactor expansion (symbolic ≤ 6×6) |
| Matrix unknown — general linear (`A·X + X·B = C`) | Kronecker vectorization:  `vec(L·X·R) = (Rᵀ ⊗ L)·vec(X)` |
| Scalar linear | `collect` → `v = −c₀/c₁` |
| Scalar quadratic | Discriminant, in the stable form (below) |
| An invertible function of the unknown | Constant terms and factors peeled, `exp`/`ln`/`log_b`/`b^w` inverted, the inner equation solved again |
| Scalar polynomial, exact coefficients | Its rational roots exactly, the surds of the quadratic left after them |
| Scalar transcendental / degree ≥ 3 | Sign-change scan + bisection, the roots nearest 0 kept |

When every scalar tier declines, they run once more on the sides as `eval` reduces them, since
`collect` cannot see through a node such as `det` that evaluates to a polynomial.

Kronecker vectorization reference:
[Wikipedia — Vectorization (mathematics)](https://en.wikipedia.org/wiki/Vectorization_(mathematics))

**Inequalities** (`SolveInequality.scala`) are answered in the language itself — a
`_Comparison`, an `or` of two, an `and` for a range, or `true`/`false` — so no solution-set type
was needed.  Past the linear tier, a rational function is charted by sign over **the factors it
is written with** (`scalar.factoredIn`): each factor's roots found alone, two factors' roots
merged only when closer than their error bounds, the sign of an interval read from the
factors' own roots, never from a value evaluated beside a root.  The roots of
`(x - 1)*(x - 1.00001)` are exact in its factors and a cancellation in its expanded
coefficients.  In exact mode an exact rational function is charted with no floating point at
all (`ExactSignChart.scala`): real roots isolated by Sturm sequences on `BigInt`s, a rational
root read as the fraction of smallest denominator in an interval narrow enough to prove it.

**Linear systems** (`SolveSystem.scala`): over the rationals (or `Q(√d)` for surds of one
radical) when every coefficient is exact, by Gaussian elimination with a pivot test relative
to the largest entry otherwise; more equations than unknowns are solved when consistent —
exactly, or by QR least squares after an SVD rank test, each equation checked against its own
terms — and an inconsistent system declines naming the equation.

### Matrix decompositions (`_MatrixValue.scala`)

| Decomposition | Algorithm | Reference |
|---|---|---|
| LU | Partial pivoting (Doolittle) | [Wikipedia — LU decomposition](https://en.wikipedia.org/wiki/LU_decomposition) |
| QR | Modified Gram–Schmidt; `None` is the rank test (a column dependent at `10·max(m,n)·ε` of the largest column norm) | [Wikipedia — QR decomposition](https://en.wikipedia.org/wiki/QR_decomposition) |
| Cholesky | `A = L·Lᵀ`, symmetry and definiteness tested relative to the largest entry; its refusal is the convexity test `qp` builds on | [Wikipedia — Cholesky decomposition](https://en.wikipedia.org/wiki/Cholesky_decomposition) |
| SVD | One-sided Jacobi (Hestenes) on the columns, certified against its own reconstruction; never `eig(AᵀA)`, which squares the condition number | [Wikipedia — Singular value decomposition](https://en.wikipedia.org/wiki/Singular_value_decomposition) |
| Eigenvalues | Balancing, Hessenberg reduction and the Francis double-shift QR iteration (EISPACK `balanc`/`elmhes`/`hqr`); trailing 1x1 and 2x2 blocks solved directly | [Wikipedia — QR algorithm](https://en.wikipedia.org/wiki/QR_algorithm) |
| Eigenvectors | Null-space RREF for each eigenvalue | [Wikipedia — Eigendecomposition](https://en.wikipedia.org/wiki/Eigendecomposition_of_a_matrix) |
| Jordan | An exact matrix whose eigenvalues are all rational: the exact Jordan form, blocks included (chains from the null spaces of `(A − λI)ᵏ`). Otherwise the spectral decomposition (diagonalizable case); a defective numeric matrix stays symbolic | [Wikipedia — Jordan normal form](https://en.wikipedia.org/wiki/Jordan_normal_form) |

Dense matrix multiply uses 64×64 block tiling (L1-cache-sized tiles) and parallel row
blocks above a 2¹⁶ work threshold.

### Laplace transform (`LaplaceTransform.scala`)

Rule table over standard forms.  Key rules:

| Rule | Expression | Result |
|---|---|---|
| Linearity | `∫ (a·f + b·g) e^{−st} dt` | `a·L{f} + b·L{g}` |
| Power | `L{tⁿ}` | `n! / sⁿ⁺¹` |
| Exponential | `L{e^{at}}` | `1 / (s−a)` |
| First shift | `L{e^{at} g(t)}` | `G(s−a)` |
| Second shift | `L{u(t−a) g(t−a)}` | `e^{−as} G(s)` |
| Derivative of transform | `L{tⁿ g(t)}` | `(−1)ⁿ dⁿG/dsⁿ` |

Reference: [Wikipedia — Laplace transform](https://en.wikipedia.org/wiki/Laplace_transform)

The Fourier transform is two-sided, `L{e(t)}(iω) + L{e(−t)}(−iω)`, each part read on `t > 0`
(`step` and `abs` of a linear argument rewritten), and `fourierCausal` keeps the first term
(F_0141). **The substitution `s → ±iω` is valid only where the Laplace integral converges on
the imaginary axis**, so a part whose transform has a pole on or right of the axis declines,
unless the pole cancels in the whole transform (the Taylor coefficients of `(s − r)ᵐ·F` below
order `m` vanish against their terms — the centred pulse's `(1 − e^(−s))/s` at `0`).

### Ordinary differential equations (`SolveODE.scala`, `SolveODESymbolic.scala`)

Closed-form tier recognises the linear shape `y' = a(t)·y + b(t)`:
- **Constant coefficients**: exact `τ = target − t₀` forms.
- **Variable coefficients**: integrating-factor method `μ = e^{−∫a dt}`.
  Reference: [Wikipedia — Integrating factor](https://en.wikipedia.org/wiki/Integrating_factor)

A **separable** equation `y' = f(t)·g(y)` is separated and integrated, after an equilibrium
check (`g(y₀) = 0` means `y ≡ y₀`, and the separated form would divide by zero), and the
final equation is solved by a root-find bracketing outward from `y₀`, which selects the
branch the initial condition lies on.

Numeric fallback: classic 4th-order Runge–Kutta.
Reference: [Wikipedia — Runge–Kutta methods](https://en.wikipedia.org/wiki/Runge%E2%80%93Kutta_methods)

The step count scales with interval length so accuracy is maintained across arbitrarily
long integration spans.  A vector system (`VectorODE.scala`) is integrated by RK4 with `n` and
`2n` steps and answered only when the two agree — step doubling triples the work and turns a
stiff problem's finite wrong number into a refusal.  The public `odeStep`/`odeSolve` are
uncertified by design (the step is the caller's) and take the method as a visible argument:
`euler`, `rk4`, or the adaptive
[Dormand–Prince](https://en.wikipedia.org/wiki/Dormand%E2%80%93Prince_method) `rk45`.

Linear **systems** (`SolveODESystem.scala`, tried first whenever `y0` is a column):
`y' = A·y + b` is solved as `exp([[A, b], [0, 0]]·τ) = [[Φ, Γ], [0, 1]]`,
`y(target) = Φ·y0 + Γ`, through `_MatrixValue.augmentedExp` — the kernel `c2dExact` uses,
so the two agree by construction. `ode` recognises a literal `MatProduct`/`MatSum` through the
`core` traits `_MatrixProductShaped`/`_MatrixSumShaped` rather than importing `matrix`.
Reference: [Wikipedia — Matrix exponential](https://en.wikipedia.org/wiki/Matrix_exponential#Linear_differential_equations)

### z-transform and control (`transform/`, `control/`)

| Topic | Reference |
|---|---|
| z-transform (one-sided) and its inverse | [Wikipedia — Z-transform](https://en.wikipedia.org/wiki/Z-transform) |
| Transfer functions, poles and zeros | [Wikipedia — Transfer function](https://en.wikipedia.org/wiki/Transfer_function) |
| Routh–Hurwitz stability criterion (`routhTable`) | [Wikipedia — Routh–Hurwitz](https://en.wikipedia.org/wiki/Routh%E2%80%93Hurwitz_stability_criterion) |
| Bode and Nyquist response | [Wikipedia — Bode plot](https://en.wikipedia.org/wiki/Bode_plot) · [Nyquist criterion](https://en.wikipedia.org/wiki/Nyquist_stability_criterion) |
| Controllability and observability | [Wikipedia — Controllability](https://en.wikipedia.org/wiki/Controllability) · [Observability](https://en.wikipedia.org/wiki/Observability) |
| Bilinear (Tustin) discretisation | [Wikipedia — Bilinear transform](https://en.wikipedia.org/wiki/Bilinear_transform) |
| Zero-order hold | [Wikipedia — Zero-order hold](https://en.wikipedia.org/wiki/Zero-order_hold) |
| Matrix exponential, scaling and squaring | [Wikipedia — Matrix exponential](https://en.wikipedia.org/wiki/Matrix_exponential) |

### Number theory (`numbertheory/`)

| Topic | Reference |
|---|---|
| Miller–Rabin, and the bases that make it a proof | [Wikipedia — Miller–Rabin](https://en.wikipedia.org/wiki/Miller%E2%80%93Rabin_primality_test#Testing_against_small_sets_of_bases) · [Sorenson and Webster, 2015](https://arxiv.org/abs/1509.00864) |
| Pollard's rho with Brent's cycle search (`factorint`) | [Wikipedia — Pollard's rho](https://en.wikipedia.org/wiki/Pollard%27s_rho_algorithm#Variants) |
| Counting primes without listing them (`primepi`) | [Wikipedia — Prime-counting function](https://en.wikipedia.org/wiki/Prime-counting_function#Algorithms_for_evaluating_%CF%80(x)) |
| Tangent numbers, for `bernoulli` | [Brent and Harvey, 2011](https://arxiv.org/abs/1108.0286) |
| Euler's pentagonal recurrence, for `partitions` | [Wikipedia — Pentagonal number theorem](https://en.wikipedia.org/wiki/Pentagonal_number_theorem) |

### Probability and statistics (`probability/`, `statistics/`)

| Topic | Reference |
|---|---|
| The distribution families | [Wikipedia — Normal](https://en.wikipedia.org/wiki/Normal_distribution) · [Binomial](https://en.wikipedia.org/wiki/Binomial_distribution) · [Poisson](https://en.wikipedia.org/wiki/Poisson_distribution) · [Student's t](https://en.wikipedia.org/wiki/Student%27s_t-distribution) · [Chi-squared](https://en.wikipedia.org/wiki/Chi-squared_distribution) · [Beta](https://en.wikipedia.org/wiki/Beta_distribution) · [Gamma](https://en.wikipedia.org/wiki/Gamma_distribution) |
| Stationary points, the second-order test, convexity (`optimize/`) | [Wikipedia — Second partial derivative test](https://en.wikipedia.org/wiki/Second_partial_derivative_test) · [Sylvester's criterion](https://en.wikipedia.org/wiki/Sylvester%27s_criterion) |
| Lagrange multipliers and the KKT conditions | [Wikipedia — Lagrange multiplier](https://en.wikipedia.org/wiki/Lagrange_multiplier) · [Karush–Kuhn–Tucker conditions](https://en.wikipedia.org/wiki/Karush%E2%80%93Kuhn%E2%80%93Tucker_conditions) |
| BFGS, line searches, projected methods | [Wikipedia — BFGS](https://en.wikipedia.org/wiki/Broyden%E2%80%93Fletcher%E2%80%93Goldfarb%E2%80%93Shanno_algorithm) · [Wolfe conditions](https://en.wikipedia.org/wiki/Wolfe_conditions) |
| Bayes' theorem and conjugate priors (`bayes`, `posterior`) | [Wikipedia — Bayes' theorem](https://en.wikipedia.org/wiki/Bayes%27_theorem) · [Conjugate prior](https://en.wikipedia.org/wiki/Conjugate_prior) |
| Linearity of expectation (the `expect` rule table) | [Wikipedia — Expected value](https://en.wikipedia.org/wiki/Expected_value#Properties) |
| Unbiased sample variance (`n − 1`) | [Wikipedia — Bessel's correction](https://en.wikipedia.org/wiki/Bessel%27s_correction) |
| Least squares by QR | [Wikipedia — Ordinary least squares](https://en.wikipedia.org/wiki/Ordinary_least_squares) · [Numerical methods](https://en.wikipedia.org/wiki/Numerical_methods_for_linear_least_squares) |
| One-sample t-test, confidence intervals, goodness of fit | [Wikipedia — Student's t-test](https://en.wikipedia.org/wiki/Student%27s_t-test) · [Confidence interval](https://en.wikipedia.org/wiki/Confidence_interval) · [Pearson's chi-squared test](https://en.wikipedia.org/wiki/Pearson%27s_chi-squared_test) |
| The error function and incomplete gamma behind every cdf | [Wikipedia — Error function](https://en.wikipedia.org/wiki/Error_function) · [Incomplete gamma function](https://en.wikipedia.org/wiki/Incomplete_gamma_function) |

---

### Logic: boolean, three-valued, and fuzzy (`logic/`)

One node hierarchy and **one rule table** cover all four logics; the *values* select which
logic you are in.  That is the whole design, and it is why `logic` has no per-tier
branching:

| Values | Logic | Carrier |
|---|---|---|
| `{0, 1}` | boolean | `core._Bool` |
| `{0, ½, 1}` | three-valued (Kleene) | `+ core._Truth.Unknown` |
| `{-1, 0, 1}` | symmetric ternary — an *encoding* of the above | same, different spelling |
| `[0, 1]` | fuzzy | `core._Truth` |

| Topic | Reference |
|---|---|
| De Morgan's laws (used by `nnf`) | [Wikipedia — De Morgan's laws](https://en.wikipedia.org/wiki/De_Morgan%27s_laws) |
| Negation normal form | [Wikipedia — Negation normal form](https://en.wikipedia.org/wiki/Negation_normal_form) |
| Conjunctive normal form | [Wikipedia — Conjunctive normal form](https://en.wikipedia.org/wiki/Conjunctive_normal_form) |
| Disjunctive normal form | [Wikipedia — Disjunctive normal form](https://en.wikipedia.org/wiki/Disjunctive_normal_form) |
| Kleene's strong three-valued logic | [Wikipedia — Three-valued logic](https://en.wikipedia.org/wiki/Three-valued_logic#Kleene_and_Priest_logics) |
| Balanced (symmetric) ternary | [Wikipedia — Balanced ternary](https://en.wikipedia.org/wiki/Balanced_ternary) |
| Fuzzy sets and membership functions | [Wikipedia — Fuzzy set](https://en.wikipedia.org/wiki/Fuzzy_set) · [Membership function](https://en.wikipedia.org/wiki/Membership_function_(mathematics)) |
| t-norms and t-conorms | [Wikipedia — t-norm](https://en.wikipedia.org/wiki/T-norm) · [t-conorm](https://en.wikipedia.org/wiki/T-norm#T-conorms) |
| Łukasiewicz logic | [Wikipedia — Łukasiewicz logic](https://en.wikipedia.org/wiki/%C5%81ukasiewicz_logic) |
| Defuzzification (centroid, mean-of-maxima, bisector) | [Wikipedia — Defuzzification](https://en.wikipedia.org/wiki/Defuzzification) |

**The three t-norm families** are selected by `Environment.semantics` and share the strong
negation `1 − a`:

| Semantics | `and` (t-norm) | `or` (t-conorm) |
|---|---|---|
| `MinMax` (Zadeh, default) | `min(a, b)` | `max(a, b)` |
| `Product` | `a · b` | `a + b − a·b` |
| `Lukasiewicz` | `max(0, a + b − 1)` | `min(1, a + b)` |

All three agree with classical logic on `{0, 1}`, which is why the boolean and ternary
tiers are unaffected by the choice.  Each has `0` as t-norm annihilator and `1` as t-conorm
annihilator, which is exactly what makes the `false and X` / `true or X` short-circuits
sound under every one of them.

**Two gates protect simplification**, and the distinction matters:

- *Classical-only* rules — complement (`a and not a = false`), `a implies a`, `a xor a`, and the two F_0325 laws, the
  combining law `(a and b) or (a and not b) = a` and the absorbed implication
  `(a implies b) and a = a and b` —
  fail already at `unknown`, so they are gated on `isCrisp`.
- *Lattice-only* rules — idempotence and absorption — hold for graded values under
  min–max but **not** under product or Łukasiewicz, where `a and a` is `a²`.  They carry
  the additional `semantics == MinMax` gate.

Everything else (constant folding, identity and annihilator elements, double negation, and De Morgan where it removes a negation) is
valid under every t-norm and fires unconditionally.  `xor` is defined *through* the same
`(a and not b) or (not a and b)` desugaring that `toCNF`/`toDNF` apply, so eval and the
normal forms cannot disagree — the naive `|a − b|` would answer `false` at
`unknown xor unknown`, contradicting both.

### Special functions (`SpecialFunctions.scala`)

| Function | Method | Reference |
|---|---|---|
| `fact(n)` | exact table for integers `0..170`; `Γ(n+1)` beyond | [Wikipedia — Factorial](https://en.wikipedia.org/wiki/Factorial) |
| `dfact(n)`, `mfact(n, k)` | step-`k` product | [Wikipedia — Double factorial](https://en.wikipedia.org/wiki/Double_factorial) |
| `Gamma(z)` | Lanczos approximation, `g = 7`, `n = 9` | [Wikipedia — Gamma function](https://en.wikipedia.org/wiki/Gamma_function) · [Lanczos approximation](https://en.wikipedia.org/wiki/Lanczos_approximation) |
| — negative arguments | reflection formula `Γ(z)Γ(1−z) = π/sin(πz)` | [Wikipedia — Reflection formula](https://en.wikipedia.org/wiki/Reflection_formula) |
| `lgamma(z)` | the same series evaluated **in log space** | [Wikipedia — Log-gamma](https://en.wikipedia.org/wiki/Gamma_function#Log-gamma_function) |
| `Beta(a, b)` | `exp(lgamma a + lgamma b − lgamma (a+b))` | [Wikipedia — Beta function](https://en.wikipedia.org/wiki/Beta_function) |

Two decisions here are worth copying elsewhere.  **The exact integer path is kept** rather
than routing everything through `Γ(n+1)`, so small factorials stay bit-accurate instead of
inheriting Lanczos error.  And **`lgamma` is computed in log space, not as `log(gamma z)`**
— that is the entire point of having it: `Γ(10⁵)` overflows a `Double` while `ln Γ(10⁵)` is
an ordinary number.  Working in logarithms is the standard remedy when magnitudes, not
precision, are the problem.

### Series expansions (`Series.scala`)

| Topic | Reference |
|---|---|
| Taylor series | [Wikipedia — Taylor series](https://en.wikipedia.org/wiki/Taylor_series) |
| Maclaurin series (centre 0) | [Wikipedia — Maclaurin series of common functions](https://en.wikipedia.org/wiki/Taylor_series#List_of_Maclaurin_series_of_some_common_functions) |
| Truncation error / Lagrange remainder | [Wikipedia — Taylor's theorem](https://en.wikipedia.org/wiki/Taylor%27s_theorem#Explicit_formulas_for_the_remainder) |
| Fourier series | [Wikipedia — Fourier series](https://en.wikipedia.org/wiki/Fourier_series) |
| Gibbs phenomenon (why a truncated series overshoots at a jump) | [Wikipedia — Gibbs phenomenon](https://en.wikipedia.org/wiki/Gibbs_phenomenon) |
| Pade approximant | [Wikipedia — Padé approximant](https://en.wikipedia.org/wiki/Pad%C3%A9_approximant) |

`taylorSeries` builds

```
Σ(k = 0 .. n)  cₖ · (v − point)ᵏ
```

by **truncated power-series arithmetic** (`PowerSeries.scala`): every subexpression is carried
as its first `n + 1` coefficients and combined by recurrences — the Cauchy product, series
division, constant powers, `exp`/`ln`/`sin`/`cos` by the differential equations they satisfy,
the inverse functions by integrating their algebraic derivatives — at `O(n²)` per node.
Repeated differentiation, the textbook definition, is exponential in the order (the derivative
of `tan` doubles in size each step), so it survives only as a per-subtree fallback for what the
recurrences do not cover, held to a node budget measured on Node.  A coefficient is an
expression folded at each step, so one engine serves numeric, exact and symbolic input, and a
quotient that is `0/0` at the centre cancels its common power first (`sin(x)/x` is
`1 − x²/6 + …`).  The centre need not be numeric — expanding about a symbolic `a` gives a
genuine polynomial in `(v − a)`.

`fourierSeries` is the **numeric** counterpart, and the contrast is instructive.  Taylor
coefficients come from differentiation, which is symbolic and exact; Fourier coefficients
come from *integration over a period*, which here means Simpson's rule — so the period must
be a concrete number, an Environment is required, and the coefficients carry quadrature
error.  Two consequences a newcomer should expect rather than treat as bugs:

- **Terms that vanish analytically come back tiny, not zero.**  Every sine coefficient of
  an even function is `0` mathematically and about 1e-17 numerically.  They are *not*
  chopped: picking a threshold would silently discard genuinely small coefficients, and
  this library treats cleanup as a display concern.
- **Convergence is in the mean, not pointwise.**  A truncated Fourier series of a function
  with a jump overshoots near the discontinuity, and refining the order does not remove the
  overshoot — that is the Gibbs phenomenon, not a defect.  Test such a series against its
  own analytic partial sum, not against the function it expands.

### Numerical stability

[Floating-point](https://en.wikipedia.org/wiki/Floating-point_arithmetic) pitfalls the library
has already been bitten by, worth recognising before adding a numeric routine.  The general
rule is that of [numerical stability](https://en.wikipedia.org/wiki/Numerical_stability): **the
textbook algebraic form is usually the badly conditioned one, so prefer the form that never
builds the intermediate quantity whose error dominates.**

| Pitfall | Reference |
|---|---|
| Loss of significance (catastrophic cancellation) | [Wikipedia — Loss of significance](https://en.wikipedia.org/wiki/Catastrophic_cancellation) |
| The stable quadratic formula | [Wikipedia — Avoiding loss of significance](https://en.wikipedia.org/wiki/Quadratic_equation#Avoiding_loss_of_significance) |
| Vieta's formulas (the root product used to recover the small root) | [Wikipedia — Vieta's formulas](https://en.wikipedia.org/wiki/Vieta%27s_formulas) |
| IEEE 754 and machine epsilon | [Wikipedia — IEEE 754](https://en.wikipedia.org/wiki/IEEE_754) · [Machine epsilon](https://en.wikipedia.org/wiki/Machine_epsilon) |

**A worked example from this codebase.**  `solve(x^2 + 1e8*x + 1 = 0, x)` used to return
the small root 25% wrong.  With `b² ≫ 4ac`, `√Δ` equals `b` to within a few ulps, so
whichever of the `(-b ± √Δ)/2a` branches *subtracts* them keeps almost no significant
digits.  `quadraticRoots` now forms the larger-magnitude root first — where the terms share
a sign and therefore **add** — and recovers the other from the root product `x₁x₂ = c/a`:

```
q  = -(b + sign(b)·√Δ) / 2
x₁ = q / a
x₂ = c / q
```

The general lesson: when two nearly-equal quantities must be subtracted, look for an
algebraically equivalent form that adds instead.  Worth being precise about what an exact
tier would and would not have done here: `√(10¹⁶ − 4)` is irrational, so no rational
representation stores it exactly — but a *lazily* evaluated algebraic number does recover
the small root, because it defers rounding to the very end instead of at every step.  A
probe of spire's `Algebraic` returns `-1.00000000000000010000000000000E-8` for exactly this
equation.  That is the distinction between tiers 1 and 2 of the exact-arithmetic plan
below, and the reason tier 2 exists at all.

**A second worked example: a threshold that was really a claim about units.**  A review
found `control.controllable` deciding rank by `det(M·Mᵀ) > 1e-9`.  Both halves are wrong.
Forming the [Gram matrix](https://en.wikipedia.org/wiki/Gram_matrix) `M·Mᵀ` **squares the
[condition number](https://en.wikipedia.org/wiki/Condition_number)**, which is the same
objection that makes `regress` solve by QR rather than by the
[normal equations](https://en.wikipedia.org/wiki/Ordinary_least_squares#Normal_equations) —
so the library had already settled the rule and this contradicted it.  Worse, a determinant
scales like `‖M‖^(2n)`, so the fixed `1e-9` silently encoded an assumption about the
*magnitude* of the model: writing `B` in millivolts instead of volts shrank the determinant
of a perfectly controllable two-state plant to `1e-12` and reported it uncontrollable.
Controllability is invariant under that scaling; the threshold was not.

A distance read off a map means nothing until the map's scale is known: two centimetres are a
stroll on a street plan and a month's walk on a map of the world. A fixed threshold on a quantity
that scales with the input is that distance read without the scale; the test must be relative to
the terms the quantity is made of.

![A single-panel cartoon at a mountain trailhead. A cheerful guide in a hiking hat holds up a small map of the whole world and points at a spot on it, while a smiling hiker with an enormous backpack and a walking stick listens; behind them a vast range of mountains stretches away to the horizon. The caption reads: "Only two centimetres. We'll be there by lunch."](art/developer-comic.jpg)

The fix needed no new algorithm, only the recognition that one already existed:
`qrDecompose` returns `None` exactly when its input is rank-deficient, so
`Mᵀ.qrDecompose.isDefined` *is* the full-row-rank test (transposed because QR wants
rows ≥ cols and a controllability matrix is wide).

Two checks to run on any numeric predicate, from these two cases together:

- **Ask what happens under `x → k·x`.**  If the verdict moves but the mathematics does not,
  the test is wrong however well it behaves on the examples to hand.  A fixed absolute
  threshold on a scale-dependent quantity is a units bug waiting for a user with different
  units.
- **Check whether an existing kernel already answers it.**  A decomposition that declines is
  often a predicate in disguise.

**And then ask the first question of the kernel itself.**  The QR that 2.11 reached for declared
a column dependent when its orthogonalised norm fell below an absolute `1e-14` — the same bug
one level down, inherited by every caller (F_0091).  `controllable` was unit-invariant only for
moderate factors; with `B` in units of `1e-15` it reported a controllable plant as not, and
`regress` *answered* an exactly collinear design written in units of `1000` with coefficients
near `2e13`.  The threshold is now relative to the largest column norm, at `10·max(m, n)·ε` —
a factor measured on collinear-as-typed data rather than chosen.  Reusing a kernel moves the
question; it does not settle it.

The same two questions have found the rest of the project's numeric defects, and the forms
that replaced them are worth knowing before writing a new routine:

| Do not | Use instead |
|---|---|
| `E[X²] − E[X]²` | two-pass variance |
| `β = (XᵀX)⁻¹Xᵀy` | QR, `Rβ = Qᵀy` |
| `2·(1 − cdf(\|t\|))`, `1 − erf(x)` | `2·cdf(−\|t\|)`, `erfc` as an upper incomplete gamma |
| `\|pivot\| < 1e-12` | `\|pivot\| ≤ tol · max\|Aᵢⱼ\|` |
| a certificate with a `1 +` floor (`slack / (1 + \|rhs\|)`) | each row's terms at its own variables' scales |
| the roots of an expanded product | the roots of each written factor, merged only within their error bounds |
| `disc ≤ 10⁻⁹·(b² + \|4ac\|)` for a double root | the discriminant against its rounding level, after scaling the coefficients to unit size |
| sampling a limit at fixed offsets (`10⁻⁸`, `10¹⁰`) | samples beyond the smallest and largest scales written in the expression |

**Where a numeric tier samples is a claim about the units as surely as what it compares
against** — `limit(exp(-1e-20/x), x, 0, +)` once read `1.0` because its fixed offsets were
wider than the feature.

### Exact arithmetic — the rational tier (`core/_Rational.scala`)

The counterpart of the section above.  Numerical stability is about rearranging a formula so
that `Double` survives it, one formula at a time; this tier is about not using `Double` in
the first place, for every path at once.

**The model is bounded-denominator rational arithmetic** — not "exact irrationals", which is
impossible by definition.  Every value carries a rational approximation whose error is
bounded by a *working precision*, irrationals met along the way are re-approximated to that
bound, and the arithmetic runs on numerator and denominator as `BigInt`s.  Precision stops
being purely a display setting and becomes a knob a user who distrusts a result can raise
until the answer stops moving.

| Concept | Reference |
|---|---|
| Arbitrary-precision arithmetic | [Wikipedia](https://en.wikipedia.org/wiki/Arbitrary-precision_arithmetic) |
| Continued fractions (the approximation algorithm) | [Wikipedia](https://en.wikipedia.org/wiki/Continued_fraction) · [Simple continued fraction](https://en.wikipedia.org/wiki/Simple_continued_fraction) |
| Stern–Brocot tree (the same enumeration, seen as a tree) | [Wikipedia](https://en.wikipedia.org/wiki/Stern%E2%80%93Brocot_tree) |
| Diophantine approximation (what "best under a bound" means) | [Wikipedia](https://en.wikipedia.org/wiki/Diophantine_approximation) |
| Euclidean algorithm (the `gcd` whose cost drives the policy below) | [Wikipedia](https://en.wikipedia.org/wiki/Euclidean_algorithm) |
| Hilbert matrix (the benchmark's worst case) | [Wikipedia](https://en.wikipedia.org/wiki/Hilbert_matrix) |
| Gaussian elimination (where denominators blow up) | [Wikipedia](https://en.wikipedia.org/wiki/Gaussian_elimination) |

**Status.**  Complete.  `_Rational` is a sibling `_Value` of `_Number`, exact for `+ - * /`
and integer powers, with an `exact on | off` mode in the REPL (slice A); exact matrices and
an unbounded factorial family followed (slice B); and the transcendentals are
arbitrary-precision through spire (tier 2).  Off by default, so the `Double` path is
unchanged.  Four later pieces complete the picture:

- **`_Surd`**, `a + b√d`, a [quadratic irrational](https://en.wikipedia.org/wiki/Quadratic_irrational_number)
  kept exact: a quadratic's roots, a 2-norm and `stddev` come back exact, and `det`/`inv`/`lu`
  run over `Q(√d)` through one set of kernels written over a field (`core/ExactField.scala`), of
  which the rational kernels are the `Q` instance.  Only one radical is carried; two that do not
  combine fall back to the working precision.
- **Named constants as symbols** (`_Constant`): in exact mode `pi/2` stays `pi/2`, and
  `sin(pi/6)` is `1/2`, rather than a 30-digit reading of `π`.
- **`Environment.exactMode`**: the session's mode reaches `eval`, so a pass working on letters
  alone (`derive(cos(x), x)`) builds exact constants.
- **Readings of grid points** (`core/Readings.scala`): a value that is an integer only as a
  working-precision reading (`(3^(1/3))^3`) is that integer to `floor`, `round`, `mod`, `step`
  and a summation bound, decided by reading the expression again at twice the precision and
  seeing it move towards the integer.

The way back from a decimal is `rationalize(x)`, asked for and never automatic.

#### The irrational engine, and why it is eager

Tier 2's job was to make the working precision mean what a user expects.  Before it,
everything that left the rationals was computed in `Double` and re-approximated — so
`exact precision 60` sharpened the arithmetic *around* a `sin()` and nothing about the
`sin()`, and `exp(1000)` overflowed to an infinity and stayed symbolic.

The plan called for holding irrational sub-results as unevaluated spire `Real`s inside the
AST, materialising at the end.  That was reconsidered on two grounds:

- **`Real`'s equality is only semi-decidable.**  A `_Value` wrapping one could loop forever
  on `==` or inside a pattern match — a hazard with no good answer, in a type the whole
  library pattern-matches on constantly.
- It would have meant a **fourth** pass through the promotion lattice, the widening
  extractor, display, serialization and the parser.

So `core/Irrational.scala` materialises immediately, at `workingPrecision + GuardDigits`.
That costs a little accuracy across very long chains and buys both acceptance cases outright:
`exp(1000)` is an exact 435-digit rational, and the ill-conditioned quadratic improves
monotonically (residual `1.1e-16` on the `Double` path, then `1.9e-40` at 20 digits and
`1.4e-80` at 60).  Where a single algorithm genuinely needs to stay exact longer it can use
`Algebraic` locally, with no AST involvement.

The `Double` kernels are kept when the working precision is inside their reliable range:
nothing to gain there, and roughly 110× to lose, since a `Real` transcendental costs about
0.6 ms against 0.006 ms.  The two agree to within the precision either claims, so which one
ran is not observable — only how long it took.

#### The trap that recurred at every step

Three times across this tier, the same bug: **an algorithm inventing a numeric constant in
the wrong tier**.  `_Number(-1)` is an inexact-tier value even though `-1` is exactly
representable, so combining it with an exact operand correctly demotes the result — which is
right for a user's `-1` and wrong for one the code made up.  It hit subtraction (built as
`a + (-1)·b`, so *every* subtraction left the tier), `dfact`'s step, bare `log`'s base, the
solver's `lhs - rhs`, and every coefficient `collect` padded with a zero.

`core._Rational.literalLike(n, like)` and `Parser.literalInt(n)` exist to make this hard to
get wrong; `_Rational.containsExact` is the underlying test.  A related one: comparing a
coefficient against `_Number(0)` by identity silently fails for an exact zero, because it is
a different type — compare through the widening pattern instead.


#### Where exact matrices live, and why there is no second dense type

`core._MatrixValue` holds a private `Array[Double]` and has to keep it — the block-tiled
multiply, the QR iteration and Gram–Schmidt are all `Double` algorithms, and making them
arbitrary-precision would be far slower for no gain, since none of them is exact anyway.

So rather than maintain a parallel exact dense carrier forever, an exactly-written matrix
simply **does not collapse**: `_Matrix.eval` keeps it symbolic when any cell is a `_Rational`,
and `matrix/Exact.scala` operates on that.  The same instinct that put `_Rational` beside
`_Number` instead of widening it, applied one level up.

Two consequences worth knowing before extending this:

- A finished exact matrix is a `Left(_Matrix)` of concrete cells, **not** a `Right`.  Code
  that tests "did this reduce?" with `isRight` will get the wrong answer, and the test suite
  says so explicitly rather than leaving it to be rediscovered.
- The exact `det` and `inv` are **Gaussian elimination**, not the cofactor expansion beside
  them.  That one is `O(n!)` and capped at `MaxSymbolicDim = 6`, which would have made
  "exact matrices" mean "exact matrices up to 6×6, slowly".  Elimination over an exact field
  also needs no pivoting-for-stability — there is no rounding to be unstable about — so the
  pivot search only looks for a non-zero entry.

What still computes in `Double`, by demoting an exact operand rather than losing the
operation: the iterative decompositions (`qr`, `eigen`, `eig`), which cannot be exact, and
`jordan` unless every eigenvalue is rational -- then its Jordan form is exact, blocks included.
`lu` is finite elimination,
so it is exact over the rationals (F_0226, a singular matrix included), and so is `A^n` (F_0227):
`Power` lives in `scalar`, which cannot reach `matrix`, so the rational kernels both need sit in
`core/ExactLinear.scala`.

#### The decision that made it affordable: a widening `_Number`

Adding a new `_Value` has a cost nobody budgets for.  A `_Rational` matches none of the
~108 `case _Number(x)` sites across the library, so on the first end-to-end run **eleven
features silently stopped working in exact mode** — matrix literals no longer collapsed,
`integral`, `limit`, `step`, the fuzzy membership curves and `derive`'s own power rule all
fell through to their symbolic fallbacks.  Nothing crashed; the answers just quietly got
worse, which is the failure mode worth fearing.

The fix is one extractor.  `core._Number.unapply` replaces the synthesized case-class one
and matches a `_Rational` as well, reading it as a `Double`:

```scala
def unapply(e: _Expression): Option[Double] = e match
  case n: _Number   => Some(n.d)
  case r: _Rational => Some(r.toDouble)
  case s: _Surd     => Some(s.toDouble)
  case b: _Based    => Some(b.value)
  case _            => None
```

which establishes the rule:

> `case _Number(x)` means **"reads as the real number `x`"**.  Code that must *preserve*
> exactness matches `case r: _Rational` explicitly — **and must place that case first**.

So float contagion is the default and exactness is opt-in.  That is the safe direction: a
missed opt-in degrades a result to the `Double` behaviour it already had, never produces a
wrong one.  And it cannot disturb existing code at all — outside exact mode no `_Rational` is
ever constructed, so the extra arm is unreachable.

The cost is that ordering became load-bearing in the four arithmetic operations and every
function, which is exactly the kind of invariant that rots.  For the one-argument functions it
is now written once: each evaluates through `_Function.evalUnary`, whose arm order (exact, then
real, dense matrix, complex, symbolic matrix, interval) a new function cannot get wrong.  `ExactModeTest` pins
it from the outside: *turning exact mode on must not make any expression less reducible, and
must not change any number it produces.*  Both bugs above were found by that test, not by
reading the code.


**Why the representation is an in-house `BigInt` pair.**  spire is the intended engine for
*irrationals* (`Real` / `Algebraic`), but its `Rational` normalises to lowest terms on every
construction.  Adopting it as the representation would have settled the reduction question
below by fiat, before it could be measured.

#### The reduction policy, and why it was measured rather than chosen

`gcd` is the expensive step of rational arithmetic; skipping it makes each operation cheaper
but roughly *doubles* operand size.  Which wins is not obvious, so `GcdPolicy` offers three
answers — `Eager` (reduce always, what spire does), `Lazy` (never), `Threshold(bits)` (only
once an operand outgrows a bound) — and the three were benchmarked, with the exit criteria
written down *before* the numbers existed.  Run it with `sbt bench`; the full record is in
`docs/benchmarks/gcd-policy-2026-08.txt`.

The hypothesis under test was **not** "which is faster".  It was: *re-approximation to the
working threshold already caps operand size, so `Eager`'s advantage shrinks as
re-approximation runs more often.*  That is why every workload is swept across working
precisions rather than measured at one.

**The hypothesis held — and then its premise failed.**  At every finite working precision,
`Lazy` stayed within 2–3× of `Eager`'s operand size and was marginally *faster*.  But the
`exact` arm — no re-approximation at all — is not a synthetic control: it is the **normal**
mode for the operations that are closed over the rationals (`Sum`, `Product`, `Ratio`,
integer `Power`, and all of `matrix`), which never need to approximate anything.  There:

| 8×8 Hilbert solve, exact | max operand bits | ms | allocated |
|---|---|---|---|
| `Eager` | 30 | 0.16 | 0.10 MB |
| `Lazy` | **2 497 057** | **757** | **2 650 MB** |
| `Threshold(256)` | 256 | 0.06 | 0.15 MB |

An 83 000× operand-size ratio and a 4 700× slowdown, against an exit criterion that rejected
`Lazy` outright past 4×.  So: **`Threshold` wins, and it is not close.**  It keeps `Lazy`'s
cheapness wherever re-approximation is already bounding growth, and acts as a guard where
nothing else is — note that it beats `Eager` on that row too, because most operations never
reach the bound and skip the `gcd` entirely.

**The bound is coupled to the working precision, which is the subtle part.**  A bound *below*
the operand size a precision implies fires on every operation, making `Threshold` into
`Eager` under another name.  The sweep shows this directly in the deterministic `maxBits`
column: at 30 working digits a 64-bit bound reproduces `Eager`'s operand sizes exactly
(105 and 30 bits), while a 256-bit bound reproduces `Lazy`'s (186 and 75).  Since a
`d`-digit value needs `d·log₂10 ≈ 3.32d` bits and a product of two reaches twice that,
`_Rational.thresholdFor(digits)` uses `max(256, 8·digits)`.  Hard-coding a bound without
reference to the precision would silently give the benefit back.

**Read that benchmark honestly.**  Bit lengths are deterministic and repeat exactly across
runs; the sub-millisecond wall-clock figures carry JIT and scheduler noise of roughly a
factor of two, and the harness is a plain warm-up-and-take-the-minimum loop, not JMH.  The
effects the decision rests on are 100×–4 700× and sit far outside that noise; the 1.0–1.9×
ratios in the finite-precision rows do not, and should not be read as rankings.  This is why
the plan asked for operand size *alongside* time — it is the variable that explains the
wall-clock and predicts precisions that were never measured.

**All three policies are kept**, though only one is the default.  The plan said to delete the
losers, but a policy is one `match` arm each, and deleting them would delete the cross-policy
equality test — which asserts that all three produce *equal values* on every workload, and is
the only thing exercising the `Lazy` path at all.  That test outlives the decision; the
implementations it needs cost twenty lines.

## Code conventions

### `Option` not `null`

`null` must never appear in Scala code.  Wrap nullable Java APIs at the boundary:
`Option(javaMap.get(k))`, `Option(...).getOrElse(...)`.  The IDE's commit inspections fail on
any `null` usage in Scala files.  The rule earns its keep on paths a live run never reaches:
the REPL long read a JLine key map unwrapped, and only a stub could provoke the
crash — an unwrapped `get` is a latent failure whether or not today's callers trigger it, and
degrading (a REPL without Greek chords) beats failing to start.

### `Option` accessors

- Never compare `Option` to `Some(x)` with `==`.  Use `opt.contains(x)`.
- Never call `.get` on an `Option`.  Use `fold`, `map`, `getOrElse`, or pattern matching.
- Never compare `opt == None`.  Use `opt.isEmpty`.

### No redundant conversions

`.toList` on a value already typed as `List` is flagged and fails the push hooks.  Check
the static type before adding any `.toXxx` call.

### Tail recursion and depth

Long recursions over potentially large expression trees should be `@annotation.tailrec`.
Example: `flattenSum` in `Solve.scala` uses an explicit accumulator pattern.  A walker that
cannot be tail-recursive is bounded instead: every tree the library accepts or builds is held
to `core.MaxExpressionDepth = 200`, the depth at which Node's `simplify` was measured to
overflow its [stack](https://en.wikipedia.org/wiki/Stack_overflow) (between 250 and 300).
Depth, not nesting, is what a walker pays for — a flat sum of 300 terms is a 300-deep left
spine.  Measure such a limit with fresh names: `simplify` and `derive` are memoised, so a chain
extending one already walked hits the cache part-way down and flatters the figure.

### Binary compatibility

The published modules are checked by MiMa on every push, so a patch release cannot break a
compiled consumer.  Four habits keep ordinary changes additive:

- **A new parameter is an overload, never a defaulted parameter** on a published method: a
  default changes the method's signature and removes the old one.
- **A new obligation is a trait mixed in, never an abstract member** on a published class.
- **A published record is never widened**: a new field on a case class is a break, so the new
  data arrives as a new node or an accessor beside it (`Session.requestedSampleCount` beside
  `Session.Samples`; `_RidgeRegress` beside `_Regress`).  A set meant to grow is a non-case
  class (`Limits`), so a new member is additive.
- **Moving a top-level `def` or `val` to a differently named file is a binary change in
  Scala 3**: top-level members compile into a synthetic class named after the file
  (`Repl$package`).  Members private to a class or object are invisible to MiMa, so moving them
  is free — read the visibility before costing a split.

### Platform rules (Scala.js)

The library and the REPL run the same source on the JVM and in
[JavaScript](https://en.wikipedia.org/wiki/JavaScript), and must answer the same on both.  The
traps are all of one shape — code that compiles on both platforms and diverges at run time:

- **Render a `Double` through `_Number.render`, never by interpolation.**  Scala.js renders it
  the JavaScript way (`1` for `1.0`, `0.00003` for `3.0E-5`), and naming the Java method does
  not help.  Printed text is what `:save` writes and the round trip re-parses, so this is a
  correctness rule; a test expectation built with `s"${d}"` is platform-dependent too.
- **Never convert a `Double` with `new java.math.BigDecimal(d)`**: Scala.js's emulation answers
  a wrong, positive value for a negative `Double` past about `2⁶³`.  Use
  `_Rational.fromDouble`, which reads the IEEE bits.
- **A [regular expression](https://en.wikipedia.org/wiki/Regular_expression) lookbehind is not
  portable.**  Scala.js refuses one when the pattern is first compiled, at run time, so a
  lookbehind in a shared `val` passes every JVM suite and breaks the browser.  Lookahead is
  fine; do the lookbehind's work outside the pattern.
- **A limit is set by the shallowest or slowest platform, and stays uniform**: stack depths and
  time budgets are measured on Node.  A platform-specific limit would make an expression that
  works on the JVM fail in the browser.
- **Hand-roll what a platform library might not support uniformly**: the share-link encoder
  builds UTF-8 from code points rather than trusting a charset, and `_Surd` has its own integer
  square root because Scala.js has no `BigInteger.sqrt`.
- **A Scala.js test may not assign to a bare global**: the linker's output is strict-mode, where
  that is a `ReferenceError`; go through `globalThis`.
- **A `@main` may not be named after an object in its package** that differs only in case:
  the two class files collide on a case-insensitive file system, and the next compilation fails
  against an object that plainly has the member.

### Comments

Write a comment only when the *why* is non-obvious — a hidden constraint, a mathematical
invariant, a workaround.  Do not describe what the code does (names already do that), and
do not reference the PR or issue number (that belongs in the commit message).

### Issue IDs

Source comments, commit subjects and these pages cite issue IDs — `(issue 2.11)`,
`6.29 Decision A`, `4.L`.  They point into the project's planning files, which are kept in the
maintainer's checkout and **are not published**.  A citation is therefore a provenance marker
rather than a link you can follow: it records that the choice beside it was deliberate and that
the reasoning was written down somewhere.

**An ID is a stable name, never a position.**  It is fixed when an entry is filed and never
changes, because it is quoted in commit subjects and those cannot be rewritten.  That is why
the numbers look unordered in the source — `1.5` sits beside `6.29` and `4.L`, and none of them
imply priority, sequence or age.

Two schemes coexist.  They are textually distinct, so there is never any doubt which is meant:

| Scheme | Form | Applies to |
|---|---|---|
| Legacy | `N.M` (`2.11`, `6.29`), sometimes `N.<letter>` (`4.L`, `4.Q`) | entries filed under the original numbering |
| Current | `F_####` for code, `D_####` for documentation and distribution | everything filed since |

The reason for the change is worth one sentence, because it is the same design instinct the
library applies elsewhere: the legacy IDs shared a namespace with the planning file's own
*section* numbers, so identity and position could collide and an entry could not be
re-prioritised freely.  The opaque form separates the two.  The letter is frozen at creation
and never corrected — a prefix that can be revised is one that can go stale in a commit
subject, which is exactly the failure the scheme exists to avoid.

**In a comment, cite an ID only as provenance for a non-obvious decision.**  The rule above
concerns tracker chatter — `fixes #123`, `see PR 42` — not a pointer to recorded rationale.
`// The zero test must go through polyDegree … (issue 1.5)` earns its citation; a bare
`// TODO: see F_0004` does not.

### Documentation

All public types and `def`s carry a `/** … */` ScalaDoc comment.  The first sentence is a
self-contained synopsis.  Tag every parameter, result, and type parameter.  Cross-reference
with `[[fullyQualified.Name]]`, put a package's overview on an empty `package object` in its
`package.scala`, and keep `sbt doc` free of warnings.

---

## How to add a new AST node

Follow these steps using the hyperbolic sine, `Sinh`, as a worked example.

### Step 1 — Define the case class

A one-argument function goes in `scalar/_Function.scala`, extends `_Function`, mixes in
`NamedFunction` (which supplies `toString` as `name(arg)`), and evaluates through `evalUnary`:

```scala
/** The hyperbolic sine `sinh(e)`.  Entire; accepts `_MatrixValue` and `_Complex` arguments. */
case class Sinh(e: _Expression) extends _Function with NamedFunction:
  override def name: String = "sinh"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = Sinh(c.head)

  /** Entire; its rational zero is built exact. */
  override protected def exactKernel: Option[_Rational => Option[Real]] =
    Some(r => Some(if r.isZero then Real.zero else sinhR(r)))

  override def eval(env: Environment): Either[_Expression, _Value] =
    evalUnary(e, env)(x => realAny(math.sinh(x)), _Complex.sinhc)
```

`evalUnary` takes the real kernel (`None` where the function is undefined, so the node stays
unevaluated), an optional complex kernel and an optional exact arm, and supplies the rest: an
exact argument goes to the exact arm or to `exactKernel` at the working precision **before** the
real arm (the widening-extractor rule), a dense matrix is mapped element-wise, a symbolic matrix
cell by cell, an interval through `core._Interval` where it has a rule.  Further hooks —
`surdKernel`, `constantValue` — are concrete members with empty defaults, so a node overrides
only what it has.  A node of another shape (a binder, several arguments, a matrix result)
extends `_Expression` or `_Functional` directly and writes its own `eval`; the unit step
`_Heaviside` in `core` is such a hand-written node.

### Step 2 — Add a parser rule

In `Parser.scala`, add an alternative to the `function` production and the word to
`ReservedWords` (see [The parser](#the-parser)):

```scala
"sinh("  ~> guardedExpr <~ ")"   ^^ Sinh.apply   |
```

### Step 3 — Handle it in algorithm modules

Each algorithm needs a case for the new node.  If not handled, the node is returned
unchanged (fixpoint = stays symbolic).

- `Simplify.scala` — add constant-folding / identity rules.
- `Derive.scala` — add the derivative rule (e.g. `_Heaviside` → `_DiracDelta` if that exists).
- `IntegralRules.scala` — add the antiderivative as a table rule (preferred), or a compiled
  arm in `Integrate.scala` when it needs a recursion or an algorithm.
- `Compile.scala` — add a compilation rule if numeric sampling should work.
- `scalar/Domain.scala` — the function's domain requirement, if it has one, so `domain` and
  `differentiable` report it.
- `latex/ToLatex.scala` — its notation; without a rule it falls back to `\mathrm{…}`, correct
  but plain.
- `cli.Conventional` — only if the node prints infix without its own brackets.
- `docs/src/cheatsheet.md` — a row, whose *Result* cell `docs/test` executes.

### Step 4 — Add tests

Add test cases to the most relevant test file.  For a new function the usual coverage is:
- Constant-folding (each branch of `eval`, the exact arm included)
- Symbolic round-trip (`parse → toString → parse`)
- Derivative (if defined)
- Integral (if defined)
- Sampling (if compilable)

The suites run on the JVM and on Node, so a platform divergence fails there rather than in a
browser.  A case that drives a `Session` goes in `repl/src/test`.

---

## How to add a new integration rule

There are two places a rule can go, and the choice matters.

**Prefer the data-driven table** (`IntegralRules.scala`): a `RewriteRule` needs no change to
any `match`, gains the linear-argument chain rule for free, and is verified automatically by
the differentiate-back harness in `IntegralTableTest`.  Write a compiled arm only when the
rule cannot be expressed as one shape — a *recursion* on an exponent (the power reductions)
or an algorithm (the rational and substitution tiers).

**Never write both.**  A table entry that restates a compiled fact can never fire — the
compiled tier closes it first — so it is only a second definition free to drift out of step.

To add a compiled arm, `integrateImpl` in `Integrate.scala` is the `match` over expression
shapes:

1. Identify where in the match block to insert it (rules are tried top-to-bottom; more
   specific patterns must come before general ones).
2. Write the pattern:

   ```scala
   case MyNode(inner) =>
     linearSlope(inner, v) match
       case None    => _Integral(e, v)   // not a linear inner argument — stay symbolic
       case Some(a) =>
         // build the antiderivative from the slope a and return it
         ???
   ```

3. If the new rule delegates to `integrate` recursively, ensure it makes progress (reduces
   the expression in some way) to avoid infinite recursion.
4. Add the rule to `IndefiniteIntegrationTest.scala`.

For rational-function shapes, the existing `integrateRational` helper
(`IntegrateRational.scala`) handles the long-division + partial-fractions pipeline; hook into
it rather than duplicating the logic.  A new *tier* (as opposed to a rule) belongs in the
`orElse` chain in `resolve`, after the tiers it should not pre-empt.

---

## How to add a new domain package

Follow the `matrix` or `transform` package as a template.

1. Create `core/src/main/scala/<name>/` and `core/src/test/scala/<name>/`.  A new domain
   belongs to the **library** module; only the `cli` package lives in `repl/`.
2. Add a `package.scala` with the package-level ScalaDoc.
3. Use the chained package declaration — shown here for a package named `mydomain`:

   ```scala
   package it.grypho.scala.leonardo
   package mydomain
   ```

4. Import `core.*` and any other packages the new domain depends on (following the
   layering DAG — never import a package that is at the same level or above in the graph).
5. Register the new test suite in `build.sbt` if needed (currently discovered automatically).
6. Add the package to `parser/Parser.scala` so the grammar covers the new nodes.
7. Wire the new AST nodes into `Session.execute` in `cli/Repl.scala` if REPL display needs
   special handling.
8. Update `docs/structure.puml` (then `sbt puml` and `sbt graphml`), `docs/src/architecture.md`,
   `docs/src/features.md` and the cheat sheet.

---

## Test conventions

**`sbt test` needs the 3 GB heap that `.jvmopts` gives the launcher**: the Scala.js linker
builds the `coreJS` and `replModuleJS` test bundles in parallel and runs out of memory at the
default heap.  The file is read on every platform, CI included, so no workflow sets memory of
its own.

Tests use `AnyFlatSpec` + `BeforeAndAfter`.  Test files mirror the main source layout under
`core/src/test/scala/` — or `repl/src/test/scala/` when the test drives `cli.Session`, since
the library module cannot see the `cli` package.  A `testOnly` glob selects by *package* and
runs across both modules, so a domain glob picks up both halves.

```scala
package it.grypho.scala.leonardo
package scalar

import core.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.BeforeAndAfter

class MyFeatureTest extends AnyFlatSpec with BeforeAndAfter:

  val x = _Variable("x")

  "eval" should "resolve a bound variable to its value" in
  {
    val env    = Environment(variables = Map("x" -> _Number(2.0)))
    val result = x.eval(env)
    assert(result == Right(_Number(2.0)))
  }
```

### Assert mathematical bounds, not magic tolerances

When a numeric result is approximate, assert against the **bound the mathematics
guarantees** rather than a hand-picked constant.  A tolerance someone chose says nothing
about why the residual is the size it is, and it fails for the wrong reason the moment an
order or a sample count changes.

```scala
// weak: 1e-6 is arbitrary, and this FAILS for a correct order-7 series at x = 1
assert(math.abs(series - math.sin(at)) < 1e-6)

// strong: sin is alternating with decreasing terms, so the error is bounded by the
// first omitted term. Self-explaining, and sharper.
val bound = math.pow(at, 9) / (1 to 9).product
assert(math.abs(series - math.sin(at)) <= bound + 1e-12)
```

Useful bounds: the **first omitted term** for an alternating series with decreasing
terms, the **Lagrange remainder** `e^a·a^(n+1)/(n+1)!` for `exp` on `[0, a]`, and
**Vieta's formulas** for polynomial roots.  Where no bound exists, prefer a *relative*
claim ("raising the order buys at least six decades") over an absolute one.

This is not hypothetical: three first-draft assertions in `SeriesTest` failed while the
implementation was correct — the residuals were exactly the truncation error.

Run a single suite:
```
sbt "testOnly it.grypho.scala.leonardo.scalar.MyFeatureTest"
```

Run a domain:
```
sbt "testOnly it.grypho.scala.leonardo.scalar.*"
```

Run all:
```
sbt test
```

For numeric results, use a tolerance:
```scala
assert(math.abs(result - expected) < 1e-4)
```

---

## Build system

The project uses sbt 2.1.4 (sbt 2 since F_0355; it was 1.13.1 before), so the build files compile as
Scala 3 and every plugin is its `_sbt2_3` artifact.  The version number is derived from git tags via
`sbt-dynver` — do not hardcode it.

Four sbt 2 behaviours shape the build and the workflows:

- **`%%` reads the project's platform**, so a Scala.js project resolves `_sjs1_3` with it; the
  `%%%` of sbt-platform-deps is gone.
- **Every project's output goes under the root's `target/out/<platform>/scala-<version>/<name>`**,
  so two projects may not share a name (the aggregate is `leonardo-cas`, beside core's
  `Leonardo`), and every path something outside sbt reads is spelled from the project's base
  directory instead: `web/target/app`, `target/scala-<version>/api`, the MCP jar under
  `mcp/target/scala-<version>/`.
- **A bare setting in `build.sbt` reaches every subproject**, so a task meant for one project is
  set in that project's settings (`checkPomIsolation` on `root`), and a side-effecting task is
  `Def.uncached`.
- **The runner talks to a background server by default**, so every workflow calls
  `sbt --server`, each call its own sbt as before, and several commands go in one quoted
  string (`sbt --server "web/test; app"`); `sbt a b` is refused.

Key build file sections:

| Section | Purpose |
|---|---|
| `ThisBuild / scalacOptions` | `-explain`, `-deprecation`, `-feature`, `-Wconf:src=.*package\\.scala:silent`.  `ThisBuild`-scoped so every module gets them; a bare `scalacOptions ++=` would reach the root aggregate only |
| `lazy val JdkFloor` | `25`, emitted as `-release 25` on every published JVM module and pinned by `ClassFileVersionTest` (class-file major 69) in each.  **A class-file version is a break MiMa cannot see**, so moving the floor costs at least a minor release and a CHANGELOG line |
| `lazy val core` | The library — everything but `cli`.  Publishes as `it.grypho:leonardo`.  Depends on `scala-parser-combinators` 2.5.0 and `spire` 0.18.0; compiled for the JDK 25 floor |
| `lazy val replModule` | The REPL — the `cli` package and `Main.scala`.  Publishes as `it.grypho:leonardo-repl`.  The only module that depends on `jline` |
| `lazy val mcp` | The MCP server over `replModuleJVM`, JVM only.  Publishes as `it.grypho:leonardo-mcp`.  The only module that depends on the MCP Java SDK (and its Jackson/Reactor stack); `mcp/assembly` (sbt-assembly) builds the runnable `leonardo-mcp-<version>.jar`, with `META-INF/services` concatenated because the SDK finds its JSON mapper through `ServiceLoader` |
| `lazy val docs` | Runs mdoc; `publish / skip := true`.  Separate because `MdocPlugin` adds `org.scalameta:mdoc` to the enabled project's `libraryDependencies`, from where it reaches the published POM |
| `lazy val tools` | The repository's own guards (F_0027); `publish / skip := true`, not aggregated, and **forked** — a guard's answer is its exit code, and `sys.exit` in sbt's own JVM would end the session mid-`checks` |
| `lazy val benchmarks` | The JMH benchmarks of the hot paths, in `bench/` (F_0510); JVM only, `publish / skip := true`, **not aggregated**.  `sbt jmh` runs them all in about seven minutes, `sbt "jmh Minimize"` those a pattern names, and JMH's own options follow.  `ci.yml` only compiles them: a timing on a shared runner decides nothing |
| `lazy val web` | The browser front end; Scala.js only, `publish / skip := true`, **not aggregated** — linking a bundle on every `sbt test` would put front-end work in the path of every library change, so `web/test` is named explicitly by `ci.yml` |
| `lazy val root` | Pure aggregate over the five (`coreJVM`, `coreJS`, `replModuleJVM`, `replModuleJS`, `mcp`); publishes nothing |
| `sbt checks` | Every repository guard in one sbt boot; what `ci.yml` runs.  Its last step, `checkPomIsolation`, fails if the generated POM of `leonardo` or `leonardo-repl` names any of the MCP server's dependencies — the check is the POM, not the settings |
| `sbt app` | Links the browser REPL and assembles `web/target/app/` — `index.html`, `main.js`, `Banner.svg` (copied from `docs/src`, so the page and the docs site carry one logo), `vendor/` — the directory `pages.yml` deploys to `/app` and anyone can serve as-is |
| `sbt site` | Runs `puml` + `docs/mdoc` + `unidoc` + `injectApiStyles` for the full docs site |
| `sbt doc` | Per-module Scaladoc — what `packageDoc` publishes as the `-javadoc.jar` |
| `sbt unidoc` | One combined API across the published modules → `target/scala-<version>/api`; this is what the site publishes, and what keeps `cli` in the reference |
| `sbt mimaReportBinaryIssues` | Checks the three published modules against `mimaBaseline` (currently `3.9.1`).  `versionScheme := early-semver` *promises* binary compatibility across a patch release; this is what enforces it.  Bump the baseline in a **separate commit once the release resolves from Central** -- a baseline naming a version Central does not serve yet turns `ci.yml` red; declare an intentional break in `mimaBinaryIssueFilters` **with a comment** |

The `-Wconf:src=.*package\\.scala:silent` option suppresses the "No class, trait or object
defined" structural warning for pure package-doc stub files.

The public docs site is hosted on GitHub Pages (Just the Docs theme) and rebuilt
automatically by `.github/workflows/pages.yml` on every push to `main`.  Prose pages go in
`docs/src/` with Jekyll front matter (`title`, `nav_order`).  The `mdoc` plugin verifies
all ` ```scala mdoc ``` ` code blocks in the docs.

### The app is a build artifact, not a workflow step

`sbt app` assembles the browser REPL into `web/target/app/`; the Pages workflow copies that
directory and adds nothing to it, `release.yml` zips it onto every GitHub Release as
`leonardo-app-<version>.zip` (~1.8 MB), and `app-bundle.yml` uploads it as a workflow artifact
on request.  The same release job also builds `mcp/assembly` and attaches the MCP server's
runnable `leonardo-mcp-<version>.jar` beside the zip, so every Release carries two assets.  **One task, three consumers**, differing only in *which* build a reader can
obtain — the live one, a tagged one, or any commit — never in what the app is.

`ci.yml` runs `sbt --server "web/test; app"` on every push, so the task all three depend on is covered by
the ordinary build rather than first exercised at a deploy, a tag or a manual dispatch.  The layout used to exist **only** as four `cp` lines inside
`pages.yml`, which made obtaining the app a matter of reading a workflow and repeating it by
hand — and left no way for a change in one to reach the other.

The app carries no absolute URL: `index.html` references `main.js` and `vendor/` relatively and
the share link is built from `location.href` at runtime, so the assembled directory runs from
any origin, a local folder included.  Two consequences follow.  **`localStorage` is
per-origin**, so a `:save`d session belongs to the origin it was saved at and does not travel
with the files.  And the task depends on `fullLinkJSOutput` rather than globbing
`web/target/scala-*/leonardo-web-opt`: the build knows where the linker wrote, so the Scala
version is spelled nowhere — the rule `CheckScalaVersion` enforces under `.github/`, here
satisfied by construction.

The site's Ruby gems are resolved from `docs/Gemfile`.  To refresh the lockfile, run the
**`Generate docs/Gemfile.lock`** workflow from the Actions tab and commit the artifact it
uploads.  It exists as a workflow rather than as a local command for one reason worth
knowing: bundler refuses a lockfile that does not list the running platform, so a lock
generated on a Windows or macOS machine fails *every* Pages deploy on the Ubuntu runner.
Generating it on the runner removes that failure mode instead of relying on anyone
remembering `--add-platform x86_64-linux`.

### Vendoring a browser asset

The page's third-party JavaScript is **vendored, never loaded from a CDN**: the page then has
no third-party origin, works offline, and cannot break when someone else's CDN does — which
for a page whose selling point is that no user data leaves the browser is a promise worth
keeping literal.  Three things go with each one, and a missing one is the failure mode:

1. the files under `web/vendor/`, with **only the parts that are used** — MathLive is the
   full build because the page has a math editor, but its 232 KB of keyboard sounds are left
   out (`soundsDirectory = null`), and Plotly is the `cartesian` distribution;
2. a `NOTICE` entry reproducing the licence and recording the **SHA-256** and the source URL,
   so the bytes can be checked against upstream later;
3. a line in `pages.yml`'s *Verify the deployed app is complete* step, because the failure
   mode here is a page that loads, renders its chrome and silently does nothing.

**Check what a distribution drags in before vendoring it.**  MathLive declares
`@cortex-js/compute-engine` as a dependency; its distribution builds do not bundle it — they
look it up on `globalThis` and decline the MathJSON conversions when absent — but that had to
be *read out of the bundle*, not assumed from the manifest, because shipping a second computer
algebra system inside a page whose purpose is the first one would be absurd.

### One-time repairs need standing guards

Eight guards exist because a one-time sweep of a decaying condition does not stay swept.
They live in the `tools` project and run as `sbt checks` — one sbt boot for all eight, and the
same command CI runs:

| Guard | Protects |
|---|---|
| `FixMojibake --check` | the UTF-8 sources against reintroduced cp1252 mojibake |
| `CheckCharset` | against bad repairs landing in an unrelated script |
| `CheckActionPins` | every workflow `uses:`, and the site's Jekyll `remote_theme:`, naming a commit SHA, not a tag or branch |
| `CheckScalaVersion` | no file under `.github/` spelling the Scala version |
| `CheckDocLinks` | every relative link and asset under `docs/src` resolving, in the right case (mdoc only warns) |
| `CheckCsp` | `web/index.html`'s Content-Security-Policy and the hashes of its inline scripts staying in step |
| `PumlGraph --check` | `docs/structure.puml` reading as a graph, and the committed GraphML copies (Gephi, yEd) matching it |
| `CheckReservedWords` | every call word of the grammar being in `Parser.ReservedWords` |

**What the encoding guards scan is a constant, not an argument list.**  `Files.GuardedRoots`
names every tree and file the two of them cover, and both default to it when given no paths —
so `sbt checks` passes none, the suite reads the same constant, and there is one answer to
"which files are guarded?".  It was three answers until F_0028, all of them saying
`core/src repl/src web/src tools/src docs`, which missed the four `CrossType.Pure` platform
trees (`core/jvm-src`, `core/js-src`, `repl/jvm-src`, `repl/js-src` — real sources, including
`Terminal.scala` and `DoubleRender.scala`), the build definition and the root documents.  The
list mixes trees with single files freely, because `walk` returns a named file as itself —
which is how the extensionless `NOTICE` is reached — and answers a missing root with nothing,
which is how the untracked `ToDo.md` / `Done.md` / `DesignNotes.md` can be listed although no
CI checkout has them.  **Add a new source tree here when you add one**, or its files are
guarded by nothing.

**A program committed to this repository is written in Scala unless it strictly cannot be**
(the rule, set 2026-09-20).  A temporary script in any language is fine and belongs in the
gitignored `.claudetools`.  These four were Python; porting them cost no new toolchain, since
the JDK and sbt are installed in every CI job, and it bought what a loose script could not
have: they are compiled, and they are tested — `FixMojibake`, the subtlest of them, previously
had every invariant asserted only by prose in its own docstring.  The one exception is
`.github/scripts/check-web-app.js`, reduced to proving that the *linked* bundle starts, which
is the single property a Scala suite cannot reach.

The fourth is the one with evidence rather than foresight behind it.  The build output
directory carries the Scala version, so a path such as `web/target/scala-3.3.8/…` spells it —
and Scala Steward's bump branch must then edit that file, which for a workflow means the push
is refused for want of the `workflow` PAT scope and the whole run fails.  **That bump has since
happened**: Steward moved the build 3.3.6 → 3.3.8 on 2026-09-22, inside a group labelled "patch
updates", and the workflows were untouched because the glob was already there.  `pages.yml` removed
its literal and wrote the incident above the glob that replaced it; `ci.yml` kept the same
literal regardless.  The condition had already decayed while the explanation sat three files
away, which is precisely what a comment cannot prevent and a check can.  Use a glob
(`web/target/scala-*/…`) or a directory scan; a build produces exactly one such directory.
Best of all, avoid needing one: since F_0042 `ci.yml` reads `web/target/app/main.js`, the fixed
path `sbt app` assembles, so it spells no version and the guard has nothing to police there.

**A guard must be clean of its own rules — in prose as much as in code.**  `FixMojibake.Lossy`
builds its damaged sequences from code points rather than writing them, because the table *is*
mojibake and the file is a `.scala` the charset guard scans.  Widening the roots to the root
documents found the same trap in prose: `Done.md`'s account of issue 2.8 quoted the damaged
sequences and the Hebrew letter literally as examples, so the *documentation* of the repair
failed the guard.  They are named there now (`‹a-circumflex›‹euro›‹quote›`), which reads no
worse and scans clean.  Expect this whenever a guard's reach grows: the first thing a widened
scanner finds is usually the description of what it is looking for.

The pattern generalises past these three.  When a fix consists of bringing many sites into
line — an encoding, a pinning convention, an import rule — the fix itself is the easy half;
what keeps it true is a check that fails the next divergence.  Without one the condition
decays quietly and the next person finds no evidence that it was ever deliberate.

### Dependency updates and dependency alerts are different things

Both are automated here, by different machinery, and conflating them leaves a real gap — which
is what D_0030 found.

**Updates** are Scala Steward's (`.scala-steward.conf`, weekly pull requests) for the sbt
dependencies, and Dependabot's (`.github/dependabot.yml`) for the pinned action SHAs and the
docs site's gems.  Steward proposes what is **newer**.  It says nothing about what is
*vulnerable*, and `spire` sits on its `updates.ignore` list unconditionally, pinned for a reason
that still holds — so a security release of it would have been skipped in silence.
(`scala-parser-combinators` sat beside it until the JDK floor that held it at 2.4.0 rose to 25.)
`scala-library` is ignored too: Steward reads it off sbt's own runtime, not off any module.  Four
lines are **pinned** (`updates.pin`, which still lets the updates inside the line through):
`scala3-library` to 3.3 LTS, `jline` to 3, sbt to 1, and Jackson to the 3.2 line the MCP SDK is
built against, since the MCP module overrides the SDK's own Jackson (it carried advisories) and a
jump of line would run ahead of the SDK.

**Alerts** come from the dependency graph.  `dependency-graph.yml` submits the sbt graph to
GitHub on any push that touches `build.sbt` or `project/**`, which switches Dependabot alerts
on for the Maven tree.  No pull request, no opinion about versions, and no pin is overridden:
an advisory against a deliberately pinned dependency simply becomes **visible**.

Two details worth keeping.  It is a **separate workflow** because submission needs
`contents: write`, while `ci.yml` is `contents: read` and also runs on pull requests from
forks, whose tokens are read-only — the same privilege split `release.yml` makes internally.
And it submits **everything**, with no `modules-ignore`: narrowing it to the published modules
would mean a hand-maintained list of exclusions that a new module must be remembered into,
which is the drift `Files.GuardedRoots` exists to prevent.

---

## Releasing

A release is a tag and nothing else: `git tag N.N.N && git push origin N.N.N` triggers
`.github/workflows/release.yml`, and sbt-dynver derives the version from the tag, so the tag and
the artifacts cannot disagree.  In order:

1. **Write the release's section in `CHANGELOG.md` first**, as `## <version>` or
   `## <version> - <date>`.  `release.yml` reads the file at the tagged commit; a missing section
   degrades to auto-generated notes, since by then the artifacts are already on Central.
2. **Pick the number from MiMa's verdict**, not in advance: `sbt mimaReportBinaryIssues` green
   means the release may be a patch ([semantic versioning](https://en.wikipedia.org/wiki/Software_versioning#Semantic_versioning),
   `early-semver`); an intended break means a minor, with its reason filed in
   `mimaBinaryIssueFilters`.  Moving the JDK floor is a break MiMa cannot see and costs at least a
   minor too.
3. **Update the version in `README.md` by hand** — it hardcodes it in three places, the one site
   that can drift; `getting-started.md` uses `@VERSION@`.
4. Run `sbt osvPlugins` by hand, which asks osv.dev about the build's own plugin tree (never run
   in CI).
5. Tag and push.  `release.yml` publishes the three modules to Maven Central, then a separate job
   with no access to the signing key creates the GitHub Release from the changelog section and
   attaches `leonardo-app-<version>.zip` (the browser REPL) and `leonardo-mcp-<version>.jar`.
6. **Once the release resolves from Central, bump `mimaBaseline` in `build.sbt` in a separate
   commit** — a baseline naming a version Central does not serve yet turns `ci.yml` red.

**A maintenance release is cut from a branch** `release/<major>.<minor>.x`, created at the last
release's tag: tag the release on that branch, then **merge** the branch into `main` (a merge,
not a cherry-pick, so later patches merge the same way).  `pages.yml` deploys from `main` only,
so a branch release reaches Central and its GitHub Release but not the site until the merge.
