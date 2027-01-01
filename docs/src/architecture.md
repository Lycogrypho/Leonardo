---
title: Architecture
nav_order: 15
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Architecture
<div style="clear:both"></div>

Leonardo is a [computer algebra system](https://en.wikipedia.org/wiki/Computer_algebra_system)
built as a layered set of packages over one [abstract syntax
tree](https://en.wikipedia.org/wiki/Abstract_syntax_tree). Dependencies point inward: every domain
package imports `core` and `scalar`, the parser and the LaTeX renderer sit above all of them, and
the two front ends sit above the parser.

```
  mcp       the MCP server, over the REPL                it.grypho:leonardo-mcp (JVM)
   │
  cli       Session, the REPL, the browser's engine      it.grypho:leonardo-repl
   │
  parser    latex                                        ┐
   │                                                     │
  matrix    equation   transform  ode       logic        │
  probability          statistics domain    vector       │ it.grypho:leonardo
  optimize  control    numbertheory                      │
   │                                                     │
  scalar    algebra, calculus, series, limits, roots     │
   │                                                     │
  core      _Expression, the value types, Environment    ┘
```

The picture is a simplification, and the edges it hides are all one-way:

| Package | Imports, beyond `core` and `scalar` |
|---|---|
| `matrix`, `ode`, `logic` | nothing |
| `equation` | `matrix`, `logic` (an inequality's answer is an `or` of relations) |
| `transform`, `vector` | `matrix` (a transform of samples has complex cells; a vector field is an n×1 matrix) |
| `numbertheory` | `matrix` (a list of answers is a row) |
| `probability` | `equation`, `logic` (`prob(X < 2)` reads a relation) |
| `statistics` | `matrix`, `probability` |
| `domain` | `matrix`, `equation`, `logic` (it renders the analysis into relations) |
| `optimize` | `matrix`, `equation`, `vector`, `logic` |
| `control` | `matrix`, `transform`, `vector`, `statistics`, `optimize` — a leaf that only `parser` imports |
| `latex` | `transform`, `matrix` |
| `parser` | every domain |

The invariants hold everywhere: `core` imports no other package; `parser` and `latex` are
imported only by `cli`; `cli` is imported only by `mcp`; nothing imports `mcp`; `logic` never
imports `equation` and `probability` never imports `statistics`, which is what keeps the edges
into them acyclic. **One edge breaks the [directed acyclic
graph](https://en.wikipedia.org/wiki/Directed_acyclic_graph)**: `scalar`'s `tabulate` returns its
terms as a `matrix._Matrix` row while `matrix` imports `scalar`. The two packages compile in one
module, so the compiler accepts the cycle; it is a recorded exception, not a precedent.

The layering forces two arrangements that recur. **A lower layer that needs a higher one's
behaviour has it injected**: `logic.simplifyLogic` takes the scalar simplifier as a parameter,
and the REPL supplies it. **A lower layer that must answer in a higher one's nodes returns a
neutral result**: the domain analysis lives in `scalar`, so `integrate` and `limit` can consult
it, and returns a `DomainSet`; the `domain` package renders that into `_Comparison`, `and` and
`or`, because a relation node lives in `equation`, which `scalar` cannot import.

`latex` sits in the top band for a reason worth stating: **a renderer that must match on
`scalar.Sin` and `matrix._Matrix` cannot live in `core`**, which imports no domain. So a
domain-aware renderer sits *above* everything, as `parser` does, or is *distributed across* the
nodes, as `toString` is — there is no third place, which is why a `toLatex` extension beside
`toExpression` sounds obvious and is impossible.

## Modules

That layering is also the **artifact** boundary. Because only the front ends import `cli`, it can
be published separately — and it is, so that a library consumer never resolves JLine. The MCP
server sits one layer further out, over the REPL, for the same reason: its protocol stack must
reach no one who only wants the library.

| Artifact | Contains | Extra dependencies |
|---|---|---|
| `it.grypho:leonardo` | Every package except `cli` (sources in `core/`) | `scala-parser-combinators`, `spire` |
| `it.grypho:leonardo-repl` | `cli` (sources in `repl/`); depends on `leonardo` | `jline` (JVM only) |
| `it.grypho:leonardo-mcp` | The [MCP server](mcp.md) (sources in `mcp/`); depends on `leonardo-repl`; JVM only | the MCP Java SDK with its Jackson and Reactor stack, `slf4j-simple` |

The first two are on [Maven Central](https://en.wikipedia.org/wiki/Apache_Maven) since 3.7.1,
`leonardo-mcp` since 3.9.0, the current release. 3.9.0 also brought the **JDK floor of 25**: every
published module is compiled with `-release 25` (class-file major 69), pinned by a
`ClassFileVersionTest` in each, where 3.8.3 and earlier were Java 8 bytecode. A class-file version is
a break no signature check can see, which is why 3.9.0 is a minor release. The build checks the generated POMs on every run (`sbt checks`), so neither
`leonardo` nor `leonardo-repl` can come to name the MCP server's dependencies by accident; the
check reads the POM, not the settings, because the POM is what a consumer resolves.

Four more sbt projects publish nothing: `docs` (mdoc and the lesson helper; separate because the
mdoc plugin would otherwise reach the published POM), `web` (the browser front end), `tools` (the
repository's guards) and the `root` aggregate.

The split cost no code change, which is the practical dividend of the layering rule: `cli`
being a package nothing in the library imports is exactly what made it detachable. It also left
the library free of any terminal dependency — the one thing that would have blocked a
[JavaScript](https://en.wikipedia.org/wiki/JavaScript) cross-build.

**Binary compatibility is checked, not promised.** The build declares `early-semver`
([semantic versioning](https://en.wikipedia.org/wiki/Software_versioning#Semantic_versioning)
with the 0.x refinement), and MiMa compares `leonardo` and `leonardo-repl` against the last
release on every push, so a patch release stays
[binary-compatible](https://en.wikipedia.org/wiki/Binary-code_compatibility) by construction.
That constraint shapes the published API in ways a reader may notice: a new behaviour on an
existing class arrives as a mixed-in trait (`NamedFunction`) rather than an abstract member, a
new option as an overload rather than a defaulted parameter, a growing set as a non-case class
(`Limits`) so a new member is additive, and a published record (`Session.Samples`, `_Regress`)
is never widened — a new node or accessor appears beside it.

## Running off the JVM

The library and the REPL **cross-build for Scala.js** (the MCP server is a
[JVM](https://en.wikipedia.org/wiki/Java_virtual_machine) process and does not), and their
suites run on [Node.js](https://en.wikipedia.org/wiki/Node.js) as well as the JVM: every case
except the few that need real threads, a class file, JLine or the file system (`sbt coreJS/test`
and `sbt replModuleJS/test` run them). The port needed two platform-specific files in the
library and four in the REPL; everything else is the same source.

| Platform-specific | Why |
|---|---|
| Parallel block dispatch | the JVM runs a block kernel's disjoint slices on a parallel stream; Scala.js runs them in order, with identical results |
| `Double` rendering | Scala.js renders a `Double` the JavaScript way — `1` for `1.0`, `0.00003` for `3.0E-5` |
| JLine read loop, highlighter, the `Main` demo | a terminal line editor has no meaning in a browser |
| `:save` / `:load` storage | files on the JVM, [`localStorage`](https://en.wikipedia.org/wiki/Web_storage) in a browser — **the same commands either way** |

The interesting part is what did *not* need changing. `Session` — the entire REPL behaviour,
including command parsing, display and session scripts — is untouched, because
`Session.execute`, `Session.script` and `Session.load` were already pure string in / string
out. The file system was the only JVM-bound part of `:save`, and it never lived inside
`Session`.

**The library must answer the same on every platform**, and four rules keep it so:

- **A `Double` reaches text through `_Number.render`, never by interpolation.** The printed form
  is what `:save` writes and the round trip re-parses, so a bare `s"$d"` would make the browser
  save a different dialect. Converting a `Double` with `new java.math.BigDecimal(d)` is avoided
  for the same reason: Scala.js answers a wrong value for a large negative one.
- **A stack-depth limit is set by the shallowest platform and is uniform.** Node's stack is far
  shallower than the JVM's, so the parser's nesting limit and the depth every accepted or built
  tree is held to (`core.MaxExpressionDepth = 200`) were measured there. Two limits would mean an
  expression that parses on the JVM fails in the browser.
- **A time budget is measured on the slowest platform**, for the same reason: a frozen browser
  tab cannot be interrupted.
- **A regular-expression lookbehind is not portable**: Scala.js refuses one when the pattern is
  first compiled, at run time, so the work a lookbehind would do is done outside the pattern.

Nothing Scala.js is published: the cross-build exists to prove the library runs in a browser and
to keep that true, since CI runs the JavaScript suites on every push.

## The browser front end

The `web` project is the page itself. It is Scala.js only, publishes nothing, and is kept out of
the root aggregate so that linking a bundle is never in the path of an ordinary library change;
CI names it explicitly instead. It is deployed at
[https://lycogrypho.github.io/Leonardo/app/](https://lycogrypho.github.io/Leonardo/app/).

**It is almost entirely not there**, which is the point. `Session.step` already dispatches
every command on both platforms, so the page is a text box, a transcript and a history ring.
Only two things are genuinely browser-only: the drawing commands (`plot`, `points`, `bode`,
`nyquist`, `rlocus`, `hist`, `curve`, `arrows`, `polygon`), which a terminal cannot honour, and
the shareable link. A figure is data before it is a picture, so the same lines also render as
an SVG image ahead of time (`Session.figure`), byte-identical on both platforms, which is how
the lessons show their figures.

The settings panel is the same argument again. It is generated from `Session.settings` — the
`(command, argument)` pairs `:save` already writes — and a changed control issues the command
a user would have typed, so the panel holds no state and there is nothing for it to disagree
with. Typing `latex on` at the prompt moves the checkbox, because the fields are refreshed
from the session after every line rather than tracked alongside it.

| Weight over the wire | |
|---|---|
| Leonardo, the whole CAS | 7.27 MB raw, **957 KB [gzipped](https://en.wikipedia.org/wiki/Gzip)** (measured 2026-11-01) |
| Plotly (`cartesian` distribution, vendored) | 1.36 MB raw, **436 KB gzipped** |
| MathLive (full build, with the math editor, vendored) | 845 KB raw, **228 KB gzipped** |
| The KaTeX maths fonts | 254 KB, fetched **only when a formula or the editor needs them** |

About 1.6 MB on a first visit for a computer algebra system with interactive plotting and
typeset output, then nothing: the files are cached, and a session never fetches another script.
The CAS has doubled since the first measurement (3.46 MB raw, 475 KB gzipped) as the library
grew; one download of that size is still no reason for module splitting or lazy loading, which
would add a second request at the moment a user first types a command.

**MathLive's full build is vendored**, because the page has a math editor: the `<math-field>`
element and the conversion functions the typesetting uses come in one file (it replaced the
render-only build, 111 KB gzipped, when the editor arrived). Its 232 KB of keyboard sounds are
not shipped, by decision. It bundles no second CAS: `@cortex-js/compute-engine` is looked up on
`globalThis` and its conversions simply decline when it is absent.

**Plotting adopts no Scala dependency.** Plotly's input is plain JSON, so the facade is a
string builder — pure, and therefore unit-tested without a browser. The one line of it that
chose Plotly over Vega-Lite is `scaleanchor`: a Nyquist diagram, a pole-zero map or a
two-element vector drawn as a point is *geometry*, and on unequal axes the unit circle becomes
an ellipse. Vega-Lite has no aspect lock, and deriving one from the data range stops holding
the moment the reader zooms — a confidently wrong picture rather than a refusal.

Nothing the user types leaves the tab: the CAS is in the bundle, sessions live in
`localStorage`, and a shared link carries its session in the [URI
fragment](https://en.wikipedia.org/wiki/URI_fragment), which browsers never transmit. Every
script is vendored rather than loaded from a CDN, and the page's [Content Security
Policy](https://en.wikipedia.org/wiki/Content_Security_Policy) admits scripts from its own
origin and its two inline scripts by hash only; a repository guard keeps those hashes current.

The diagram below is generated automatically from `docs/structure.puml` by
running `sbt puml` (or `sbt site` which runs the full pipeline); `sbt graphml` writes the same
diagram as GraphML for Gephi and for yEd, and a repository guard keeps both copies current.

## Class and package diagram

<div style="margin:24px 0">
  <div style="width:100%;height:75vh;border:1px solid #d0d0d8;border-radius:4px;overflow:hidden;background:#ffffff">
    <object id="structure-diagram" data="structure.svg" type="image/svg+xml"
            style="display:block;width:100%;height:100%">
      <img src="structure.svg" alt="Leonardo architecture diagram"
           style="max-width:100%"/>
    </object>
  </div>
  <p style="font-size:0.85em;color:#666;margin-top:6px;text-align:center">
    Drag to pan · scroll, double-click, or use the corner controls to zoom ·
    <a href="structure.svg" target="_blank" rel="noopener">open the diagram in its own tab</a>
  </p>
</div>
<script src="js/svg-pan-zoom.min.js"></script>
<script>
  (function () {
    var diagram = document.getElementById("structure-diagram");
    var started = false;
    function start() {
      // Same-origin embed, so contentDocument is readable; bail quietly otherwise
      // (e.g. a viewer with scripting disabled), leaving the plain embed and the
      // open-in-tab link as the fallback.
      if (started || !window.svgPanZoom) return;
      var doc = diagram.contentDocument;
      if (!doc || !doc.documentElement || doc.documentElement.nodeName !== "svg") return;
      started = true;
      // The diagram is ~37000 x 3700 units, so the fitted overview is ~2% scale and the
      // ceiling must allow ~50x before package-table text is comfortable.
      svgPanZoom(diagram, {
        zoomEnabled: true,
        controlIconsEnabled: true,
        fit: true,
        center: true,
        zoomScaleSensitivity: 0.3,
        minZoom: 0.8,
        maxZoom: 120
      });
    }
    diagram.addEventListener("load", start);
    if (diagram.contentDocument && diagram.contentDocument.readyState === "complete") start();
  })();
</script>

## Package guide

| Package | Role | Documentation |
|---------|------|---------------|
| **`core`** | `_Expression` and the `_Value` marker; the value types `_Number`, `_Bool`, `_Variable`, `_Complex`, `_Truth`, `_Rational`, `_Surd` (`a + b√d`), `_Based`, `_Interval` and the dense `_MatrixValue` with its kernels (LU, QR, eigenvalues, Cholesky, SVD); the named constants as symbols (`_Constant`); `Environment` and its work budgets (`Limits`); the exact tier's engine (`Irrational`, over spire), its field kernels (`ExactField`, `ExactLinear`) and the reading of a grid point (`Readings`) | [Expressions & Evaluation](expressions.md) |
| **`scalar`** | The arithmetic and function nodes and every algorithm over them: `derive`, `integrate` (rule table, parts, partial fractions over the rationals, substitutions, a rewrite-rule table), `simplify`, `expand`, `collect`/`normalize`, `compile`, `sample`, series (Taylor, Laurent, Fourier, Padé), limits (`Limit`, `LimitAlgebra`), the domain and singularity analysis, real roots (`Factored`, `ExactRealRoots`), the integer parts (`Rounding`, `Staircase`), order functions, sequences and finite sums | [Expressions & Evaluation](expressions.md) · [Calculus](calculus.md) · [Sequences](sequences.md) |
| **`matrix`** | `_Matrix` symbolic node + `_MatrixOperation` nodes, constructors, block matrices, the decompositions, `expm`, `chol`, the SVD and what reads off it (`pinv`, `rank`, `cond`, `nullspace`, `orth`), `norm`, `dot`, `cross`, `trace`, `size`, `rationalize`, exact linear algebra over the rationals and the exact Jordan form | [Matrices](matrix.md) |
| **`equation`** | `_Equation`, `_Comparison`, `_EqualityCheck` relation nodes; `solve` (equations, inequalities by sign chart, exact or over the written factors, matrix unknowns) and `solveSystem` | [Equations & Complex Numbers](equations.md) |
| **`transform`** | Laplace, the two-sided and causal Fourier transforms, inverse Laplace, the one-sided z-transform and its inverse, and `dft`/`idft`/`conv` | [Features](features.md) |
| **`ode`** | `_ODE` node; closed-form linear and separable tiers, linear systems by the matrix exponential, Runge–Kutta for the rest — vector systems certified by step doubling — and the public `odeStep`/`odeSolve` | [Features](features.md) |
| **`logic`** | The six connectives (`iff` included) over one Kleene/fuzzy rule table; simplification, CNF/DNF and minimal forms, `equivalent`, truth tables, membership curves, defuzzification | [Logic](logic.md) |
| **`probability`** | Distributions as first-class values (the geometric, hypergeometric and F families included); `pdf`/`cdf`/`prob`/`quantile`; `expect`/`variance` by a linearity rule table; Bayes' theorem over hypotheses and conjugate posteriors (`bayes`, `posterior`); seeded draws by inversion and PRBS (`draw`, `prbs`) | [Features](features.md) |
| **`statistics`** | Descriptive and order statistics, regression by QR (ordinary, ridge, weighted), recursive least squares, inference (`ttest`, `proptest`, `chisqtest`, `vartest`, `anova`, `confint`), `bincounts` | [Features](features.md) |
| **`domain`** | Renders the neutral domain analysis (`domain`, `differentiable`, `singularities`) into relation nodes | [Features](features.md) |
| **`vector`** | `grad`/`div`/`curl`/`laplacian`/`jacobian`/`hessian` over an ordered coordinate tuple, in three coordinate systems | [Calculus](calculus.md) |
| **`optimize`** | Stationary points by elimination with case splits and Gröbner bases, their classification, convexity from principal minors, Lagrange multipliers, the KKT conditions, and the certified numeric solvers: `minimize`, `qp` (dual and primal active sets), `lsqfit`, `nlp`, `nsolve` and the exact `lp`; an uncertified derivative-free minimiser for the library | [Optimization](optimization.md) |
| **`numbertheory`** | Divisibility, proven primality, factorisation, prime counting, modular inverses, the Chinese remainder theorem, continued fractions and Farey sequences, and the Bernoulli, Stirling, Bell and partition numbers, over `BigInt` under one budget of work | [Number theory](numbertheory.md) |
| **`control`** | Transfer-function algebra, stability, the Routh table, time and frequency response, the root locus, state space, controllability and pole placement, discretisation, linearisation, ARX identification and order selection, discrete simulation, LQR and the Kalman filter; for the library, the MPC building blocks — prediction matrices, the quadratic programme, offset-free disturbance models, the steady-state target layer, minimal realisations | [Control Systems](control.md) |
| **`latex`** | `ToLatex(e)` — an expression as math-mode LaTeX source, display only; nothing reads it back | [Interactive REPL](repl.md#latex) |
| **`parser`** | Recursive-descent `Parser` (extends `JavaTokenParsers`); produces all AST node types; `ReservedWords` guard | [Getting Started](getting-started.md) |
| **`cli`** | Interactive `Session` (pure, IO-free core) + `repl` read loop; session scripts (`:save`/`:load`), the conventional notation, the AsciiMath reader, figures as data, the share-link encoding. **Ships as the separate `leonardo-repl` artifact** | [Interactive REPL](repl.md) |
| **`mcp`** | The MCP server: a tool catalogue that assembles REPL command lines, one session behind a wall-clock timeout, a result as Scala source. **The `leonardo-mcp` artifact** | [MCP server](mcp.md) |

## Key design decisions

**Dual evaluation model** — `eval(env): Either[_Expression, _Value]` is the single
reduction point. `Right` means fully concrete; `Left` carries the most-reduced symbolic form.
Every node implements it, so no algorithm needs a dispatch table of its own. A node that
cannot reduce returns `Left(this)`, and that fixpoint is how every pass knows to stop.

**Decline rather than guess.** An answer the library cannot justify is not given: the node
stays unevaluated and, at the prompt, a note says why. `ln(0)` stays symbolic rather than
becoming `-Infinity`; `stationary` answers only when it can prove its list complete;
`minimize`, `qp`, `nlp`, `lsqfit` and `nsolve` return a point only after a certificate passes
against the problem's own magnitudes; `fourier(exp(-t), t, w)` declines because the integral
diverges. The failure this guards against is not an error but a confident answer to a
different question, which no caller can detect.

**Sibling value types, read through a widening extractor.** A richer number is a sibling of
`_Number` (`_Complex`, `_Truth`, `_Rational`, `_Surd`, `_Based`), built through a factory that
collapses to the simpler type whenever nothing is lost, so every existing `case _Number(x)`
keeps firing. `_Number.unapply` is a widening extractor: it reads a rational, a surd or a
based integer as the `Double` it stands for, so float contagion is the default and exactness
is opt-in (match the exact type first). A missed opt-in degrades a result to the `Double`
behaviour it already had and never produces a wrong one; that one decision let the exact tier
arrive without editing a hundred [pattern
matches](https://en.wikipedia.org/wiki/Pattern_matching). The `_Interval` is the deliberate
exception: it does not widen, since an interval read as one `Double` would silently become an
endpoint.

**The numeric tier rule.** Any constant an algorithm invents — a `-1` for subtraction, a
summation index, a padded coefficient, a cofactor's sign — is built in the tier of the
expression it combines with. An inexact `-1` beside an exact operand correctly demotes the
result, which is right for a user's `-1` and wrong for one the code made up; this was the
most repeated bug of the [rational](https://en.wikipedia.org/wiki/Rational_number) tier. A
recursive algorithm decides the tier once, from the whole expression and the session's exact
mode, and threads it down. Irrational values are computed to a working precision with
[arbitrary-precision arithmetic](https://en.wikipedia.org/wiki/Arbitrary-precision_arithmetic)
and materialised immediately, because an unevaluated real number has only a semi-decidable
equality, which a `==` or a pattern match could loop on.

**The numerical conditioning rule.** The textbook algebraic form is often the badly
[conditioned](https://en.wikipedia.org/wiki/Condition_number) one: `(-b ± √Δ)/2a`, `E[X²] −
E[X]²`, `(XᵀX)⁻¹Xᵀy` and `1 − erf(x)` each lose their digits to [catastrophic
cancellation](https://en.wikipedia.org/wiki/Catastrophic_cancellation) or a squared condition
number, so the library uses the stable form instead. And **a fixed absolute threshold on a
quantity that scales with the input is a units bug**: the rank tests, pivot tests, root
merges and certificates are relative to the terms that form them, and are tested by rescaling
the input. Where a numeric tier *samples* is a claim about the units too, so limits sample beyond
the scales written in the expression. Both rules come from the same observation about
[floating-point arithmetic](https://en.wikipedia.org/wiki/Floating-point_arithmetic): the naive
form is algebraically correct, so nothing looks wrong, and it returns a confident wrong number
rather than failing.

**Work budgets are configurable, tolerances are not.** Every cap on work or size is a
`core.Limit` read through `env.limits`, its default measured on Node, where a frozen browser
tab cannot be interrupted. A library caller raises one with `env.withLimit`; raising a budget
only lets a slow case finish, and every answer stays certified. A tolerance decides what is
numerically zero, so it is never a knob.

**A diagnostic is appended, never folded into evaluation.** The REPL's notes — why a call
declined, that an argument lies outside a function's domain, that a name was written as a
call but is not a function — are added to the answer's text. Evaluation is unchanged, so a
new note cannot change a result that already worked.

**A new carrier type must earn its place** — a domain gets a `_Value` or a wrapper of its own
only when something must *read* a value as one. A vector field is an n×1 `_Matrix`; a
transfer function is an ordinary `Ratio`; a state-space model is the same 1×4 row of matrices
`lu` and `qr` already return; an inequality's solution set is a `_Comparison`. The reason is
that a carrier is a **wall**: `simplify`, `derive`, `substitute`, the exact tier and the
parser all operate on expressions, so a type outside that set would have to be taught to each
of them or be cut off from all of them. The price is paid in ergonomics — with no type to
dispatch on, `control` must take its frequency variable as an explicit argument everywhere —
and in documentation, which is why [Control Systems](control.md) opens by saying so.

**One definition, read two ways.** Where two consumers need the same fact, they share its
definition rather than keeping copies: `Session.settings` is the header `:save` writes, so the
browser's settings panel cannot disagree with a saved script; a figure is one list of layers
drawn as SVG or by Plotly; `compile`'s one-variable, positional and matrix forms are built from
one kernel table; `laplacian` is defined as `div(grad(f))`. Two copies of a fact are a way for
them to disagree.

**`_ElementWise` marker** — nodes that are plain linear containers (the matrix literal,
`MatSum`, `Transpose`, and the relations `=` and `==`) implement this trait, and `derive`,
`simplify`, `expand` and `integrate` distribute over them through `children`/`rebuild`. The
inequalities are deliberately left out: distributing `2 * (x < 1)` is valid only for a
positive multiplier.

**[Memoization](https://en.wikipedia.org/wiki/Memoization)** — `derive` and `simplify` cache
results in a bounded concurrent map (`Memo.scala`), keyed on the expression and the numeric
tier, which is sound because both are pure and expressions are immutable. It is the largest win
for `simplifyFully`'s fixpoint, whose passes revisit the same subtrees.

**`compile` fast path** — `compile(e, v, env): Option[Double ⇒ Double]` translates an
expression into a [closure](https://en.wikipedia.org/wiki/Closure_(computer_programming)) when
every node is compilable, folding constant subtrees once. Used by the numeric integrator and
`sample`; it removes per-step AST allocation and environment lookup. `compile(e, vars, env)` and
`compileMatrix(m, vars, env)` are the multi-variable forms over a positional `Array[Double]`,
built from the **same table**, so a function added to it reaches all three. `minimize` and the
numeric ODE solvers use it in a strict form that agrees with `eval` at every point: a part without
variables is evaluated exactly, an undefined part makes the whole undefined instead of vanishing
(`exp(-1/x^2)` at `0`), and where the closure has no finite value the tree is asked.
