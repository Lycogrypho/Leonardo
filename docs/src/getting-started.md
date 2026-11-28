---
title: Getting Started
nav_order: 2
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Getting Started
<div style="clear:both"></div>

*New to Leonardo? **[Lessons: in your program](lessons/library.md)** is the guided path through
this page and everything after it — eleven short lessons, each with an exercise. If you would
rather type at a prompt than write Scala, start at
**[Lessons: at the prompt](lessons/repl.md)** instead, which needs no installation at all.*

## Prerequisites

- **[JDK](https://en.wikipedia.org/wiki/Java_Development_Kit) 25** or later: from the release after
  3.8.3 every Leonardo module is compiled for Java 25 (3.8.3 itself runs on Java 8)
- Scala 3.3 or later
- [sbt](https://en.wikipedia.org/wiki/Sbt_(software)) 1.9 or later

None of these is needed to *try* Leonardo: the
[browser REPL](https://lycogrypho.github.io/Leonardo/app/) runs the whole system in a tab.

## Adding Leonardo to your project

Leonardo is published to **[Maven Central](https://central.sonatype.com/artifact/it.grypho/leonardo_3)**
for Scala 3.3 LTS, and ships as **three artifacts** (the third from the release after 3.8.3).
The library is what you almost always want:

```scala
libraryDependencies += "it.grypho" %% "leonardo" % "@VERSION@"
```

The interactive [REPL](https://en.wikipedia.org/wiki/Read%E2%80%93eval%E2%80%93print_loop) is a
separate artifact, because it is the only part that needs
[JLine](https://github.com/jline/jline3) — a terminal library a library consumer would never
call. Add it only if you want to embed or extend the REPL:

```scala
libraryDependencies += "it.grypho" %% "leonardo-repl" % "@VERSION@"
```

`leonardo-repl` depends on `leonardo`, so the second line replaces the first rather than
supplementing it.

The third, `leonardo-mcp`, is not a library to depend on: it is a server that lets an AI assistant
call the REPL over the [Model Context Protocol](https://en.wikipedia.org/wiki/Model_Context_Protocol),
run as a jar. See [MCP server](mcp.md).

To run the REPL without a project at all, [coursier](https://get-coursier.io/) fetches it and starts a
session:

```
cs launch it.grypho:leonardo-repl_3:@VERSION@ -M it.grypho.scala.leonardo.cli.repl
```

## Import conventions

Leonardo is split across focused packages. Import what you need:

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*      // _Expression, _Value, _Number, _Variable, Environment
import it.grypho.scala.leonardo.scalar.*    // Sum, Product, Power, Sin, derive, simplify, …
import it.grypho.scala.leonardo.matrix.*    // _Matrix, MatSum, MatProduct, Transpose, Determinant, Inverse
import it.grypho.scala.leonardo.equation.*  // _Equation, solve, solveSystem
import it.grypho.scala.leonardo.parser.Parser
import it.grypho.scala.leonardo.cli.Session   // leonardo-repl artifact, not leonardo
```

The other domain packages follow the same pattern, each importing only `core` and `scalar` (and
some one another): `transform` (Laplace, Fourier, z, `dft`), `ode`, `logic`, `probability`,
`statistics`, `domain`, `vector`, `control`, `optimize` and `latex`. Import the one a task
needs rather than all of them, and pick one call style: importing `scalar.*` beside
`scalar.Syntax.*` makes every bare call such as `derive(e, x)` ambiguous, since the extension
methods share the functions' names. [Architecture](architecture.md) shows how the packages layer.

## Parsing

The `Parser` converts a string into an expression tree (an
[abstract syntax tree](https://en.wikipedia.org/wiki/Abstract_syntax_tree)):

```scala mdoc
Parser.parse("sin(x)^2 + cos(x)^2").get.toString
```

The result is [immutable](https://en.wikipedia.org/wiki/Immutable_object); the same tree object
can be evaluated many times with different environments, from several threads at once.

The grammar is the REPL's, summarised on the [cheat sheet](cheatsheet.md). It has **no
unknown-identifier error**: an unrecognised name is a variable and juxtaposition is
multiplication, so `sqrt(x)` parses as the product of a variable `sqrt` with `x` (a radical is
`x^(1/2)` or `√x`). Code that translates another notation into this grammar must check the names
itself.

Parsing failures return a `Failure` result rather than throwing:

```scala mdoc
val bad = Parser.parse("sin(")
bad.successful
```

## Evaluating

An expression evaluates to either a concrete `_Value` (wrapped in `Right`) or a
symbolic remainder (wrapped in `Left`):

```scala mdoc:silent
val x    = _Variable("x")
val expr = Sum(Sin(x), Cos(x))
```

Without any binding, the expression stays symbolic:

```scala mdoc
expr.eval(new Environment())
```

Bind `x` and the result folds to a number:

```scala mdoc
val env = new Environment(5, Map("x" -> _Number(0.0)))
expr.eval(env)
```

## Precision

`Environment` carries a decimal precision, `5` by default. It decides how a result is
*displayed* — rounding never happens mid-computation — and it is also the tolerance of `=` and
the accuracy a numeric integral or an ODE is computed to. Override it per call:

```scala mdoc
val highPrecision = new Environment(10, Map("x" -> _Number(math.Pi / 4)))
expr.eval(highPrecision)
```

## Exact arithmetic

Exact mode is a **parse-time** decision, since once `0.1` has been read as a
[floating-point](https://en.wikipedia.org/wiki/Floating-point_arithmetic) `Double` the tenth that
was meant is gone. `Parser.parse(text, Some(digits))` reads every literal as an exact
[rational number](https://en.wikipedia.org/wiki/Rational_number), the digits being the working
precision an irrational is carried to:

```scala mdoc
Parser.parse("0.1 + 0.2", Some(30)).get.eval(new Environment())
Parser.parse("0.1 + 0.2").get.eval(new Environment())
```

A computation on letters alone builds its constants in the exact tier when the environment says so,
with `new Environment().withExactMode(true)`; the REPL's `exact on` sets both. See
[Interactive REPL](repl.md#exact-arithmetic) for what stays exact and what is read to the working
precision.

## When Leonardo declines

A computation the library cannot do correctly is returned unevaluated — a `Left` holding the
expression — rather than approximated. `1/x` has no Maclaurin series, so the node stays as it is:

```scala mdoc
Parser.parse("maclaurin(1/x, x, 3)").get.eval(new Environment())
```

Think of a pharmacist handed a prescription whose dose is smudged: a careful one fills nothing
rather than guess the dose, and hands the paper back with a note saying why. A decline is that
prescription returned with its note — the call unchanged and, where the node can explain itself,
the reason.

![A single-panel cartoon in an old-fashioned pharmacy with shelves of glass jars. Behind the wooden counter a cheerful pharmacist in a white coat hands back to a customer in a green raincoat a paper prescription with a big blue ink smudge over one line and a small yellow sticky note attached to it; an empty paper bag stands on the counter. The caption reads: "The dose is smudged, so I won't guess. The note says why."](art/getting-started-comic.jpg)

The numeric methods are certified the same way: `minimize`, `qp`, `lsqfit`, `nlp`, `nsolve`, the
ODE integrator, the SVD and the definite integral check their own answer, and a result that fails
the check is a decline. The nodes that can explain themselves carry a `detailed(env)` or
`declineReason`, which is what the REPL prints as a note.

Every search and size is held to a **work budget**, a `core.Limit` with a default measured on the
slowest platform. A library caller raises one per environment:
`env.withLimit(Limit.MaxQpVariables, 2000)`. Raising a budget only lets a slow case finish; it never
loosens a tolerance.

## Using the REPL

The REPL runs in three places: the [browser](https://lycogrypho.github.io/Leonardo/app/), the
`cs launch` line above, and `sbt repl` from a clone of the repository (the alias for
`sbt "replModuleJVM/runMain it.grypho.scala.leonardo.cli.repl"`; a bare `runMain` fails from the
root aggregate).
Programmatically, `Session.execute` is the pure, IO-free core — a string in, a string out, notes
included:

```scala mdoc:silent
val s = Session()
s.execute("x := 1.5708")   // π/2 ≈ 1.5708
```

```scala mdoc
s.execute("sin(x) + cos(x)")
s.execute("sqrt(4)")
```

`Session.script` is the session as a replayable script and `Session.load` replays one; the
[REPL page](repl.md) covers every command.
