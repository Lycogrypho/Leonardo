---
title: Logic
nav_order: 8
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Logic
<div style="clear:both"></div>

*New to logic at the prompt? **[R12 — Logic: true, unknown, and in between](lessons/r12.md)** takes one rule through
all three kinds of truth value in one short lesson. This page is the reference.*

The `logic` package covers [Boolean logic](https://en.wikipedia.org/wiki/Boolean_algebra),
[three-valued](https://en.wikipedia.org/wiki/Three-valued_logic) Kleene logic, symmetric ternary and
[fuzzy logic](https://en.wikipedia.org/wiki/Fuzzy_logic) with **one rule table**: the classical
truth tables are the special case of the graded ones, not a separate path. On top of it sit
simplification, normal and minimal forms, equivalence, truth tables, membership curves and
defuzzification.

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.logic.*
import it.grypho.scala.leonardo.parser.Parser

val a = _Variable("a")
val b = _Variable("b")
val env = new Environment()
```

## Connectives

The `logic` package provides the six [connectives](https://en.wikipedia.org/wiki/Logical_connective)
— `And`, `Or`, `Not`, `Implies`, `Xor`, `Iff` — as ordinary expression nodes over the shared AST. Operands are
untyped `_Expression`s, so equations and any other domain compose freely. `eval`
runs the [Kleene](https://en.wikipedia.org/wiki/Three-valued_logic#Kleene_and_Priest_logics)/[Zadeh](https://en.wikipedia.org/wiki/Fuzzy_logic)
min–max rule table (`and` = min, `or` = max, `not` = 1 − a)
and reduces to a `_Bool` when the operands do:

```scala mdoc
And(_Bool(true), _Bool(false)).eval(env)
```

In the grammar the connectives are the word operators `and`, `or`, `not`,
`implies` (the [material conditional](https://en.wikipedia.org/wiki/Material_conditional)),
`xor` ([exclusive or](https://en.wikipedia.org/wiki/Exclusive_or)) and `iff`, with `true`/`false`
as literals. They bind **looser** than `=`/`==` and the comparisons, with precedence (tightest to
loosest) `not` > `and` > `xor` > `or` > `implies` > `iff`. `implies` is right-associative, and `iff`
**does not chain**: `a iff b iff c` is a parse error rather than a guess, since the
[biconditional](https://en.wikipedia.org/wiki/Logical_biconditional) is
[associative](https://en.wikipedia.org/wiki/Associative_property) in classical logic and not in a
many-valued one:

```scala mdoc
Parser.parse("a or b and c").get
Parser.parse("x = 1 and y = 2").get
Parser.parse("true and false").get.eval(env)
```

A connective over an unbound variable stays symbolic with the operands reduced,
following the library-wide dual-evaluation contract.  **A known operand decides what it can, on
either side**: `true` is the [unit](https://en.wikipedia.org/wiki/Identity_element) of `and` and
the [annihilator](https://en.wikipedia.org/wiki/Absorbing_element) of `or`, so `true and q` is `q` and
`q or true` is `true`; likewise `q implies true` is `true`, `q implies false` is `not q`, and
`true xor q` is `not q`.  The rules are sound under all three t-norm families, and only a
truth-valued or symbolic other side is folded:

```scala mdoc
And(a, _Bool(true)).eval(env)
And(a, b).eval(env)
Xor(_Bool(true), a).eval(env)
And(a, _Bool(true)).eval(env.withBinding("a", _Bool(true)))
```

`a iff b` is the biconditional, evaluated as the conjunction of the two implications; it is the
classical equivalence on `{true, false}`, `unknown iff unknown` is `unknown`, and under every
semantics it is exactly `not (a xor b)`:

```scala mdoc
Iff(_Bool(true), _Bool(false)).eval(env)
Iff(_Truth.Unknown, _Truth.Unknown).eval(env)
Iff(a, _Bool(true)).eval(env)
```

`And`, `Or`, and `Implies` [short-circuit](https://en.wikipedia.org/wiki/Short-circuit_evaluation)
exactly as `Product.eval` does on a zero
operand: `false and X` is `false` — and `true or X` is `true` — without evaluating
`X`, even when `X` could not reduce at all:

```scala mdoc
// 1/0 = 0 cannot reduce, but the left operand decides
And(_Bool(false), Parser.parse("1/0 = 0").get).eval(env)
```

## Three-valued (Kleene) logic

The same connectives and the same rule table carry a third truth value,
`unknown` — the value carrier widens, the operators do not. `unknown` is
`_Truth.Unknown`, a first-class value (bindable, printable, saved by `:save`)
sitting at degree `0.5`:

```scala mdoc
Parser.parse("unknown").get
Not(_Truth.Unknown).eval(env)                       // 0.5 is the negation fixpoint
And(_Truth.Unknown, _Truth.Unknown).eval(env)
```

The crisp cases still decide, because `0` annihilates `min` and `1` annihilates
`max` — which is exactly why `And`/`Or`'s short-circuits stay valid unchanged:

```scala mdoc
And(_Bool(false), _Truth.Unknown).eval(env)         // false and unknown = false
Or(_Bool(true), _Truth.Unknown).eval(env)           // true or unknown = true
And(_Bool(true), _Truth.Unknown).eval(env)          // true and unknown = unknown
```

`_Truth.of` collapses the crisp endpoints back to `_Bool`, so every boolean
pattern match keeps firing and the classical [truth tables](https://en.wikipedia.org/wiki/Truth_table)
come out of the graded table unchanged — the boolean logic above is a special case, not a separate path:

```scala mdoc
_Truth.of(1.0)
_Truth.of(0.0)
And(_Bool(true), _Bool(true)).eval(env)             // a _Bool, not a _Truth
```

`kleeneTable` is the three-valued counterpart of `truthTable`, enumerating `3^n`
rows (up to 10 variables); the REPL spells it `truth3`:

```scala mdoc
kleeneTable(Not(a), List(a)).map((row, result) => (row("a").toString, result.map(_.toString)))
```

```
leonardo> truth3 a and not a
a       | (a and (not a))
false   | false
unknown | unknown
true    | false
```

That last row is the point: `unknown and not unknown` is `unknown`, not `false`.
The classical laws that fail here — complement in `and`/`or`, `a implies a`, and
`a xor a` — are gated on the expression being free of `_Truth` degrees, so
simplification never "proves" them away:

```scala mdoc
simplifyLogicFully(And(_Truth.Unknown, Not(_Truth.Unknown)))   // stays unknown
simplifyLogicFully(And(a, Not(a)))                             // free variables: crisp atoms
```

A free variable counts as a crisp atom — that is the documented domain
restriction of `simplifyLogic`, `toCNF`, and `toDNF`. If a variable may hold
`unknown`, bind it and use `eval` rather than `simplify`.

## Symmetric ternary: the same logic in different digits

Symmetric ternary spells the three truth values with the digits `{-1, 0, 1}` —
the alphabet of [balanced ternary](https://en.wikipedia.org/wiki/Balanced_ternary) —
instead of `{false, unknown, true}`. The two alphabets are related by the
[affine map](https://en.wikipedia.org/wiki/Affine_transformation) `t = (s + 1) / 2`, so this is an **encoding**, not a second semantics — the
rule table above is untouched:

```scala mdoc
_Truth.fromSymmetric(-1.0)
_Truth.fromSymmetric(0.0)
_Truth.fromSymmetric(1.0)
_Truth.toSymmetric(_Truth.Unknown)
```

The encoding is switched on per `Environment` (the REPL spells it
`logic symmetric on`). With it on, the digits are additionally *read* as truth
values in connective positions, and the Kleene identities restate verbatim:

```scala mdoc:silent
val sym = new Environment(Environment.DefaultPrecision, Map.empty, symmetricLogic = true)
```

```scala mdoc
Parser.parse("-1 and 0").get.eval(sym)     // false and unknown = false
Parser.parse("1 or 0").get.eval(sym)       // true or unknown = true
Parser.parse("0 and 0").get.eval(sym)      // unknown and unknown = unknown
Parser.parse("not 0").get.eval(sym)        // not unknown = unknown
```

The guard matters: with the encoding **off** a bare `0` is a plain number, so a
connective over it stays symbolic rather than silently becoming a truth value,
and ordinary arithmetic is never reinterpreted in either mode:

```scala mdoc
And(_Number(1.0), _Number(0.0)).eval(env)  // default: stays symbolic
Parser.parse("2 * 3 + 1").get.eval(sym)    // symmetric: still just arithmetic
```

Because the flag lives on the `Environment`, a *bound* variable participates too
— which a purely textual encoding could not do:

```scala mdoc
And(a, _Bool(true)).eval(sym.withBinding("a", _Number(0.0)))
```

One consequence worth noting: under this encoding the digit `0` is `unknown`, so
it counts as graded for the crisp-only gate — `0 and not 0` must not fold to
`false` by complement:

```scala mdoc
simplifyLogicFully(And(_Number(0.0), Not(_Number(0.0))), identity, symmetric = true)
```

At the REPL the toggle is persisted by `:save`, but the script always writes the
word spelling, so saved sessions stay portable across the setting:

```
leonardo> logic symmetric on
leonardo> truth3 not a
a  | (not a)
-1 | 1
0  | 0
1  | -1
```

## Fuzzy logic: the full [0, 1] interval

The `_Truth` carrier already holds any degree in `[0, 1]`, so the fuzzy tier needs no
new value type — only a way to *produce* degrees and a choice of how they combine.
`truth(x)` converts a scalar degree, and is also how a graded degree prints, so it
round-trips:

A fuzzy truth value is a dimmer rather than a light switch: a switch is either on or off, while a
dimmer can stand anywhere between, and its two ends are the switch's two positions. `false` and
`true` are the ends of the `[0, 1]` scale, and every degree between them is a truth value too.

![A single-panel cartoon in a living room in the evening. A ceiling lamp glows at half brightness, so the room is neither dark nor bright. On the right a cheerful man rests his hand on a round dimmer knob on the wall; on the left a smiling old man in an armchair, a book on his lap, looks up at the lamp. The caption reads: "Not on, not off. About sixty per cent."](art/logic-comic.jpg)

```scala mdoc
Parser.parse("truth(0.25)").get.eval(env)
_Truth.of(0.25).toString
And(_Truth.of(0.3), _Truth.of(0.7)).eval(env)     // min
Not(_Truth.of(0.3)).eval(env)                     // 1 - a
```

### Membership functions and hedges

[Membership curves](https://en.wikipedia.org/wiki/Membership_function_(mathematics)) map a
crisp measurement into `[0, 1]`, and the hedges reshape a degree. They evaluate to truth
values, so they compose with the connectives directly — no cast at each step:

```scala mdoc
Parser.parse("trimf(2.5, 0, 5, 10)").get.eval(env)     // triangular, halfway up
Parser.parse("gaussmf(3, 3, 1)").get.eval(env)         // gaussian, at the mean
Parser.parse("very(0.5)").get.eval(env)                // concentration: d squared
Parser.parse("somewhat(0.25)").get.eval(env)           // dilation: sqrt d
Parser.parse("very(0.5) and somewhat(0.25)").get.eval(env)
```

The built-in set is `trimf(x, a, b, c)`, `trapmf(x, a, b, c, d)`,
`gaussmf(x, mean, sigma)`, `sigmf(x, a, c)`, plus the hedges `very` and `somewhat`.

### Custom membership functions

The built-in curves are a convenience, not a limit: `truth(x)` takes an **arbitrary
scalar expression**, so any function of one variable is a membership curve. Here is a
[Cauchy](https://en.wikipedia.org/wiki/Cauchy_distribution) bell, which is none of the four
built-in shapes:

```scala mdoc:silent
val bell = Parser.parse("truth(1 / (1 + (x - 5)^2))").get
def at(v: Double) = bell.eval(env.withBinding("x", _Number(v)))
```

```scala mdoc
at(5.0)     // the centre
at(4.0)     // one unit out
at(0.0)
```

A custom curve is not second-class — it composes with the hedges, the connectives and
`defuzz` exactly like a built-in one:

```scala mdoc
Parser.parse("very(truth(1 / (1 + (x - 5)^2)))").get.eval(env.withBinding("x", _Number(4.0)))
centroid(bell, _Variable("x"), 0.0, 10.0)
```

At the REPL a curve is usually given a name first, and then used by that name:

```
leonardo> cauchy := truth(1 / (1 + (x - 5)^2))
leonardo> defuzz(cauchy, x, 0, 10)
5.0
```

Two rules worth knowing. First, a membership degree lives in `[0, 1]`: an argument
outside that interval is not a degree, so the node stays symbolic rather than
clamping — which is how a custom curve tells you it has left the unit interval.

```scala mdoc
Parser.parse("truth(2)").get.eval(env)     // stays symbolic, not clamped to true
```

Second, `defuzz` also accepts a bare scalar curve with no `truth(...)` wrapper, and
either way only points inside `[0, 1]` count as membership:

```scala mdoc
Parser.parse("defuzz(1 / (1 + (x - 5)^2), x, 0, 10)").get.eval(env)
```

### Aggregating curves

Because degrees are truth values, curves combine with the ordinary connectives — the
usual [fuzzy-inference](https://en.wikipedia.org/wiki/Fuzzy_control_system) step, where each rule contributes a curve and the results are
unioned before defuzzifying:

```scala mdoc
Parser.parse("defuzz(trimf(x, 0, 3, 6) or trimf(x, 4, 7, 10), x, 0, 10)").get.eval(env)
```

The connectives are admitted in the membership positions specifically — the argument
of `defuzz`, `very`, and `somewhat`. Ordinary function arguments stay arithmetic, so
`sin(a and b)` is still a parse error.

### Alternative t-norms

Which [t-norm](https://en.wikipedia.org/wiki/T-norm) combines degrees is an `Environment`
parameter, not a separate package or node: min–max (the default), product, or
[Łukasiewicz](https://en.wikipedia.org/wiki/%C5%81ukasiewicz_logic). All three agree with
classical logic on the crisp values, so the boolean and three-valued tiers are unaffected:

```scala mdoc:silent
val prod  = new Environment(Environment.DefaultPrecision, Map.empty, false, LogicSemantics.Product)
val lukas = new Environment(Environment.DefaultPrecision, Map.empty, false, LogicSemantics.Lukasiewicz)
```

```scala mdoc
And(_Truth.of(0.3), _Truth.of(0.5)).eval(prod)    // 0.3 * 0.5
Or(_Truth.of(0.3), _Truth.of(0.5)).eval(prod)     // a + b - a*b
And(_Truth.of(0.8), _Truth.of(0.7)).eval(lukas)   // max(0, 1.5 - 1)
And(_Bool(true), _Bool(true)).eval(lukas)         // crisp: unchanged
```

Only min–max is a [*lattice*](https://en.wikipedia.org/wiki/Lattice_(order)), so idempotence and absorption hold for graded degrees
there alone — `a and a` is `a` squared under the product t-norm. Simplification gates
those two rules on the semantics accordingly, on top of the crisp-only gate above:

```scala mdoc
simplifyLogicFully(And(_Truth.of(0.3), _Truth.of(0.3)), identity, false, LogicSemantics.MinMax)
simplifyLogicFully(And(_Truth.of(0.3), _Truth.of(0.3)), identity, false, LogicSemantics.Product)
```

### Defuzzification

[Defuzzifying](https://en.wikipedia.org/wiki/Defuzzification) collapses a membership curve
back to one crisp value. `centroid` (the [centre of gravity](https://en.wikipedia.org/wiki/Centroid)) is what `defuzz(e, v, lo, hi)`
uses in the grammar; a fifth argument chooses another method — `mom` for the mean of the
maxima, `bisector` for the point that splits the area — and `meanOfMaxima` and `bisector` are
the library functions behind them:

```scala mdoc
val tri = Parser.parse("trimf(x, 0, 5, 10)").get
centroid(tri, _Variable("x"), 0.0, 10.0)
meanOfMaxima(tri, _Variable("x"), 0.0, 10.0)
Parser.parse("defuzz(trimf(x, 0, 5, 10), x, 0, 10)").get.eval(env)
Parser.parse("defuzz(trapmf(x, 0, 2, 4, 10), x, 0, 10, mom)").get.eval(env)
```

The method words are matched only in that last slot, so `mom` and `bisector` stay usable as
variable names everywhere else.

Sampling takes `scalar.compile`'s fast path when the curve is pure scalar arithmetic
and falls back to tree evaluation for membership and connective nodes — this is where
`logic` gains its `scalar` import, the same relationship `matrix` already has.

### A fuzzy controller (from a program)

The pieces above compose into a [fuzzy controller](https://en.wikipedia.org/wiki/Fuzzy_control_system),
which a program builds with `fuzzyController(inputs, outputs, rules, inference, env)`. Inputs and outputs
are `LinguisticVariable`s, each a universe `[lo, hi]` with named terms on the four curves. Each rule is
an antecedent (`Is`, `Negation`, `Conjunction`, `Disjunction` and the hedges `Concentrated`/`Dilated`), a
consequent and a weight in `(0, 1]`. The inference is `Mamdani(method, samples)`, a fuzzy output set
defuzzified by the named method, or `Sugeno`, constant or linear consequents averaged by their firing.
`step(xs)` answers one number per output and `firingStrengths(xs)` each rule's strength. Construction
checks everything a step reads, so a step can only fail on its inputs, or on an output no rule fired for
that has no default (`NoRuleFired`, never `NaN`). A Mamdani step equals `defuzz` of the same rules
written at the prompt **to the last bit**, under each semantics and each defuzzifier, because the two
share the curves, the grid and the reductions. The work per step is held to `Limit.MaxFuzzyWork`.

**Interval type-2 sets** model uncertainty in the curve itself, such as sensor noise or experts who disagree on a
shape. A `Type2Term(name, upper, lower, lowerHeight)` gives each term a *footprint of uncertainty* between an
upper curve and a lower one scaled to `lowerHeight`, so a degree is an interval. `type2Controller` takes
`Type2Variable`s and the same `FuzzyRule`s. A rule fires over an interval: the t-norm and t-conorm act on
each end, `not` swaps the ends, and the hedges and weight act on both. The fired sets are *type-reduced* to an
interval `[yl, yr]` by the [Karnik–Mendel](https://en.wikipedia.org/wiki/Type-2_fuzzy_sets_and_systems)
centroid: over the output's grid for Mamdani, or over the rules' crisp conclusions for Sugeno.
`typeReduced(xs)` answers the interval, and `step(xs)` answers its midpoint. When every lower curve equals its
upper one the interval closes onto the type-1 controller's answer. A lower curve that rises above its upper
one is refused: on an output's grid when the controller is built, and at an input when a step reads it. A
step costs twice a type-1 step against the same budget. Library-only.

A first-order Sugeno controller can also be **learnt from data** with `optimize.anfis`; see
[Optimization](optimization.md).

### A fuzzy inference system at the prompt

The same controller is written at the prompt as a [fuzzy inference system](https://en.wikipedia.org/wiki/Fuzzy_control_system),
`fis(inputs, outputs, rules, inference)`, the name MATLAB's toolbox uses, and stepped with `evalfis(system, x)`:

- **inputs** and **outputs** are tables with one row per variable, `[name, lo, hi, term, curve, term, curve, ...]`.
  A curve is `trimf`, `trapmf`, `gaussmf` or `sigmf` without its first (crisp) argument. Rows may differ in
  length, and a Sugeno output has no terms: `[tip, 0, 30]`.
- **rules** are quoted strings: `"if service is poor or food is rancid then tip is low"`. A condition uses
  `is`, `and`, `or`, `not`, the hedges `very`/`somewhat` and brackets (`service is not very good`).
  A Mamdani conclusion is `output is term`; a Sugeno one is `output = 5` or affine in the inputs,
  `output = 2 service + 0.5 food + 1`. A trailing `(0.5)` weights the rule. These words are read only
  inside the quotes, so none of them is reserved, and a rule that does not read is a parse error naming it.
- **inference** is `mamdani`, optionally followed by `mom` or `bisector`, or `sugeno`.

```scala mdoc:silent
val tipper = Parser.parse("""fis([[service, 0, 10, poor, trimf(0, 0, 10), good, trimf(0, 10, 10)]],
  [[tip, 0, 30, low, trimf(0, 0, 30), high, trimf(0, 30, 30)]],
  ["if service is poor then tip is low", "if service is good then tip is high"], mamdani)""").get
```

```scala mdoc
Parser.parse(s"evalfis($tipper, 3)").get.eval(env)
Parser.parse(s"evalfis($tipper, 7)").get.eval(env)
```

The system is a carrier, not a value: it evaluates to itself, and only `evalfis` reads it. At the REPL it is
bound with `:=` like any formula (`tipper := fis(...)`, then `evalfis(tipper, 3)`), and `:save` writes it back
as typed. Several inputs are a column (or row) in input order, `evalfis(tipper2, [[7], [8]])`; several
outputs answer a column. A system that does not build, or a step it declines, stays unevaluated, with a
note saying why.

## Simplification

`simplifyLogic` (and its fixpoint `simplifyLogicFully`) applies constant folding,
[double negation](https://en.wikipedia.org/wiki/Double_negation),
[idempotence](https://en.wikipedia.org/wiki/Idempotence), complement, and
[absorption](https://en.wikipedia.org/wiki/Absorption_law):

```scala mdoc
simplifyLogicFully(And(a, _Bool(true)))
simplifyLogicFully(Not(Not(a)))
simplifyLogicFully(Or(a, And(a, b)))
simplifyLogicFully(And(a, Not(a)))
```

Three more laws **shrink** a formula and so belong here: the combining law
`(a and b) or (a and not b) = a` with its dual, the absorbed implication
`(a implies b) and a = a and b`, and [De Morgan](https://en.wikipedia.org/wiki/De_Morgan%27s_laws)
*where it removes a negation* —
`not (not a and not b)` is `a or b`.  `not (a and b)` has nothing to remove and stays, as does the
reshaping of `implies`/`xor`/`iff`, which belongs to the normal forms below.  The combining law and
the absorbed implication hold only in classical logic (at `a = 0.9`, `b = 0.5` the first is `0.5`,
not `0.9`), so like the complement law they are gated on the operands being crisp; De Morgan holds
in all three t-norm families and fires unconditionally:

```scala mdoc
simplifyLogicFully(Not(And(Not(a), Not(b))))
simplifyLogicFully(Or(And(a, b), And(a, Not(b))))
simplifyLogicFully(And(Implies(a, b), a))
simplifyLogicFully(Or(And(_Truth.of(0.9), b), And(_Truth.of(0.9), Not(b))))   // graded: left alone
simplifyLogicFully(Not(Iff(a, b)))                                              // not (a iff b) = a xor b
```

The REPL's `simplify` command runs this pass after the scalar pass, injecting
`scalar.simplifyFully` for scalar bodies nested inside connectives.

## Normal forms

`toCNF` / `toDNF` rewrite an expression into
[conjunctive](https://en.wikipedia.org/wiki/Conjunctive_normal_form) /
[disjunctive](https://en.wikipedia.org/wiki/Disjunctive_normal_form) normal form:
`implies`/`xor`/`iff` are desugared, `not` is pushed to the leaves via
De Morgan's laws, and the appropriate
connective is distributed. A distribution that would exceed 1024 clauses returns the input
unchanged:

```scala mdoc
toCNF(Not(And(a, b)))
toCNF(Implies(a, b))
toDNF(And(a, Or(b, _Variable("c"))))
toCNF(Or(a, Not(a)))
```

These algorithms are crisp-only: they treat non-connective sub-expressions as
opaque atoms and are valid for boolean operands only.

At the prompt they are the functions `cnf(e)` and `dnf(e)`, so a normal form composes inside an
expression and survives `:save`.  Where the library functions hand their input back — a graded
truth value, or a distribution past the clause budget — the prompt form stays as written instead,
since an input returned unchanged cannot be told from one that was already in normal form:

```
leonardo> cnf(a xor b)
((a or b) and ((not b) or (not a)))
leonardo> dnf((a or b) and not a)
(b and (not a))
```

## Minimal forms

`toCNF`/`toDNF` drop duplicates and trivial clauses and stop there, so `dnf((p or q) and (not p or r))`
keeps a third term, the [consensus](https://en.wikipedia.org/wiki/Consensus_theorem) of the other
two.  A *minimal* two-level form is a different question — the
[Karnaugh-map](https://en.wikipedia.org/wiki/Karnaugh_map) exercise — and `minimalForm` answers it by
[Quine–McCluskey](https://en.wikipedia.org/wiki/Quine%E2%80%93McCluskey_algorithm) and an exact minimum
[cover](https://en.wikipedia.org/wiki/Set_cover_problem) of the
[prime implicants](https://en.wikipedia.org/wiki/Implicant): **the fewest terms, then the fewest literals**.  At the prompt it is
`mindnf(e)` and `mincnf(e)`:

```scala mdoc
minimalForm(Parser.parse("(p or q) and (not p or r)").get, conjunctive = false)
minimalForm(Parser.parse("(p or q) and (not p or r)").get, conjunctive = true)
minimalForm(Parser.parse("p or not p").get, conjunctive = false)
```

Three points are decided, not defaulted.  **A cyclic cover has several minimal forms**, equal in terms
and literals; one is answered — the first in a fixed canonical order, terms compared literal by
literal over the atoms in order of their printed form, a positive literal before a negative one — so
the answer is identical on the JVM and in the browser, and `count` says how many there are (here two,
`{ab, a'c', b'c}` and `{a'b', bc', ac}`):

```scala mdoc
val cyclic = Parser.parse("(not a and not b) or (not a and not c) or (not b and c) or (b and not c) or (a and c) or (a and b)").get
minimalForm(cyclic, conjunctive = false)
```

**An atom is any subexpression that is not a connective**, as it is for `cnf` and `dnf`, so a relation
is one atom: `mindnf(x > 0 and y)` answers.  And **the search is bounded**: past 15 atoms
(`Limit.MaxMinimiseVars`, a cube packing into one `Int`) or when the work outruns
`Limit.MaxMinimiseWork` — choosing a minimum cover is [NP-hard](https://en.wikipedia.org/wiki/NP-hardness), and counting every minimal cover costs
more still: measured, a random function of 8 atoms needs about thirty million units against a default
of five million, so a random function of seven or eight atoms is declined with the reason while every
textbook size (up to six atoms) answers in under a hundred thousand.  A graded truth value is declined
too, since a two-level form is a two-valued notion:

```scala mdoc
minimalForm(Parser.parse("truth(0.3) and p").get, conjunctive = false)
```

The search itself — a [branch and bound](https://en.wikipedia.org/wiki/Branch_and_bound) — keeps
every minimal cover, to count them, so it uses no shortcut that could drop one: a dominated column is
kept, and the bound prunes only what is strictly dearer.  Don't-care sets
and multi-output minimisation are not offered.

## Equivalence

`==` between two formulas compares *values*, and a connective is not even an operand of it; whether two
formulas say the same thing is a different relation,
[logical equivalence](https://en.wikipedia.org/wiki/Logical_equivalence).  `equivalent(f, g)` answers it: `true` when the
two agree on every assignment of their free names as booleans, `false` as soon as one row differs.
A name bound in the session is read as its value and is not enumerated.  It is crisp only, like
`cnf`: past the table's 16 names, or on a row that is no boolean (a graded value, a relation — names
are enumerated *as booleans*, so `x > 0` has no row), the call stays as written and a note says why.
`detailed` carries the first differing row, in the order of `truthTable`:

```scala mdoc
_Equivalent(Implies(a, b), Or(Not(a), b)).eval(env)
_Equivalent(And(a, b), Or(a, b)).eval(env)
_Equivalent(And(a, b), Or(a, b)).detailed(env)
_Equivalent(a, _Truth.Unknown).detailed(env)
```

At the prompt a differing pair names its row:

```
leonardo> equivalent(p and q, p or q)
false
  note: equivalent: not equivalent at p = false, q = true (the left side is false, the right side is true)
```

## Truth tables

`truthTable` enumerates every boolean assignment of a variable list (up to 16
variables) and evaluates the expression under each; rows that cannot reduce to a
boolean yield `None`:

```scala mdoc
truthTable(Xor(a, b), List(a, b))
```

The REPL command `truth <expr>` prints the same table over the expression's free
variables:

```
leonardo> truth a and b
a     b     | (a and b)
false false | false
false true  | false
true  false | false
true  true  | true
```

The header is the formula **as typed**: with `f := a and b` and `g := a or b`, `truth f xor g` heads its
column `(f xor g)`, not the two definitions substituted in full, while the columns are still the atoms.
A row that does not reduce shows `?`; when that is because a name inside a relation was enumerated as a
boolean — `x > 0` is not a proposition — a note names the first such operand:

```
leonardo> truth x > 0 or y
...
  note: truth enumerates names as booleans; x > 0.0 is not a proposition
```

Under `pretty on` a formula is written the way a logician writes it, with the fewest brackets the
grammar's precedence allows: `p and q or r`, not `((p and q) or r)`.
