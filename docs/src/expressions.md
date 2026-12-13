---
title: Expressions & Evaluation
nav_order: 4
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Expressions & Evaluation
<div style="clear:both"></div>

*Calling this from Scala? **[L1 — Reading an expression](lessons/l1.md)** and
**[L2 — The dual evaluation model](lessons/l2.md)** introduce the tree and its evaluation; at the
prompt, **[R2 — Expressions and free variables](lessons/r2.md)** does the same. This page is the
reference.*

**An expression is a tree, and evaluating it answers either a value or a smaller tree.** The
parser turns text into an [abstract syntax tree](https://en.wikipedia.org/wiki/Abstract_syntax_tree)
of `_Expression` nodes; `eval` reduces it as far as the bindings allow, and whatever cannot be
reduced — a [free variable](https://en.wikipedia.org/wiki/Free_variables_and_bound_variables), an
operation that is undefined at the point, a computation the library cannot certify — stays as an
expression rather than becoming an error, an infinity or a guess. Numbers come in tiers: a
`Double` by default, and in **exact mode** a [rational number](https://en.wikipedia.org/wiki/Rational_number)
or a square-root surd that is never rounded. The same rule covers every page of this site: a
call that cannot be answered correctly comes back unevaluated, and at the REPL a note says why.

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.scalar.*
```

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING: executes the REPL transcripts below, so they are the REPL's own output.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

## The expression hierarchy

Every node in the AST extends `_Expression`. The main families are:

| Type | Examples |
|------|---------|
| **Values** (`_Value`) | `_Number(d)`, `_Rational`, `_Surd`, `_Complex(re, im)`, `_Based`, `_MatrixValue`, `_Bool`, `_Truth`, `_Interval`, `_Distribution` |
| **Atoms** | `_Variable("x")`, the named constants `_Constant` (`pi`, `e`, `eulergamma`, `goldenratio`) |
| **Operations** | `Sum`, `Product`, `Ratio`, `Power` |
| **Functions** | `Sin`, `Cos`, `Tg`, `Exp`, `Ln`, `LogBase`, `Asin`, `Acos`, `Atan`, `Abs`, the hyperbolic and reciprocal families, the integer parts, the special functions |
| **Functionals** | `_Derivative`, `_Integral`, `_DefIntegral`, `_Limit`, `_Taylor`, `_Laplace`, … |

All nodes are [immutable](https://en.wikipedia.org/wiki/Immutable_object); the tree is
value-typed and safe to share across threads. Subtraction has no node of its own: `a - b` is
`a + (-1)·b`, which is why a printed difference reads `(a + (-1.0 * b))` unless `pretty on` asks
the REPL for the conventional notation.

## The dual eval model

Every `_Expression` implements:

```scala
def eval(env: Environment): Either[_Expression, _Value]
```

`Right[_Value]` means the expression reduced to a concrete result.
`Left[_Expression]` means it stayed symbolic: variables remain free, or the operation is
undefined at the point — `1/0` and `ln(0)` stay symbolic rather than throwing or producing
an infinity.

**A fractional power of a negative number is the principal complex value**: `(-8)^(1/3)` is
`1 + 1.732i`, `e^(ln(-8)/3)`, not the real [cube root](https://en.wikipedia.org/wiki/Cube_root)
`-2`, and an odd denominator makes no exception.  Every tier follows it — evaluation, series,
`limit` and the definite integral — while `domain` reports where the value is *real* (`x >= 0`
for `x^(1/3)`).  The real cube root of a negative `x` is written `-(-x)^(1/3)`.  For the same
reason a LaTeX rendering keeps `x^{1/3}` unless the base cannot be negative, since
`\sqrt[3]{x}` reads as the real root.

```scala mdoc:silent
val x = _Variable("x")
val y = _Variable("y")
val env = new Environment()
```

A plain variable without a binding stays left (symbolic):

```scala mdoc
x.eval(env)
```

A constant folds immediately to right:

```scala mdoc
_Number(42.0).eval(env)
```

A compound expression reduces as far as the bindings allow:

```scala mdoc
val expr = Sum(Product(_Number(2.0), x), y)
// 2x + y — both free, stays symbolic
expr.eval(env)
```

Bind `x` only — `y` remains free:

```scala mdoc
val envX = new Environment(5, Map("x" -> _Number(3.0)))
expr.eval(envX)
```

Bind both — reduces to a number:

```scala mdoc
val envXY = new Environment(5, Map("x" -> _Number(3.0), "y" -> _Number(1.0)))
expr.eval(envXY)
```

At the REPL the same model is what `:=` exposes: a right-hand side with no free name becomes a
value, one with free names a **late-bound definition** that follows later changes to them, and
`f(x) := …` defines a function applied by `f(2)` or `f(x + h)` (several parameters with
`g(x, y) := …`). See [REPL](repl.md) for the full command language.

```scala mdoc:passthrough
lesson.show("area := pi * r^2", "r := 2", "area", "f(x) := x^3 - 2*x", "f(2)", "derive(f, x)")
```

## Free variables

Every node caches its free variable set after the first traversal (`O(1)` thereafter):

```scala mdoc
expr.freeVars
```

```scala mdoc
_Number(1.0).freeVars
```

`freeVars` reports **occurrence, not dependence**: `integral(x, x, 0, 1)` reports `x` although
its value does not depend on it, since a binder is not a child of its node.

## Named constants

`pi`, `e`, `eulergamma` ([Euler's constant](https://en.wikipedia.org/wiki/Euler%27s_constant) γ)
and `goldenratio` (the [golden ratio](https://en.wikipedia.org/wiki/Golden_ratio) φ) are
**symbols**, with the glyphs `π`, `γ` and `φ` as aliases; the ASCII name is what is printed and
saved, and `gamma` and `phi` stay free for use as variable names. Outside exact mode each
evaluates to its `Double`, so numeric results are what they always were; in exact mode a formula
keeps `pi` and the functions answer exactly where a rule knows the value — `sin(pi/6)` is `1/2`,
`tan(pi/4)` is `1`, `ln(e^3)` is `3` — while `goldenratio` evaluates to the exact surd
`1/2 + √5/2`. `i` is the imaginary unit and `inf` positive infinity (see
[Equations & Complex Numbers](equations.md)).

## Exact arithmetic

**Exact mode is a decision made when the text is parsed.** With `exact on` (or
`Parser.parse(s, Some(digits))` in a program) a literal is read *as written*: `0.1` is one
tenth, not the nearest binary [floating-point](https://en.wikipedia.org/wiki/Floating-point_arithmetic)
number, and `+ − × ÷` and integer powers on rationals stay rational. Square roots stay exact too:
a [quadratic surd](https://en.wikipedia.org/wiki/Quadratic_irrational_number) `a + b√d` is a value
of its own (`_Surd`), typed with the `√` sign, so a quadratic's roots, a 2-norm or a standard
deviation come back exact. Any other irrational — `exp(1)`, `ln(2)`, a cube root, the reading of
`pi` where a number is needed — is computed with
[arbitrary-precision arithmetic](https://en.wikipedia.org/wiki/Arbitrary-precision_arithmetic) to
the **working precision** (`exact precision n`, 30 digits by default, at most 1000) and then
continues as an exact rational. The working precision is a different quantity from the display
precision: showing five decimals of a value computed to thirty is the normal case.

Think of three friends sharing a pizza. Cut into exact thirds, the three slices are the whole
pizza; cut with a ruler into pieces of 0.333, a thin sliver is left on the tray however carefully
it is measured. An exact rational is the third; a decimal is the 0.333, close enough to eat and
never quite the whole.

![A single-panel cartoon at a round pizzeria table. Three cheerful friends each hold a large slice of pizza; on the tray in the middle lies only one very thin strip of pizza, no wider than a pencil. A smiling waiter in a white apron stands beside them with a pizza cutter in one hand and a long wooden ruler in the other. The caption reads: "Three pieces of 0.333, as ordered. The sliver is on the house."](art/expressions-comic.jpg)

```scala mdoc:passthrough
lesson.show("exact on", "0.1 + 0.2 == 0.3", "1/3 + 1/6", "√8 * √2", "(1 + √5)/2 - goldenratio", "sin(pi/6)", "pi/2")
```

Two exact values compare **equal when they agree to the working precision**, because every
irrational in the exact tier is a reading at that precision: `(2^(1/3))^3 == 2` is `true`, and the
REPL notes that the working precision, not exact equality, decided. A value that is an integer
only as such a reading counts as that integer wherever an integer is needed — `floor`, `mod`, a
`sum` bound, a matrix dimension — so `floor((3^(1/3))^3)` is `3`, while a true exact value beside
an integer keeps its side:

```scala mdoc:passthrough
lesson.show("floor((3^(1/3))^3)", "floor(3 - 1/10^40)", "exact off")
```

The algebra's own rules ask the same question of a number inside an expression (whether an exponent is whole, a
factor `1`) and answer it **at the working precision**: an exact value that agrees with a non-zero integer to the
working precision is that integer, so `x^(ln(8)/ln(2))` is `x^3` to `simplify`, `expand` and `==`, while
`x^(2 + 2/10^20)` is no square at 30 digits and stays a power. A rule cannot read the value again, so a true exact
value closer to an integer than the working precision counts as the integer there; raise `exact precision` to tell
them apart. **Zero is exact**: `1/10^40` is never `0` to a rule, since agreeing with zero would be a threshold on the
size of a number rather than on its precision.

Outside exact mode no rational is ever built, so the `Double` path is unchanged. **The way back
from a decimal is `rationalize(x[, digits])`**, asked for and never automatic: each decimal
becomes the simplest fraction within the requested digits, and under `exact on` the REPL offers
it when an exact input came back as decimals that look exact.

```scala mdoc:passthrough
lesson.show("rationalize(0.375)", "rationalize(3.14159265, 3)")
```

## Integer parts, absolute value and order

`floor(x)`, `ceil(x)` and `round(x)` are the [integer parts](https://en.wikipedia.org/wiki/Floor_and_ceiling_functions),
and `mod(a, b)` is `a − b·floor(a/b)`, the [remainder](https://en.wikipedia.org/wiki/Modulo) with
the **sign of the divisor**. **`round` sends a tie away from zero** (`round(2.5)` is `3`), the
convention of C, MATLAB and Excel; Python and numpy round half to even, and the two disagree on
every tie. All four are exact on exact input — a surd is decided by integer arithmetic, never by
its decimal reading — and act element-wise on a matrix. In `Double`, `mod` is the exact remainder
with its sign adjusted, never `x − y·floor(x/y)`, which loses every digit once `x/y` passes 2⁵³.
A zero divisor, an infinite operand or a complex one stays unevaluated.

```scala mdoc:passthrough
lesson.show("floor(-2.5)", "round(2.5)", "round(-2.5)", "mod(-7, 3)", "mod(7, -3)")
```

A last argument names another [rounding mode](https://en.wikipedia.org/wiki/Rounding): a tie goes
`away` from zero (the default), to the `even` neighbour, `up` towards +∞ or `down` towards −∞, and
`zero` truncates towards zero. `round(x, n)` rounds to `n` decimals (a negative `n` to tens,
hundreds, …), and a mode may follow it. A `Double` is rounded as the binary number it holds, so
`round(2.675, 2)` is `2.67`: the `Double` written `2.675` lies just below the tie.

```scala mdoc:passthrough
lesson.show("round(2.5, even)", "round(-2.5, up)", "round(-2.7, zero)", "round(3.14159, 2)", "round(0.125, 2, even)")
```

`abs(x)` is the [absolute value](https://en.wikipedia.org/wiki/Absolute_value), and the modulus
of a complex number. `maximum(a, b, …)` and `minimum(…)` take the larger or smaller of their
arguments, element by element on matrices; `max(v)` and `min(v)` reduce one array to its extreme
entry; `clamp(x, lo, hi)` saturates. Only real numbers have an order, so a complex value, a truth
value or a name with no value yet leaves them unevaluated. Their derivatives and points of
non-differentiability are on the [Calculus](calculus.md) page.

## Simplification

`simplify` performs a single structural pass — identity and absorbing elements,
[constant folding](https://en.wikipedia.org/wiki/Constant_folding), inverse function pairs, the
ratio spellings of the reciprocal functions (`1/cos(x)` is `sec(x)`) — and `simplifyFully`
repeats it until the tree stops changing. Both are [memoised](https://en.wikipedia.org/wiki/Memoization)
and neither consults the bindings:

```scala mdoc
simplify(Sum(x, _Number(0.0))).toString
```

```scala mdoc
simplify(Product(_Number(1.0), x)).toString
```

```scala mdoc
// Constant folding
simplify(Sum(_Number(3.0), _Number(4.0))).toString
```

```scala mdoc
// Inverse function pairs
simplify(Ln(Exp(x))).toString
```

The REPL's `simplify` command does more. It evaluates every node bottom-up first, ignoring the
bindings, so `simplify e` is never less reduced than `e` (a `derive`, `solve` or `det` inside it
answers), and it then collects [like terms](https://en.wikipedia.org/wiki/Like_terms), reads
`sin²u + cos²u` as `1` (the [Pythagorean identity](https://en.wikipedia.org/wiki/Pythagorean_trigonometric_identity))
and cancels the factors every term of a quotient's numerator shares with its denominator.
Nothing else's printed form changes: a subtree is replaced only when something combined.

```scala mdoc:passthrough
lesson.show("simplify 2*x + 3*x - x", "simplify ((x + h)^2 - x^2)/h", "simplify 3*sin(t)^2 + 3*cos(t)^2")
```

## Expansion

`expand` applies the [distributive law](https://en.wikipedia.org/wiki/Distributive_property),
expands integer powers of sums up to the 20th, and collects like terms as it goes, so
`(a + b)^20` is 21 terms. An answer that is a [polynomial](https://en.wikipedia.org/wiki/Polynomial)
in **one** variable is written by descending degree, the textbook form; with several variables the
terms keep the order they first appear in. A sum over a numeric divisor is divided term by term
(`(4x + 6y)/2` expands to `2x + 3y`). A product whose expansion would be deeper than the
library's limit of 200 levels (a sum is as deep as it has terms) is left as written rather than
built; at the REPL a note says so:

```scala mdoc
val a = _Variable("a")
val b = _Variable("b")
expand(Power(Sum(a, b), _Number(2.0))).toString
```

```scala mdoc
expand(Product(Sum(a, _Number(1.0)), Sum(b, _Number(2.0)))).toString
```

## Environment and precision

`Environment` is immutable. `withBinding` returns a new instance — the original
is unchanged, making concurrent evaluation safe:

```scala mdoc:silent
val base = new Environment(5, Map("x" -> _Number(1.0)))
val withY = base.withBinding("y", _Number(2.0))
```

```scala mdoc
base.isBound("y")
```

```scala mdoc
withY.isBound("y")
```

The `precision` field controls rounding at display time only — no precision is
lost during intermediate computation:

```scala mdoc
_Number(math.Pi).display(3)
```

```scala mdoc
_Number(math.Pi).display(10)
```

It is read in three other places, none of which rounds a value. It is the tolerance of `=` and
`==` (`|a − b| ≤ 0.5·10⁻ᵖ`, so `sin(pi) = 0` is `true`), and it is the accuracy every certified
numeric method is asked for: the definite integral, the ODE integrator, `minimize`, `qp`,
`nsolve` and the rest check their answer against it and decline when it fails. Raising it does
more work; it never makes an answer less trustworthy.

**Every work or size cap is a budget in the environment** (`env.limits`): a matrix's cell count,
a series order, an exact fraction's bit size, an ODE's steps, about sixty-five in all, with
defaults measured in the browser. A program raises one with `env.withLimit(Limit.MaxQpVariables,
2000)`; a call past its budget declines with the budget named, never with a partial answer.

## Intervals

An interval `[lo, hi]` is a value whose endpoints are **rigorous bounds**: every operation
returns an interval guaranteed to contain every value the operation can take on its operands —
[interval arithmetic](https://en.wikipedia.org/wiki/Interval_arithmetic). Each endpoint is
rounded *outward* — down at the bottom, up at the top — so the answer holds whatever rounding the
arithmetic did on the way. It answers a question the exact tier does not: not "what is this
number exactly" but "what can this result be, given ranges for its inputs".

```scala mdoc:silent
import it.grypho.scala.leonardo.parser.Parser
def interval(s: String) = Parser.parse(s).get.eval(new Environment())
```

```scala mdoc
interval("[1, 2] * [-1, 3]")
interval("[-2, 1]^2")
interval("sin([0, pi])")
```

The last two show the parts that are easy to get wrong. An even power through zero starts at
`0`, not at `1`, and `sin` reaches its maximum *inside* `[0, π]`, so the range is `[0, 1]`,
not the values at the two ends. Its lower bound is exactly `0`, the value at `0`, which is
known exactly and so is not widened; at the other end `pi` is the nearest `Double`, whose sine
is a positive `10⁻¹⁶`.

An interval never learns that two of its occurrences are the same quantity, so `x - x` over
`[1, 2]` is `[−1, 1]`, not `0`. That is correct interval arithmetic, not a defect: each
occurrence ranges over the interval independently.

```scala mdoc
interval("[1, 2] - [1, 2]")
```

What stays symbolic, by design:
- a divisor containing zero, whose quotient is two rays rather than an interval;
- a function outside its domain, such as `ln([−1, 1])`, or `tan` across a pole;
- a function with no interval rule. The covered ones are `exp`, `ln`, `log`, `sin`, `cos`,
  `tan`, `asin`, `acos`, `atan`, `sinh`, `cosh`, `tanh`, `abs` and powers.

Comparisons answer `true` or `false` only when the relation holds for every pair of points, and
`unknown` otherwise: `[1, 3] < [2, 4]` is `unknown`. Beside a value that has no real bounds — a
complex number, a matrix, a truth value — a relation is not a question about points at all, so
`[1, 2] = 2i` stays as written rather than being answered `unknown`.

Interval endpoints written in exact mode are exact rationals, combined exactly and bounded
through arbitrary-precision arithmetic where an operation leaves the rationals. An interval is
a result, never an operand of symbolic algebra: `simplify` and `expand` do not reason about one,
and it never reads as a single number anywhere a number is expected.
