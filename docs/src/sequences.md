---
title: Numeric sequences
nav_order: 9
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Numeric sequences
<div style="clear:both"></div>

Leonardo is named after Leonardo Pisano, so the Fibonacci numbers had better work. This page
covers the named [recurrences](https://en.wikipedia.org/wiki/Recurrence_relation), the
combinatorial functions, and the three constructs that turn an indexed term into a row, a sum or a
product: `tabulate`, `sum` and `product`. **Exact input stays exact** throughout, which matters
here more than anywhere, since the numbers grow past what a `Double` can hold within a few dozen
terms.

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.scalar.*

val env = new Environment()
val k   = _Variable("k")
```

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING: executes the REPL transcripts below, so they are the REPL's own output.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

## Why "numeric" and not "integer"

A [linear recurrence](https://en.wikipedia.org/wiki/Linear_recurrence_with_constant_coefficients)
needs only addition and multiplication, so it is closed over whatever its seeds are.
`fib(5, 1.5, -pi)` is as meaningful as `fib(5)`, and with exact seeds the exact tier carries the
result through unrounded. Restricting these to integers would be a choice with nothing to
recommend it — hence *numeric* sequences.

The word **series** is deliberately avoided here: in this library it already means the
analytic expansions (Taylor, Fourier, Laurent) described under
[Calculus](calculus.md).

## Fibonacci and its relatives

```scala mdoc
_Sequence(SeqKind.Fibonacci, _Number(10.0)).eval(env)
```

**Indexing is the standard one** — `x(0) = 0`, `x(1) = 1`, so `fib(10) = 55`, agreeing with
[OEIS A000045](https://oeis.org/A000045) and every published table. The "classic rabbit"
pair is written explicitly as `fib(n, 1, 1)`, which is this same sequence shifted by one:
`fib(n, 1, 1) = fib(n+1)`.

All four named sequences are one node over `x(k) = p·x(k-1) + q·x(k-2)`, differing only in
their seeds and coefficients — so each keeps its own name when printed or saved, while the
recurrence has a single definition:

| Function | Sequence | Seeds `(a, b)` | `(p, q)` | First terms |
|---|---|---|---|---|
| `fib(n)` | [Fibonacci](https://en.wikipedia.org/wiki/Fibonacci_sequence) | `(0, 1)` | `(1, 1)` | 0, 1, 1, 2, 3, 5, 8 |
| `lucas(n)` | [Lucas](https://en.wikipedia.org/wiki/Lucas_number) | `(2, 1)` | `(1, 1)` | 2, 1, 3, 4, 7, 11 |
| `pell(n)` | [Pell](https://en.wikipedia.org/wiki/Pell_number) | `(0, 1)` | `(2, 1)` | 0, 1, 2, 5, 12, 29 |
| `jacobsthal(n)` | [Jacobsthal](https://en.wikipedia.org/wiki/Jacobsthal_number) | `(0, 1)` | `(1, 2)` | 0, 1, 1, 3, 5, 11 |

So `lucas(n)` and `fib(n, 2, 1)` are the same number by construction, and `fib(n, a, b)`
covers any other pair of seeds you care to supply:

```scala mdoc:passthrough
lesson.show("fib(10)", "fib(10, 1, 1)", "lucas(10)", "fib(10, 2, 1)", "fib(5, 1.5, -pi)")
```

## Exactness

A `Double` holds Fibonacci numbers exactly only up to `F(78)`; `F(79) = 14472334024676221`
exceeds 2<sup>53</sup>. In exact mode the computation runs over arbitrary-precision integers
instead, so the answer is right rather than merely close. The index is capped at 10 000:

```scala mdoc:passthrough
lesson.show("fib(100)", "exact on", "fib(100)", "exact off")
```

[Binet's formula](https://en.wikipedia.org/wiki/Fibonacci_sequence#Closed-form_expression)
`φⁿ/√5` is deliberately *not* used: it is elegant, inexact, and drifts from the true value
around `n = 70`.

## Combinatorial functions

| Function | Meaning | Reference |
|---|---|---|
| `binom(n, k)` | binomial coefficient, generalised to a real upper index | [Binomial coefficient](https://en.wikipedia.org/wiki/Binomial_coefficient) |
| `catalan(n)` | `binom(2n, n)/(n+1)` | [Catalan number](https://en.wikipedia.org/wiki/Catalan_number) |
| `harmonic(n)` | `1 + 1/2 + … + 1/n` | [Harmonic number](https://en.wikipedia.org/wiki/Harmonic_number) |

`harmonic` is rational-valued, which makes it a natural showcase for the exact tier —
`harmonic(4)` is `25/12`, not `2.0833…` — and it agrees with the
[digamma](https://en.wikipedia.org/wiki/Digamma_function) function already in the library by
`H(n) = ψ(n+1) + γ`.

`binom` uses the [falling factorial](https://en.wikipedia.org/wiki/Falling_and_rising_factorials),
so a real upper index works: `binom(-1, 3) = -1`. Its lower index must be a whole number; in exact
mode a value that is a whole number only as a working-precision reading counts as that number,
while a true non-integer leaves the call unevaluated.

```scala mdoc:passthrough
lesson.show("binom(10, 3)", "binom(-1, 3)", "binom(0.5, 2)", "catalan(5)", "exact on", "harmonic(4)", "exact off")
```

## `tabulate` — a row of terms

`tabulate(e, k, lo, hi)` evaluates `e` at each integer `k` in `[lo, hi]` and returns a 1×n
matrix. It is **not specific to the sequences**: every function in the library gains a
tabulated form from it.

```scala mdoc
_Tabulate(_Sequence(SeqKind.Fibonacci, k), k, _Number(0.0), _Number(10.0)).eval(env).toExpression.toString
```

```scala mdoc:passthrough
lesson.show("tabulate(binom(4, k), k, 0, 4)", "tabulate(k^2, k, 1, 5)", "at(tabulate(fib(k), k, 0, 10), 1, 11)")
```

The first is a row of [Pascal's triangle](https://en.wikipedia.org/wiki/Pascal%27s_triangle), and
the last reads the eleventh entry: indices are 1-based. The result is an ordinary matrix, so
indexing with `at`, tuple assignment, the matrix operations and `:save` all work on it unchanged.
`k` is a binder — it belongs to the `tabulate` and is never substituted from outside — and each
index is built in the term's tier, so an exact term stays exact. The number of terms is capped
at 1000, so a mistyped bound declines rather than building an unbounded row, and the REPL says
so in a note rather than echoing the call back silently:

```scala mdoc:passthrough
lesson.show("tabulate(k, k, 1, 1001)")
```

## `sum` and `product` — the terms folded

The same shape, folding the terms rather than listing them —
[summation](https://en.wikipedia.org/wiki/Summation) and the
[product](https://en.wikipedia.org/wiki/Product_(mathematics)) of a sequence:

```scala mdoc
_Reduction(ReduceKind.Sum, Power(k, _Number(2.0)), k, _Number(1.0), _Number(4.0)).eval(env)
```

```scala mdoc:passthrough
lesson.show("sum(k, k, 1, 100)", "product(k, k, 1, 5)", "sum(binom(4, k), k, 0, 4)")
```

Three things follow the library's usual conventions rather than needing to be remembered
separately. **An exact term stays exact** — under `exact on`, `sum(1/k, k, 1, 3)` is `11/6`,
not a decimal. **Symbolic terms expand**, and `simplify` then collects them. And
**an [empty range](https://en.wikipedia.org/wiki/Empty_sum) is the identity** — `sum(…, k, 1, 0)`
is `0` and the empty product is `1` — so a base case reads correctly instead of declining:

```scala mdoc:passthrough
lesson.show("exact on", "sum(1/k, k, 1, 3)", "exact off", "sum(k*x, k, 1, 3)", "simplify sum(k*x, k, 1, 3)", "sum(k, k, 1, 0)", "product(k, k, 1, 0)")
```

### Closed forms over a symbolic bound

**A `sum` whose bound is not a number is closed when its summand allows it**: a polynomial in the
index whose coefficients are free of it, by [Faulhaber's formula](https://en.wikipedia.org/wiki/Faulhaber%27s_formula)
(exact Bernoulli coefficients, powers up to 20), and a geometric term `c·r^(a·k + b)` or
`c·exp(a·k + b)` whose ratio is a number other than 1, as a
[geometric series](https://en.wikipedia.org/wiki/Geometric_series); a sum of such terms closes term
by term. Anything else stays unevaluated. The closed form is what lets `limit` take the limit of a
Riemann sum (see [Calculus](calculus.md)):

```scala mdoc:passthrough
lesson.show("sum(k, k, 1, n)", "sum(k^2, k, 1, n)", "sum(2^k, k, 0, n)", "sum(sin(k), k, 1, n)", "exact on", "sum(k^2, k, 1, n)", "exact off")
```

The Bernoulli, Stirling, Bell and partition numbers are on the [Number theory](numbertheory.md) page.

### Size caps

The same 1000-term cap applies to a numeric range, with the same note. **Symbolic terms are held
to a tighter bound**: an expanded sum is as deep as it has terms, and the library accepts no
expression deeper than 200 levels — the browser's `simplify` cannot walk much past 250 — so a
symbolic sum of 300 terms declines, while the numeric `sum(k, k, 1, 1000)`, which builds no such
tree, still answers:

```scala mdoc:passthrough
lesson.show("sum(k*x, k, 1, 300)", "sum(k, k, 1, 1000)")
```

A product that **overflows** is a different matter: `product(k, k, 1, 171)` answers `inf`, the
floating-point arithmetic's own answer (`1e308 * 10` is `inf` too), while `fact(171)` declines,
because the factorial kernel knows `171!` is beyond a `Double` and says so rather than computing
it. Under `exact on` both give the exact integer.
