---
title: Number theory
nav_order: 10
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Number theory
<div style="clear:both"></div>

Whole numbers have questions of their own: what divides what, which are
[prime](https://en.wikipedia.org/wiki/Prime_number), what a number leaves when it is divided by
another. This page covers the functions that answer them, and the counting sequences that are not
[linear recurrences](sequences.md).

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING: executes the REPL transcripts below, so they are the REPL's own output.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

**Use them under `exact on`.** The examples below do. Outside exact mode the same functions answer in
decimals (`gcd(84, 30)` is `6.0`), and a whole number above 2<sup>53</sup> is refused, because a
`Double` that large no longer says which whole number was meant.

## Divisors and primes

```scala mdoc:passthrough
lesson.show("exact on", "gcd(84, 30)", "lcm(4, 6, 10)", "factorint(360)", "totient(360)")
```

- `gcd` and `lcm` take two or more numbers: the
  [greatest common divisor](https://en.wikipedia.org/wiki/Greatest_common_divisor) and the
  [least common multiple](https://en.wikipedia.org/wiki/Least_common_multiple).
- `factorint(n)` is the [factorisation](https://en.wikipedia.org/wiki/Integer_factorization): one row
  `[prime, exponent]` for each prime, so the answer above reads 360 = 2³·3²·5.
- `totient(n)` is [Euler's totient](https://en.wikipedia.org/wiki/Euler%27s_totient_function), how many
  of 1, …, n share no factor with `n`.

```scala mdoc:passthrough
lesson.show("isprime(97)", "isprime(2^61 - 1)", "isprime(2^89 - 3)", "isprime(2^89 - 1)")
```

**`isprime` answers only what is proven.** The
[Miller–Rabin test](https://en.wikipedia.org/wiki/Miller%E2%80%93Rabin_primality_test) proves a number
composite at any size, and with its first thirteen prime bases it proves a number prime below
3.3·10<sup>24</sup>. A larger number that passes is very probably prime, which is not an answer, so the
call stays as written and the note says so.

`primepi(x)` counts the primes up to `x`, the
[prime-counting function](https://en.wikipedia.org/wiki/Prime-counting_function) π(x), without listing
them. The [logarithmic integral](https://en.wikipedia.org/wiki/Logarithmic_integral_function) `li(x)` is
its classical approximation:

```scala mdoc:passthrough
lesson.show("primepi(10^6)", "primepi(10^9)", "exact off", "li(10^6)", "exact on")
```

## Modular arithmetic

`modinv(a, m)` is the [inverse of `a` modulo `m`](https://en.wikipedia.org/wiki/Modular_multiplicative_inverse):
the number that gives remainder 1 when multiplied by `a` and divided by `m`.

`crt(remainders, moduli)` is the
[Chinese remainder theorem](https://en.wikipedia.org/wiki/Chinese_remainder_theorem). Its classical
problem asks for a number that leaves 2 when divided by 3, 3 when divided by 5 and 2 when divided by 7:

```scala mdoc:passthrough
lesson.show("modinv(3, 11)", "modinv(6, 9)", "crt([[2, 3, 2]], [[3, 5, 7]])", "crt([[3, 5]], [[4, 6]])", "crt([[1, 2]], [[4, 6]])")
```

The answer is the smallest one that is not negative; adding the moduli's least common multiple gives
the others. The moduli may share a factor, as 4 and 6 do, when the remainders agree on it. In the last
line they do not: one asks for an odd number and the other for an even one.

The remainder itself is [`mod(a, m)`](cheatsheet.md).

## Continued fractions and Farey sequences

`cfrac(x)` is the row of partial quotients of the
[continued fraction](https://en.wikipedia.org/wiki/Simple_continued_fraction) of a rational number, so
415/93 = 4 + 1/(2 + 1/(6 + 1/7)). `farey(n)` is the
[Farey sequence](https://en.wikipedia.org/wiki/Farey_sequence) of order `n`: every fraction between 0
and 1 with a denominator up to `n`, in order.

```scala mdoc:passthrough
lesson.show("cfrac(415/93)", "cfrac(-7/3)", "farey(5)", "cfrac(2^(1/2))")
```

A decimal is read as the simplest fraction within its rounding, so outside exact mode `cfrac(0.1)` is
the expansion of 1/10. The continued fraction of an irrational number has no end, so an exact one is
refused.

## Counting sequences

| Function | Meaning | First terms, from 0 |
|---|---|---|
| `bernoulli(n)` | [Bernoulli number](https://en.wikipedia.org/wiki/Bernoulli_number), with `bernoulli(1)` equal to -1/2 | 1, -1/2, 1/6, 0, -1/30 |
| `bell(n)` | [Bell number](https://en.wikipedia.org/wiki/Bell_number): the ways to split `n` things into groups | 1, 1, 2, 5, 15, 52 |
| `partitions(n)` | [Partition number](https://en.wikipedia.org/wiki/Partition_function_(number_theory)): the ways to write `n` as a sum, the order not counting | 1, 1, 2, 3, 5, 7 |
| `stirling2(n, k)` | [Stirling number of the second kind](https://en.wikipedia.org/wiki/Stirling_numbers_of_the_second_kind): the ways to split `n` things into `k` groups | |
| `stirling1(n, k)` | [Stirling number of the first kind](https://en.wikipedia.org/wiki/Stirling_numbers_of_the_first_kind), signed: the coefficient of xᵏ in x(x-1)…(x-n+1) | |

```scala mdoc:passthrough
lesson.show("bernoulli(12)", "partitions(100)", "bell(10)", "tabulate(stirling2(5, k), k, 0, 5)", "sum(stirling2(5, k), k, 0, 5)", "bell(5)", "tabulate(stirling1(5, k), k, 0, 5)")
```

Some authors take `bernoulli(1)` as +1/2 and the Stirling numbers of the first kind without their sign,
as a count of [permutations](https://en.wikipedia.org/wiki/Permutation) with `k` cycles: `abs` gives
that count.

## Limits

Factoring is easy until the number is a product of two large primes, and then it is out of reach. Each
call has a budget of work, `MaxNumberTheoryWork`, and stops with a note when it is spent:

```scala mdoc:passthrough
lesson.show("factorint(2^67 - 1)", "factorint(1000000000039*1000000000061)")
```

`primepi` is held to `MaxPrimeCount`, a row to `MaxTabulateTerms` (1000 entries, so `farey(56)` is the
longest), and an index to `MaxExactSequenceIndex` (10 000). A program raises or lowers any of them with
`env.withLimit(Limit.MaxNumberTheoryWork, 1000000000L)`.

## From Scala

The functions are also in the package `numbertheory`, over `BigInt`. Each answers an `Either`, with the
reason on the left:

```scala mdoc
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.numbertheory.*

val env = Environment()

factorise(BigInt(360), env)
chineseRemainder(Vector(BigInt(2), BigInt(3), BigInt(2)), Vector(BigInt(3), BigInt(5), BigInt(7)), env)
modularInverse(BigInt(6), BigInt(9), env).left.map(_.reason)
```
