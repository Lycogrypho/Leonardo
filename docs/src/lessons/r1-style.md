---
title: "R1 — Five minutes (style pilot)"
nav_exclude: true
---

<!-- Style pilot (F_0518): lesson R1 rewritten in the METHODOLOGY-WRITING §15 draft style, for comparison with
     r1.md.  The same content, transcripts, comic and exercises; only the prose changes.  Left out of the
     navigation. -->

# R1 — Five minutes

**Goal:** what is Leonardo for? In five minutes you will see the answer, before you learn anything else about it.

Open the [browser REPL](https://lycogrypho.github.io/Leonardo/app/) in another tab. There is nothing to install
and nothing to configure. Type each line below at the `>` prompt, and compare your answer with the one on this
page.

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING, NOT PART OF THE LESSON.
// `mdoc:invisible` removes this block from the published page, so a reader never sees it.
// It runs the transcripts below against a real REPL session when the site is built, which is
// what makes every answer on this page the library's own rather than something typed by hand.
// `Lesson` is docs/helper/scala/Lesson.scala -- on the docs build classpath only, never shipped.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

## It is a calculator

Let's start with arithmetic that any calculator can do:

```scala mdoc:passthrough
lesson.show("2 + 3 * 4", "(1 + 2)^10", "sin(pi/2)")
```

Leonardo follows the usual order of operations, so it computes `3 * 4` before the addition. Brackets work as you
expect, and the constants `pi` and `e` are already defined.

You might ask: why `14.0` and not `14`? Every ordinary number here is a decimal, so a whole result still prints
with its decimal part. It is better to notice this now than to wonder about it later. [R8](r8.md) shows how to get
`14`, and exact fractions, when you want them.

So far Leonardo answers like a calculator. Now let's ask it something that a calculator cannot answer.

## It is not only a calculator

What is the derivative of `x^2 + 3x`? A calculator needs a number for `x` before it can answer anything. Let's
ask Leonardo:

```scala mdoc:passthrough
lesson.show("derive(x^2 + 3x, x)")
```

There is no value for `x` here, so there is no number to give. Instead, Leonardo answered with the derivative
itself. The answer is an expression, not a number.

This is the one idea to take from this lesson:

> **When Leonardo can compute a number, it does. When it cannot, it does the algebra and gives you back an
> expression.**

Think of a tailor. One customer gives his measurements, and he leaves with finished trousers. Another customer
gives none, so he leaves with a paper sewing pattern. The pattern becomes trousers of any size as soon as the size
is known. The pattern is the expression, and the size is the value of `x`. The general work is done once, and it
can give a number for any `x`.

![A single-panel cartoon in a tailor's shop. Behind a long wooden counter a cheerful tailor with a tape measure round his neck hands, on the left, a pair of finished grey trousers to a customer standing in his underwear with a tape measure still wrapped round his waist, and, on the right, a large sheet of brown paper with the dotted outline of a pair of trousers, a sewing pattern, to a fully dressed customer who shrugs with open palms. The caption reads: "No measurements, no trousers. Here is the pattern."](art/r1-comic.jpg)

What happens when you do give numbers? Then Leonardo goes the other way:

```scala mdoc:passthrough
lesson.show("integral(sin(x), x, 0, pi)")
```

The command has the same shape as before: `integral(what, variable, from, to)`. This time everything was known, so
the answer is a number. The kind of answer depends on what you give: a number when one exists, and an expression
when it does not.

## It does work you would otherwise look up

Some calculations take time by hand. Here are two of them:

```scala mdoc:passthrough
lesson.show("integral(x * exp(x), x)", "limit(sin(x)/x, x, 0)")
```

The first answer needs an integration by parts, and Leonardo chose that method without being asked. The second is
the standard first-year limit. It is awkward by hand, because putting `x = 0` into `sin(x)/x` gives `0/0`.

## And it draws

Can Leonardo draw a curve? Yes: the `plot` command puts a curve on the page. It works in the browser only, so this
page shows the command and not its result:

```text
> plot sin(x) x 0 6.28
(plotted 200 points)
```

Type it in the tab you opened. Then try `plot x^3 - 2x x -3 3`. The arguments have the same shape again: what to
plot, which variable, where to start and where to stop.

## Try it yourself

1. What is `2^10`?
2. Differentiate `x^3` with respect to `x`.
3. Integrate `cos(x)` from `0` to `pi`.

<details>
<summary>Answers</summary>

```scala mdoc:passthrough
lesson.show("2^10", "derive(x^3, x)", "integral(cos(x), x, 0, pi)")
```

Why is the third answer not zero? Over `0 … π` the positive and negative halves of the cosine cancel, so the true
answer is zero. What prints is about `10⁻¹⁶`. That small number comes from rounding `π` to a decimal number, and
the REPL shows it instead of pretending that the answer is `0.0`. [R8](r8.md) is about removing this kind of
error. Notice also that `2^10` came back as `1024.0`: the decimal point again.
</details>

## What you learned

- An answer is a number when one exists, and an expression when it does not. An expression is not a sign that
  something failed.
- `derive`, `integral`, `limit` and `plot` all name the variable explicitly, as in `derive(f, x)`.
- Whole numbers print as `14.0`, because ordinary arithmetic here uses decimals.
- `plot` works in the browser only.

---

**Next:** [R2 — Expressions and free variables](r2.md) · [All lessons](repl.md)
