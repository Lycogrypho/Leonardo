---
title: "L1 — Reading an expression (style pilot)"
nav_exclude: true
---

<!-- Style pilot (F_0518): lesson L1 rewritten in the METHODOLOGY-WRITING §15 draft style, for comparison with
     l1.md.  The same content, code, comic and exercise; only the prose changes.  Left out of the navigation. -->

# L1 — Reading an expression

**Goal:** your program receives a string that a user typed, and you want to turn it into an expression. In this
lesson you learn how to do that, and how to handle every way it can fail. One of those failures does not look like
a failure at all.

## Add the library

Before you can parse anything, your build needs the library. Add this line to your sbt build:

```scala
libraryDependencies += "it.grypho" %% "leonardo" % "@VERSION@"
```

The library needs **JDK 25**. There is also a second artifact, `leonardo-repl`. You need it only if you want to
embed the REPL itself in your program. [Getting Started](../getting-started.md) explains why there are two, and L8
comes back to it.

*Would you like to try the expression language before you write code against it? The
[browser REPL](https://lycogrypho.github.io/Leonardo/app/) needs no installation, and
[Lessons: at the prompt](repl.md) teaches the same grammar at the prompt.*

## Parse something

Let's start with a familiar identity, `sin(x)^2 + cos(x)^2`, and give it to the parser:

```scala mdoc:silent
import it.grypho.scala.leonardo.parser.Parser
```

```scala mdoc
Parser.parse("sin(x)^2 + cos(x)^2")
```

The parser answered with a tree that represents the expression. The tree is immutable. This means that you can
parse a string once and evaluate the tree many times, each time with different values for `x`. L2 and L3 do this.

## Why `ParseResult` and not `Option` or `Either`?

You might expect the parser to return an `Option` or an `Either`. It returns a `ParseResult` instead. The reason is
that Leonardo's parser is built on Scala's standard parser-combinator library, and `ParseResult` is that library's
own type. It has three cases: `Success`, `Failure` and `Error`. Each case carries the position in the input where
the parser stopped, and a plain `Option` would lose it.

How do you read one? The method `successful` tells you whether parsing worked. Here it did not, because the bracket
is never closed:

```scala mdoc
Parser.parse("sin(").successful
```

In a program, you will want to convert the `ParseResult` into a type of your own as soon as you receive it. The
next section does this.

**`ParseResult` is the only place where Leonardo hands you a type that is not its own.** After the parser,
everything is an `Either`, an `Option` or the expression tree itself. L2 starts from there.

## Handle the failure, not only the success

What happens when the input is wrong? Short examples often call `.get` on the result, and the Getting Started page
does too. That is fine for a one-line demonstration, but in a program it is a mistake. On a `Failure`, `.get` throws
an exception. And the input to a parser is text that you do not control.

So match on the outcome instead. The function below does this. It also wraps the call in a `Try`, as a second line
of defence. The REPL does the same with every line it reads. Text that you did not write can be strange in ways the
parser does not promise to survive, and the `Try` turns that case into an error message too.

```scala mdoc:silent
import scala.util.Try
import it.grypho.scala.leonardo.core._Expression

/** Reads user input into an expression, or explains why it could not. */
def read(text: String): Either[String, _Expression] =
  Try(Parser.parse(text)).fold(
    error  => Left(s"parse error: ${error.getMessage}"),
    result =>
      if result.successful then Right(result.get)
      else Left(s"parse error: ${result.toString.linesIterator.next()}")
  )
```

Let's try both paths. A correct expression gives a `Right`:

```scala mdoc
read("2 * (x + 1)")
```

A broken one gives a `Left` with a message, not an exception:

```scala mdoc
read("sin(")
```

Now a harder case. What happens when the input is nested very deeply? Here are 300 nested brackets, and the
parser's limit is 200:

```scala mdoc
// 300 nested brackets, against a nesting limit of 200.
read("(" * 300 + "1" + ")" * 300)
```

This is not a crash. The parser has a limit on how deeply brackets can nest. When the input goes past it, the
parser stops and reports a normal parse error. So the handler you already wrote covers this case too.

**You will meet this habit everywhere in Leonardo: when it cannot do something, it says so, instead of guessing or
crashing.**

The REPL is built the same way. Every piece of input passes through one function like `read`. It is worth writing
that function once in your own code, for the same reason.

## The failure that is not a failure

Before you write anything serious with this parser, there is one thing you must know. Look at this:

```scala mdoc
read("sqrt(x)").map(_.toString)
```

The input parsed. There was no failure and no warning. But what did it parse to?

There is no `sqrt` function in the grammar. When the parser meets a name it does not know, it treats the name as a
variable. Two things written side by side mean multiplication. So `sqrt(x)` is the variable `sqrt` times the
variable `x`. That is a valid expression. It evaluates, simplifies and prints, and it never mentions that you meant
a square root. In Leonardo, you write the square root as `x^0.5` or `x^(1/2)`.

Think of a doorman at a party. His guest list names only the guests he knows. When someone arrives who is not on
the list, he does not send them away: he welcomes them as a new guest. The parser works the same way. Its list is
the names it knows, which are the functions and the keywords. Every other name comes in as a new variable, even a
goat in a top hat, and nobody at the door says a word.

![A single-panel cartoon at the grand entrance of an evening party, a red carpet leading to an open double door. On the right a cheerful doorman in a red uniform with gold buttons holds a long guest list in one hand and waves in, with the other, a white goat wearing a black top hat and a bow tie, which trots along the red carpet. On the left a lady in a black evening gown and long gloves, a real guest, looks on. The caption reads: "Not on the list? Then you must be a new guest."](art/l1-comic.jpg)

This leads to a rule:

> **The grammar has no "unknown identifier" error. If you accept text from a user, check the names yourself. Do
> not pass the string to the parser and wait for it to object.**

How do you check them? `Parser.ReservedWords` is the set of names the grammar knows, so you check against it:

```scala mdoc
Parser.ReservedWords.contains("sin")
```

```scala mdoc
Parser.ReservedWords.contains("sqrt")
```

Take every name that is written immediately before a `(`. If the name is not in that set, the grammar does not
know it. This check is cheap. It turns an answer that is confidently wrong into an error message, and Leonardo
makes that choice everywhere.

## Try it yourself

Write a function `named(text: String): Either[String, List[String]]`. It parses `text` and returns the free
variable names that the text contains, sorted. If the text does not parse, it returns the parse error. Every
expression has a `freeVars` method that you can use.

<details>
<summary>Answers</summary>

```scala mdoc:silent
def named(text: String): Either[String, List[String]] =
  read(text).map(_.freeVars.toList.sorted)
```

```scala mdoc
named("a * sin(b) + c")
```

```scala mdoc
named("sqrt(x)")   // two names, which is the lesson's point
```

```scala mdoc
named("sin(")
```
</details>

## What you learned

- `Parser.parse` returns a `ParseResult`. This type comes from Scala's parser-combinator library, not from
  Leonardo. Check `successful` before you call `get`, and convert the result into your own type as soon as you
  receive it.
- Input that is nested too deeply is refused with an ordinary parse error, not a crash, so one handler covers it.
  Leonardo refuses rather than guesses, and you will see this habit again.
- An unknown name parses as a variable. The grammar never complains, so check the names against
  `Parser.ReservedWords` yourself.

---

**Next:** [L2 — The dual evaluation model](l2.md), where an expression becomes either a concrete
value or a smaller expression. · [All lessons](library.md)
