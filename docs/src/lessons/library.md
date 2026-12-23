---
title: "Lessons: in your program"
nav_order: 17
has_children: true
---

<img src="../logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Lessons: in your program
<div style="clear:both"></div>

Do you want to do algebra inside your own Scala program? These eleven short lessons show you how to
use Leonardo as a **library**: a dependency of your code, called from your own types. Each lesson
builds something small and ends with an exercise. L10 puts the pieces together into a working
program.

**[Start with L1 — Reading an expression](l1.md).**

If you would rather type at a prompt than write Scala, the other branch is
[Lessons: at the prompt](repl.md). It needs no installation, and it is a quick way to get to know
the expression language before you embed it.

## The lessons

| | | |
|---|---|---|
| **[L1](l1.md)** | Reading an expression | `Parser.parse`, its result type, and the failure that is not one |
| **[L2](l2.md)** | The dual evaluation model | `Either[_Expression, _Value]`, and why `Left` is not an error |
| **[L3](l3.md)** | Environment | Binding, scoped evaluation, and why rounding is display-only |
| **[L4](l4.md)** | Building trees without the parser | The `_`-prefixed nodes, and `Syntax` sugar |
| **[L5](l5.md)** | Traversal | `children` / `rebuild`, `freeVars`, `dependsOn` |
| **[L6](l6.md)** | The calculus API | `derive`, `integrate`, `simplify`, `normalize` |
| **[L7](l7.md)** | Numbers | The widening extractor and the exact tier |
| **[L8](l8.md)** | Embedding a `Session` | String in, string out — the bridge to the REPL |
| **[L9](l9.md)** | Refusals | `Left`, `None`, and what "stays symbolic" obliges you to handle |
| **[L10](l10.md)** | A small application, end to end | The payoff |
| **[L11](l11.md)** | Matrices | Two carriers, structural dispatch, rows of results |

*L1–L10 form one arc. Each later lesson opens one part of the API whose shape is hard to see from
its reference page, starting with matrices. The [reference pages](../expressions.md) cover the
other domains in the same language these lessons teach: equations, logic, transforms,
differential equations, statistics, vector calculus and control theory.*

## What this branch assumes

You should be able to add a dependency to a Scala 3 build and read a `match`. You do not need to
know what a computer algebra system is. These lessons do not teach the mathematics. They teach how
to put a problem to the library and how to read what comes back.

## The arc

How do the lessons fit together? The first three teach the model: parsing, the dual evaluation
result, and the environment that binds names. The middle four teach the tools you use every day:
building trees, traversing them, the calculus functions, and the kinds of number. The last three
turn a demonstration into a program: embedding a session, reading the library's refusals, and one
small application from end to end.

Every example on these pages is compiled and run when the site is built. So the code always
matches the library, and the results are the library's own.

## Before you start

[Getting Started](../getting-started.md) gives the artifact coordinates, explains why there are two
artifacts, and shows the usual imports. The lessons need it only for the dependency line, and L1
repeats that line.
