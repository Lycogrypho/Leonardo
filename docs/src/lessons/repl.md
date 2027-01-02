---
title: "Lessons: at the prompt"
nav_order: 17
has_children: true
---

<img src="../logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Lessons: at the prompt
<div style="clear:both"></div>

Would you like a calculator that also does algebra? These twelve short lessons show you how to use
Leonardo as **a calculator you talk to**. You need no Scala, no build and no installation. Everything
here runs in the [browser REPL](https://lycogrypho.github.io/Leonardo/app/): open it in another tab
and type along.

**[Start with R1 — Five minutes](r1.md)**, or pick a lesson below.

If you would rather call Leonardo from your own Scala code, the other branch is
[Lessons: in your program](library.md).

## The lessons

| | | |
|---|---|---|
| **[R1](r1.md)** | Five minutes | What it is for, before any vocabulary |
| **[R2](r2.md)** | Expressions and free variables | Why an unknown name is an answer, and two notation traps |
| **[R3](r3.md)** | Naming things | `:=` versus `=`, definitions that track their dependencies |
| **[R4](r4.md)** | Calculus | `derive`, `integral`, `limit`, `taylor` — and what a refusal looks like |
| **[R5](r5.md)** | Equations | `solve`, inequalities, systems — and the answer it stores for you |
| **[R6](r6.md)** | Matrices | Literals, `det`/`inv`, decompositions, stacked display |
| **[R7](r7.md)** | Drawing and sampling | `plot` in the browser, `samples` everywhere, and dropped points |
| **[R8](r8.md)** | Exact arithmetic | Fractions instead of decimals; the two precisions |
| **[R9](r9.md)** | Your session | Saving, loading, sharing, and the settings worth knowing |
| **[R10](r10.md)** | The terminal REPL | The same language offline, and the three differences |
| **[R11](r11.md)** | An application script: finance | Loading a shipped script of functions for one field |
| **[R12](r12.md)** | Logic: true, unknown, and in between | One rule for yes/no, `unknown` and degrees, with no conversion |

## What this branch assumes

You need ordinary mathematics: you should know what a derivative is. You do not need to have used a
computer algebra system before. These lessons teach the *command language*, not the library.

Each lesson ends with an exercise. Every transcript on these pages runs when the site is built, so
what you read is what the library really answers.

## A note on the two REPLs

Is the browser REPL different from the terminal one? No: they are the same program. Both run the
same `Session`, which holds the whole command language. So a command that works in the browser also
works in the terminal, with two exceptions. The terminal cannot draw, and the browser has no file
system. The lessons point these out where they come up, and [R10](r10.md) covers the differences.
