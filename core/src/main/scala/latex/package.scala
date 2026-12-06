package it.grypho.scala.leonardo

/** An expression as LaTeX source, for display only: nothing reads it back (F_0016).
 *
 *  `ToLatex(e)` returns math-mode source with no delimiters.  It sits above the domain packages, as
 *  `parser` does, because a renderer that must match on `scalar.Sin` and `matrix._Matrix` cannot live in
 *  `core`, which imports no domain; it imports `core`, `scalar`, `transform`, `matrix`, `equation` and
 *  `logic`, none of which imports it.
 *
 *  The substance is the precedence pass: a level per grouping (`Grouped` for a slot LaTeX already
 *  delimits, then the connectives, the relations, sums, products, powers and atoms), so `(a+b)/(c+d)`
 *  renders as `\frac{a + b}{c + d}` with both parentheses gone while a power under a power is bracketed,
 *  `x^{2}^{3}` being a LaTeX error.  Exact rationals stay fractions, a unit fractional exponent finds
 *  `\sqrt` in every spelling, the binders carry their notation (`\int … \,dx`, `\frac{d}{dx}`, `\lim`,
 *  `\mathcal{L}\{f\}(s)`), and a node with no rule falls back to `\mathrm{…}` of its escaped printed form,
 *  plain rather than wrong.
 *
 *  Its readers are the REPL's `latex on` channel (`cli.Session.lastLatex`), the browser REPL, the MCP
 *  server's `latex` tool and the documentation site's typeset answers (D_0008), so one emitter serves
 *  all four.
 */
package object latex
