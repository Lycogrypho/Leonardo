package it.grypho.scala.leonardo
package cli

import core.*
import matrix.*

/** How a session shows a value (F_0356, lifted from `Session`): the display cluster, over the three
 *  settings it reads.
 *
 *  A session builds one from its settings as they stand at each use, so a setting changed by a command
 *  is seen by the next line, and keeps private forwarders under the old names, so no call site moved.
 *  **Binary-free**: every member was private to `Session` and this class is `private[cli]`, so MiMa sees
 *  nothing (F_0043's survey: the `$package` rule is about top-level members only).
 *
 *  @param precision the session's display precision
 *  @param symmetric whether truth values show in the symmetric-ternary alphabet (`logic symmetric on`)
 *  @param prettyOn  the session's `pretty` setting: stacked matrices and, since F_0224, the conventional notation
 *  @param fullFractions whether every fraction shows in full, past `MaxDisplayDigits`: a line whose answer is a
 *                   `dyadic` call (F_0481, the owner's decision)
 */
private[cli] final class Display(precision: Int, symmetric: Boolean, prettyOn: Boolean, fullFractions: Boolean):

  /** The symmetric-ternary spelling of a truth value: `-1` / `0` / `1`.
   *
   *  `None` when the toggle is off or `e` is not a truth value, so every caller falls
   *  back to the default `false` / `unknown` / `true` alphabet.  Rendering only -- the
   *  stored value is the same either way, which is why `:save` keeps writing the word
   *  spelling and scripts stay portable across the toggle.
   *
   *  @param e the expression
   *  @return its symmetric digit, or `None`
   */
  def symmetricSpelling(e: _Expression): Option[String] =
    if !symmetric then None
    else e match
      case v: _Value => _Truth.toSymmetric(v).map(symmetricDigit)
      case _         => None

  /** Renders a symmetric digit, dropping the decimal point for the three whole digits. */
  private def symmetricDigit(s: Double): String =
    if s == s.round.toDouble then s.round.toString else _Number(s).display(precision)

  /** Renders a value for a **table cell**, honouring the symmetric toggle and the session
   *  precision.
   *
   *  A `_Number` goes through `display(precision)` rather than `toString`, which is fixed at
   *  `Environment.DefaultPrecision`.  Without this a small result renders as `0.0` however
   *  high the session precision is set -- which is exactly how the `solve` quadratic defect
   *  looked like a 100% error when it was in fact 25%.
   *
   *  **A cell is never stacked**, which is why this is not the session's echo: a truth table is
   *  a grid, and a multi-line cell would break the very alignment the table is.
   *
   *  @param v the value
   *  @return its cell text
   */
  def truthCell(v: _Value): String = symmetricSpelling(v).getOrElse(v match
    case n: _Number => n.display(precision)
    case other      => other.toString)

  /** Formats `e` for display, applying the session precision and `pretty` **recursively**
   *  (issue F_0035).
   *
   *  **It rebuilds the tree rather than re-printing it**, which is the whole design.  Only
   *  the *leaves* have a printed form that depends on session state, so each is replaced by a
   *  [[Session.Rendered]] carrying its text and the rebuilt tree is handed to `toString`:
   *  every composite's own printed form -- precedence, parentheses, operator spelling, binder
   *  notation, across ~125 node types -- is then **reused rather than restated**.  Printing a
   *  composite directly is what could not be done, and is why this looked like a large issue;
   *  `children`/`rebuild` already provided the traversal.
   *
   *  Before F_0035 the fallthrough was `other.toString`, fixed at `DefaultPrecision` and blind
   *  to `pretty`, so `1/3` honoured the session precision and `1/3 + cos(x)` did not.
   *
   *  The `pretty` flag is forced off when recursing into a matrix's cells, so a
   *  matrix-of-matrices (a decomposition result) keeps its inner matrices single-line
   *  and only the outermost matrix is stacked.  It is *not* forced off when recursing into an
   *  ordinary composite: a matrix nested in a larger expression stacks too, and [[align]] is
   *  what puts it in the right column.
   *
   *  @param e      the expression
   *  @param pretty whether a matrix of two rows or more stacks here
   *  @return the text
   */
  def formatExpression(e: _Expression, pretty: Boolean): String = formatAfter("", e, pretty)

  /** [[formatExpression]] written after `prefix` on the same line, so a stacked matrix is
   *  aligned under its own opening bracket rather than at column 0 (F_0223's value note).
   *
   *  @param prefix the text before it on the line
   *  @param e      the expression
   *  @param pretty whether a matrix of two rows or more stacks here
   *  @return `prefix` and the text
   */
  def formatAfter(prefix: String, e: _Expression, pretty: Boolean): String =
    // F_0224: under `pretty on` the text is the conventional form, the session flag deciding
    // (the `pretty` argument only says whether this matrix stacks, and is off inside a cell).
    if prettyOn then align(prefix + Conventional.render(e, formatLeaf(_, pretty)))
    else align(prefix + substituted(e, pretty).toString)

  /** An expression as `simplify`, `expand` and a definition echo show it (F_0224): `toString`,
   *  whose leaves keep their own form, or under `pretty on` the conventional text over the same
   *  leaves.  Never what `:save` writes, which stays `toString`.
   *
   *  @param e the expression
   *  @return the text
   */
  def plain(e: _Expression): String =
    if prettyOn then Conventional.render(e, _ => None) else e.toString

  /** Replaces every state-dependent leaf of `e` with its rendered text, keeping the shape. */
  private def substituted(e: _Expression, pretty: Boolean): _Expression =
    formatLeaf(e, pretty) match
      case Some(text) => Session.Rendered(text)
      // Total: every `rebuild` in the codebase constructs from `List[_Expression]` directly,
      // with no cast and no index beyond the list it is handed (checked across all ~125).
      case None       => e.rebuild(e.children.map(substituted(_, pretty)))

  /** The rendered text of `e` when its printed form depends on the session, else `None`.
   *
   *  This is the former `formatDefault` match with its fallthrough removed: what used to be
   *  "give up and call `toString`" is now "not a leaf", which is the signal to recurse.
   */
  private def formatLeaf(e: _Expression, pretty: Boolean): Option[String] =
    symmetricSpelling(e).orElse(e match
      // Before the _Number arm, for the same reason serializeValue is: the widening extractor
      // would round an exact value away before `display` ever chose a form for it.
      case r: _Rational    => Some(if fullFractions then r.exact else r.display(precision))
      case s: _Surd        => Some(s.display(precision))   // F_0231: `3 + 2√13`, before the widening arm
      case b: _Based       => Some(b.display(precision))
      case d: probability._Distribution => Some(d.display(precision))
      case d: probability._ExactDistribution =>   // F_0534: each parameter as its fraction
        Some(if fullFractions then d.toString else d.display(precision))
      case n: _Number      => Some(n.display(precision))
      case c: _Complex     => Some(c.display(precision))
      case c: _ExactComplex => Some(c.display(precision))   // F_0502
      case t: _Truth       => Some(t.display(precision))
      // F_0008: an interval displays rounded OUTWARD, so what is shown still contains it.
      case i: _Interval    => Some(i.display(precision))
      case d: _DecimalText => Some(d.display)   // F_0473: every decimal asked for, whatever the precision
      case m: _MatrixValue =>
        Some(marked(renderMatrix(Vector.tabulate(m.rows, m.cols)((i, j) => _Number(m(i, j)).display(precision)), pretty)))
      case m: _Matrix      =>
        Some(marked(renderMatrix(Vector.tabulate(m.rows, m.cols)((i, j) => formatExpression(m(i, j), pretty = false)), pretty)))
      case _               => None)

  /** Brackets a stacked matrix so [[align]] can find the column it landed in.
   *
   *  A single-line matrix is returned untouched: there is nothing to align, and marking it
   *  would only give the pass work to undo.
   */
  private def marked(rendered: String): String =
    if rendered.contains('\n') then s"${Session.BlockOpen}$rendered${Session.BlockClose}" else rendered

  /** Indents each marked block to the column it actually occupies, and drops the markers.
   *
   *  A stacked matrix is built assuming column 0 -- its continuation rows carry exactly one
   *  leading space, to sit under the opening bracket -- so nested inside a larger expression
   *  it would come out short by whatever precedes it (`([[1, 2]` puts the block at column 1).
   *  The column cannot be known while rendering bottom-up, so it is read off the finished
   *  string instead.
   *
   *  Blocks never nest -- a matrix inside a matrix is rendered with `pretty` off -- so one
   *  pass per block terminates, and the markers are control characters, which no identifier,
   *  number or operator the grammar accepts can contain.
   */
  private def align(text: String): String =
    val open = text.indexOf(Session.BlockOpen)
    val close = if open < 0 then -1 else text.indexOf(Session.BlockClose, open)
    if close < 0 then text.filterNot(c => c == Session.BlockOpen || c == Session.BlockClose)
    else
      val column = open - (text.lastIndexOf('\n', open) + 1)
      val block  = text.substring(open + 1, close).linesIterator.mkString("\n" + " " * column)
      align(text.substring(0, open) + block + text.substring(close + 1))

  /** Renders a grid of already-formatted cell strings.
   *
   *  Single-line `[[...], [...]]` by default; column-aligned multi-line when `pretty`
   *  is true and the matrix has at least two rows.
   */
  private def renderMatrix(cells: Vector[Vector[String]], pretty: Boolean): String =
    if pretty && cells.sizeIs >= 2 then prettyMatrixString(cells)
    else cells.map(_.mkString("[", ", ", "]")).mkString("[", ", ", "]")

  /** Multi-line matrix: right-aligned columns, rows stacked with balanced brackets. */
  private def prettyMatrixString(cells: Vector[Vector[String]]): String =
    val widths = cells.head.indices.map(j => cells.map(_(j).length).max)
    val rows   = cells.map(row =>
      row.zip(widths).map((c, w) => " " * (w - c.length) + c).mkString("[", ", ", "]"))
    rows.zipWithIndex.map { (r, i) =>
      val open  = if i == 0 then "[" else " "
      val close = if i == rows.size - 1 then "]" else ""
      s"$open$r$close"
    }.mkString("\n")
