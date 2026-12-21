package it.grypho.scala.leonardo
package web

import scala.scalajs.js
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.BeforeAndAfterAll

/** The page driven against [[FakeDom]] — the checks that used to live in a Node script
 *  (issue F_0027, Decision C).
 *
 *  **[[App]] holds one `Session` and one page for the life of the object**, so the suite
 *  installs the DOM once and the cases run in order against it, exactly as a reader's session
 *  accumulates.  That is why the bindings made early are still there later, which is itself
 *  one of the things worth checking.
 */
class AppTest extends AnyFlatSpec with BeforeAndAfterAll:

  override def beforeAll(): Unit = FakeDom.install()

  import FakeDom.*

  "the page" should "reach only for element ids index.html defines" in
  {
    // THE property this suite exists for: `getElementById` throws for an unknown id, so
    // `install()` having completed at all means App asked for nothing the page lacks. A typo
    // in an id is otherwise invisible until someone opens the page.
    assert(Ids.forall(id => !js.isUndefined(byId(id))))
  }

  it should "evaluate a line through the same Session.step the terminal REPL uses" in
  {
    typeLine("2+3*4");                 assert(lastOutput() == "14.0")
    typeLine("derive(sin(x)^2, x)");   assert(lastOutput().contains("cos"))
    typeLine("solve(x^2 - 4 > 0, x)"); assert(lastOutput().contains("or"))
  }

  it should "keep one session across lines, not one per line" in
  {
    typeLine("a := 7")
    typeLine("a * 6")
    assert(lastOutput() == "42.0")
  }

  it should "reuse :save unchanged, on the browser's own storage" in
  {
    typeLine(":save work")
    assert(lastOutput().contains("saved to work") || lastOutput().contains("storage is not available"))
  }

  "the history ring" should "walk back, and clear the box past the newest entry" in
  {
    press("ArrowUp");   assert(byId("input").value.asInstanceOf[String] == ":save work")
    press("ArrowUp");   assert(byId("input").value.asInstanceOf[String] == "a * 6")
    press("ArrowDown"); press("ArrowDown")
    assert(byId("input").value.asInstanceOf[String] == "")
  }

  // Placed AFTER the history cases deliberately: the math field submits through `submit`, so
  // what it sends joins the history like any typed line - which is the point, and which would
  // otherwise move the entries those cases name.
  "the math field" should "submit through the same path the prompt uses" in
  {
    // A second input, not a replacement: it reaches `submit`, so the transcript, the history
    // and every setting behave exactly as they do for a typed line.
    typeMath("\\sin(x)")
    assert(mathError() == "", mathError())
    assert(lastOutput().contains("sin"), lastOutput())
    assert(byId("mathfield").value.asInstanceOf[String] == "", "a submitted field is cleared")
    press("ArrowUp")
    assert(byId("input").value.asInstanceOf[String] == "sin(x)", "it joins the history")
  }

  it should "echo the formula it held, typeset, beside the grammar text (F_0032)" in
  {
    // The formula used to vanish on Enter, replaced by the converted grammar alone -- which
    // read as the editor being ignored. Both now appear: the grammar echo is the canonical
    // form (what the history keeps and `:save` writes), the typeset block is what was drawn.
    typeMath("\\sin(2x)")
    assert(mathError() == "", mathError())
    assert(typeset.last == "\\sin(2x)", "the echo typesets the INPUT LaTeX, as written")
    assert(lastMathEcho().contains("\\sin(2x)"), lastMathEcho())
    assert(lastEcho() == "> sin(2x)", "the grammar echo must survive beside it")
    // The echoed formula is NOT a result: `lastMath()` filters the exact class name, so the
    // `latex on` cases below still see only genuine results on that channel.
  }

  it should "show a refusal rather than submit something the grammar would misread" in
  {
    // `int` is a binder the reader declines by name. Submitting it would not fail -- the
    // grammar would read it as a product of free variables -- which is the whole reason the
    // refusal happens here and not there.
    val before   = lastOutput()
    val formulas = typeset.size
    typeMath("\\int x")
    assert(mathError().contains("integral"), mathError())
    assert(lastOutput() == before, "nothing should have been submitted")
    assert(typeset.size == formulas, "a refused formula must not be echoed either")
    assert(byId("mathfield").value.asInstanceOf[String] != "", "the field keeps what was written")
  }

  "plot" should "emit a document Plotly could read, unlocked" in
  {
    typeLine("plot x^2 x 0 2 5")
    assert(lastOutput().contains("plotted 5 points"))
    val trace = drawn.data.asInstanceOf[js.Array[js.Dynamic]](0)
    assert(trace.mode.asInstanceOf[String] == "lines")
    assert(trace.y.asInstanceOf[js.Array[Double]].toVector == Vector(0.0, 0.25, 1.0, 2.25, 4.0))
    assert(drawn.layout.yaxis.title.asInstanceOf[String] == "x^2")
    // A function plot is not geometry: locking it would squash every ordinary figure.
    assert(js.isUndefined(drawn.layout.yaxis.scaleanchor))
  }

  it should "re-measure the figure once it has a column to measure" in
  {
    // The first figure is sized while #figure is still hidden, so Plotly falls back to its
    // 700-pixel default -- wider than the side column the page then gives it.
    val before = resized
    typeLine("plot x x 0 1 3")
    assert(resized == before + 1, s"resized $resized times")
  }

  it should "report the samples it lost, not only the ones it drew (F_0044)" in
  {
    // A pole costs one of eleven samples. The figure is still worth drawing -- the loss has no
    // better remedy than saying so.
    typeLine("plot 1/x x -1 1 11")
    assert(lastOutput().contains("10 of 11"), lastOutput())
  }

  it should "refuse a continuous grid over a whole-indexed expression, naming one that fits" in
  {
    // `sum`'s bound is the plotted variable, so the expression has a value only at integers --
    // over 0..100 at the default 200 points, at exactly one of them, which drew a single point
    // on the origin and looked like an empty figure. Drawing the points the step happened to
    // hit would be a true picture of nothing anyone asked for (F_0044 step 2).
    typeLine("plot sum(k, k, 1, n) n 0 100")
    assert(lastOutput().contains("whole number"), lastOutput())
    assert(lastOutput().contains("0 100 101"), lastOutput())
  }

  "rlocus" should "draw one locked-axes line per branch, with the open-loop poles marked (F_0140)" in
  {
    typeLine("rlocus 1/(s*(s + 2)) s 0.1 10 40")
    assert(lastOutput().contains("2 branches"), lastOutput())
    val traces = drawn.data.asInstanceOf[js.Array[js.Dynamic]]
    assert(traces.count(_.mode.asInstanceOf[String] == "lines") == 2)
    assert(drawn.layout.yaxis.scaleanchor.asInstanceOf[String] == "x")
  }

  // --- F_0238: the figure primitives and layers ---

  "arrows" should "draw one annotation per column, axes locked" in
  {
    typeLine("arrows [[1, 0], [0, 2]]")
    assert(lastOutput() == "(drawn)", lastOutput())
    assert(drawn.layout.annotations.asInstanceOf[js.Array[js.Dynamic]].length == 2)
    assert(drawn.layout.yaxis.scaleanchor.asInstanceOf[String] == "x")
  }

  "polygon" should "draw a closed, filled trace" in
  {
    typeLine("polygon [[0, 1, 1, 0], [0, 0, 1, 1]]")
    val trace = drawn.data.asInstanceOf[js.Array[js.Dynamic]](0)
    assert(trace.fill.asInstanceOf[String] == "toself")
    assert(trace.x.asInstanceOf[js.Array[Double]].length == 5, "the first vertex closes it")
  }

  "curve" should "trace a 2x1 column over its parameter, axes locked" in
  {
    typeLine("curve [[cos(t)], [sin(t)]] t 0 6.2832 9")
    val trace = drawn.data.asInstanceOf[js.Array[js.Dynamic]](0)
    assert(trace.x.asInstanceOf[js.Array[Double]].length == 9)
    assert(drawn.layout.yaxis.scaleanchor.asInstanceOf[String] == "x")
  }

  it should "answer its usage line when typed bare" in
  {
    typeLine("curve")
    assert(lastOutput().startsWith("usage: curve"), lastOutput())
  }

  "a line of layers" should "draw them on shared axes, with a legend" in
  {
    typeLine("arrows [[1, 0], [0, 1]] ; polygon [[0, 1, 1, 0], [0, 0, 1, 1]] ; plot x x 0 1 3")
    assert(lastOutput() == "(drawn: 3 layers)", lastOutput())
    assert(drawn.layout.showlegend.asInstanceOf[Boolean])
    // The geometric layers decide the lock for the whole figure.
    assert(drawn.layout.yaxis.scaleanchor.asInstanceOf[String] == "x")
  }

  it should "refuse a Bode diagram beside another layer" in
  {
    typeLine("bode 1/(s+1) s 0.1 10 ; plot x x 0 1")
    assert(lastOutput().contains("drawn alone"), lastOutput())
  }

  "hist" should "draw the bins as bars and say how many values went into how many bins (F_0135)" in
  {
    typeLine("hist [[1, 2, 2, 3, 4, 5]] 4")
    assert(lastOutput().contains("6 values in 4 bins"), lastOutput())
    val trace = drawn.data.asInstanceOf[js.Array[js.Dynamic]](0)
    assert(trace.`type`.asInstanceOf[String] == "bar")
    assert(trace.y.asInstanceOf[js.Array[Double]].toVector == Vector(1.0, 2.0, 1.0, 2.0))
  }

  it should "answer its usage line when typed bare, not echo a free variable" in
  {
    typeLine("hist")
    assert(lastOutput().startsWith("usage: hist"), lastOutput())
  }

  "points" should "lock the axes, which is why Plotly was chosen over Vega-Lite" in
  {
    typeLine("points x x -1 1 3")
    assert(lastOutput().contains("plotted 3 points"))
    assert(drawn.layout.yaxis.scaleanchor.asInstanceOf[String] == "x")
  }

  "bode" should "draw two linked panels over a geometric grid, phase unwrapped" in
  {
    typeLine("bode 1/(s+1)^3 s 0.01 100 60")
    assert(lastOutput().contains("plotted 60 points"))
    val traces = drawn.data.asInstanceOf[js.Array[js.Dynamic]]
    assert(traces.length == 2)
    assert(drawn.layout.xaxis.`type`.asInstanceOf[String] == "log")
    assert(drawn.layout.xaxis2.matches.asInstanceOf[String] == "x")

    // The phase must end near -270 rather than wrapping up to +90, which is the whole of
    // F_0004: the jump is an artefact of atan2's branch cut, not of the plant.
    val phase = traces(1).y.asInstanceOf[js.Array[Double]].toVector
    assert(phase.last < -260 && phase.last > -271, s"phase ended at ${phase.last}")

    // A geometric grid: the ratio between neighbours is constant, so a linear one fails here.
    val w = traces(0).x.asInstanceOf[js.Array[Double]].toVector
    assert(math.abs(w(1) / w(0) - w(2) / w(1)) < 1e-9)
  }

  "nyquist" should "draw the same sweep in the plane, axes locked" in
  {
    typeLine("nyquist 1/(s+1) s 0.01 100 40")
    assert(lastOutput().contains("plotted 40 points"))
    assert(drawn.layout.yaxis.scaleanchor.asInstanceOf[String] == "x")
  }

  "bode and nyquist with a bracket" should "reach the session as the one-frequency functions (F_0094)" in
  {
    // The drawing commands match only the bracket-less form, so the reserved functions are not shadowed.
    for line <- Seq("bode(1/(s + 1), s, 0)", "nyquist(1/(s + 1), s, 0)") do
      typeLine(line)
      val out = lastOutput()
      assert(!out.contains("plotted") && !out.startsWith("usage") && out.contains("[[1.0, 0.0]]"), s"$line -> $out")
  }

  "latex on" should "typeset a result BESIDE its text, not instead of it" in
  {
    typeLine("latex on")
    assert(lastOutput() == "latex = on", "the toggle itself must stay readable as text")
    typeLine("1/x + 1")
    assert(typeset.last == "\\frac{1.0}{x} + 1.0")
    assert(lastMath().contains("\\frac"))
    // F_0031: the formula used to REPLACE the text, which made `latex on` swallow whatever
    // `pretty` did and left that setting looking broken. The text is the canonical grammar
    // form -- what `:save` writes and what a reader has to retype -- so it stays.
    assert(lastOutput() == "((1.0 / x) + 1.0)")
  }

  it should "move the pretty control, since the session turns that setting off" in
  {
    // The exclusion lives in `Session`, so the panel follows it like any other command the
    // user could have typed -- which is what stops a control reporting a setting that is no
    // longer in force.
    val pretty = field("set-pretty").getOrElse(fail("no pretty control"))
    typeLine("pretty on")
    assert(pretty.checked.asInstanceOf[Boolean])
    typeLine("latex on")
    assert(!pretty.checked.asInstanceOf[Boolean], "latex on must clear the pretty control")
  }

  it should "restore the text when switched off" in
  {
    typeLine("latex off")
    typeLine("1/x + 1")
    assert(lastOutput() == "((1.0 / x) + 1.0)")
  }

  "the settings panel" should "be built from the session, and offer no dead control" in
  {
    assert(controlCount > 0)
    // `colors` is reported by the session and deliberately not offered: the page has no
    // syntax highlighting, so the control would change nothing visible.
    assert(field("set-colors").isEmpty)
  }

  it should "issue the command a user would have typed, and follow one that was" in
  {
    field("set-latex") match
      case None => fail("no latex control")
      case Some(box) =>
        assert(!box.checked.asInstanceOf[Boolean])
        box.checked = true
        change(box)
        assert(lastOutput() == "latex = on", "a control issues the command")
        typeLine("latex off")
        assert(!box.checked.asInstanceOf[Boolean], "a typed command moves the control")
  }

  it should "carry a number and a choice, and snap a refused value back" in
  {
    val digits = field("set-precision").getOrElse(fail("no precision control"))
    digits.value = "9"; change(digits)
    assert(lastOutput() == "precision = 9")
    typeLine("precision 5")
    assert(digits.value.asInstanceOf[String] == "5")

    val tnorm = field("set-logic").getOrElse(fail("no t-norm control"))
    tnorm.value = "lukasiewicz"; change(tnorm)
    assert(lastOutput().contains("lukasiewicz"))

    // A refused value must not leave the field showing a state the session is not in.
    digits.value = "99"; change(digits)
    assert(lastOutput().contains("precision expects"))
    assert(digits.value.asInstanceOf[String] == "5")
  }

  "a failure" should "read as a message rather than as a dead page" in
  {
    typeLine("plot");             assert(lastOutput().startsWith("usage: plot"))
    typeLine("bode");             assert(lastOutput().startsWith("usage: bode"))
    typeLine("bode 1/s s 0 10");  assert(lastOutput().contains("logarithmic"))
    typeLine("plot x x 2 1");     assert(lastOutput().startsWith("plot:"))
    typeLine("sin(");             assert(lastOutput().contains("parse error"))
    typeLine("a * 6");            assert(lastOutput() == "42.0", "and the session survives")
  }

  "a drawing command" should "not typeset the previous result under its figure (F_0207)" in
  {
    typeLine("latex on")
    typeLine("x^2")
    val formulas = typeset.size
    typeLine("plot x x 0 1 3")
    assert(lastOutput().contains("plotted"))
    assert(typeset.size == formulas, "the plot carried the previous line's formula")
    typeLine("latex off")
  }
