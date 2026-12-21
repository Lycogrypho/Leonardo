package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec
import parser.Parser


/** F_0482 (Leonardo_Training/L_0127): `time <line>` runs the line and appends its elapsed wall-clock time as a
 *  note, so the answer itself is the one the line gives without it.  The figure varies between runs, so only its
 *  shape is checked. */
class TimeCommandTest extends AnyFlatSpec:

  private val Note = """  note: computed in (\d+ ms|under 1 ms) \(wall-clock time, varies between runs\)""".r

  /** The answer's lines and the note, which is always the last line. */
  private def split(out: String): (String, String) =
    val lines = out.split("\n").toList
    (lines.init.mkString("\n"), lines.last)

  "time <expr>" should "answer what the expression answers, then the elapsed time as a note" in {
    for line <- Seq("2 + 3", "derive(x^3 - 2*x, x)", "[[1, 2], [3, 4]] * [[0, 1], [1, 0]]") do
      val (answer, note) = split(Session().execute(s"time $line"))
      assert(answer == Session().execute(line), line)
      assert(Note.matches(note), note)
  }

  it should "time a command and an assignment too, which then binds" in {
    val s = Session()
    val (echo, note) = split(s.execute("time x := 3"))
    assert(echo == "x := 3.0" && Note.matches(note), echo)
    assert(s.execute("x + 1") == "4.0")
    val (simplified, _) = split(s.execute("time simplify y + y"))
    assert(simplified == Session().execute("simplify y + y"))
  }

  it should "keep the result but withhold the LaTeX, as every note does" in {
    val s = Session()
    s.execute("latex on")
    s.execute("time 1/2 + 1/3")
    assert(s.lastLatex.isEmpty)
    assert(s.lastResult.isDefined)
  }

  "time" should "be a reserved command word, with a usage line when bare" in {
    assert(Parser.ReservedWords.contains("time") && Session.CommandWords.contains("time"))
    assert(Session().execute("time := 3") == "cannot assign to 'time': it is a reserved word")
    assert(Session().execute("time").startsWith("usage: time"))
    assert(Session.help.contains("time <"))
    assert(Session.helpTopics.contains("time"))
  }
