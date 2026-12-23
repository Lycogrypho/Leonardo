package it.grypho.scala.leonardo
package matrix

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0535 (Leonardo_Training/L_0145): `[a, b]` is an interval literal, so `T[1, 1]`, `T*[1, 1]` and
 *  `[1, 1]*T` multiply a matrix `T` by the interval from 1 to 1 and answer `T`.  The answer is the
 *  grammar's; a note says what was read and points to `at(T, i, j)` and the row `[[1, 1]]`. */
class MatrixShapeReplTest extends AnyFlatSpec:

  private def session(exact: Boolean): Session =
    val s = Session()
    if exact then s.execute("exact on")
    s.execute("T := [[20, 30], [10, 40]]")
    s

  for exact <- List(false, true) do
    val mode = if exact then "exact on" else "exact off"

    s"T*[1, 1] ($mode)" should "say that [1, 1] is an interval and how a row is written" in {
      val s = session(exact)
      for line <- List("T*[1, 1]", "T * [1, 1]", "[1, 1]*T", "[1, 1] T") do
        val answer = s.execute(line)
        assert(answer.contains("note: '[1, 1]' is an interval, not a row") && answer.contains("'[[1, 1]]'"),
               s"$line gave $answer")
    }

    s"T[1, 1] ($mode)" should "point to at(T, 1, 1)" in {
      val s = session(exact)
      for line <- List("T[1, 1]", "T [1, 1]", "2 + T[2,1]") do
        val answer = s.execute(line)
        assert(answer.contains("is an interval") && answer.contains("at(T, "), s"$line gave $answer")
      assert(s.execute("T[2, 1]").contains("'at(T, 2, 1)'"))
    }

    s"a product whose shapes match ($mode)" should "multiply, with no note" in {
      val s = session(exact)
      val column = s.execute("T*[[1], [1]]")
      assert(column.contains("50") && !column.contains("note"), column)
      val row = s.execute("[[1, 1]]*T")
      assert(row.contains("30") && row.contains("70") && !row.contains("note"), row)
      assert(s.execute("at(T, 1, 1)").startsWith("20"))
    }

    s"an interval beside a name that is not a matrix ($mode)" should "get no note" in {
      val s = session(exact)
      s.execute("k := 3")
      for line <- List("k*[1, 2]", "x*[0, 1]", "[0, 1]*k") do
        val answer = s.execute(line)
        assert(!answer.contains("is an interval"), s"$line gave $answer")
    }
