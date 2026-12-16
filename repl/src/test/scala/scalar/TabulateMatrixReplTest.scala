package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0471 at the prompt: the Hilbert matrix exact, a declined size says why, and a session holding one survives
 *  `:save`. */
class TabulateMatrixReplTest extends AnyFlatSpec:

  "tabulate(e, r, c, m, n)" should "give the exact Hilbert matrix and its determinant" in {
    val s = new Session()
    s.execute("exact on")
    s.execute("H := tabulate(1/(r + c - 1), r, c, 3, 3)")
    assert(s.execute("H") == "[[1, 1/2, 1/3], [1/2, 1/3, 1/4], [1/3, 1/4, 1/5]]")
    assert(s.execute("det(H)") == "1/2160")
  }

  it should "say why it declined" in {
    val s = new Session()
    val out = s.execute("tabulate(r*c, r, c, 40, 40)")
    assert(out.contains("note: tabulate declined: 1600 cells exceed the limit of 1000"), out)
    val twice = s.execute("tabulate(r, r, r, 2, 2)")
    assert(twice.contains("note: tabulate declined: the two indices must differ"), twice)
  }

  it should "survive save and load" in {
    val s = new Session()
    s.execute("exact on")
    s.execute("H := tabulate(1/(r + c - 1), r, c, 4, 4)")
    val t = new Session()
    t.load(s.script)
    assert(t.execute("det(H)") == "1/6048000")
  }
