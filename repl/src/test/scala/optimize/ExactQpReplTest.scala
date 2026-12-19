package it.grypho.scala.leonardo
package optimize

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0499 (Leonardo_Training/L_0140): under `exact on`, `qp` on exact data answers exactly, still says which
 *  constraints bind, and is no longer labelled a decimal approximation. */
class ExactQpReplTest extends AnyFlatSpec:

  "qp at the prompt under exact on" should "answer exactly and keep the active-set note" in {
    val s = new Session()
    s.execute("exact on")
    s.execute("z := qp([[2, 0], [0, 2]], [[-2], [-5]], [[1, 2]], [[3]], [[0], [0]], [[10], [10]])")
    val shown = s.execute("qp([[2, 0], [0, 2]], [[-2], [-5]], [[1, 2]], [[3]], [[0], [0]], [[10], [10]])")
    assert(shown.contains("active") && !shown.contains("decimal approximation"), shown)
    // exact cells: five times the first coordinate is the integer 2
    assert(s.execute("5 * at(z, 1, 1)") == "2", s.execute("z"))
  }
