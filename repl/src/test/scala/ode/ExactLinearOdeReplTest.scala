package it.grypho.scala.leonardo
package ode

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0428 (Leonardo_Training/L_0096) and F_0424 (Leonardo_Training/L_0089). */
class ExactLinearOdeReplTest extends AnyFlatSpec:

  private def exact(): Session = { val s = new Session(); s.execute("exact on"); s }

  "a linear ODE with no exact constant in its right-hand side" should "answer in the exact tier as x^3*y does" in {
    val s = exact()
    val xy  = s.execute("ode(x*y, y, x, 0, 1, 1)")
    val x3y = s.execute("ode(x^3*y, y, x, 0, 1, 1)")
    assert(!xy.contains("a decimal approximation"), xy)
    assert(xy.contains("shown as a decimal") == x3y.contains("shown as a decimal"), s"$xy / $x3y")
    assert(s.execute("ode(x*y, y, x, 0, 1, 1) == exp(1/2)").linesIterator.next() == "true")
    assert(new Session().execute("ode(x*y, y, x, 0, 1, 1)") == "1.64872")       // the decimal tier as before
  }

  "eigen's complex answer with whole parts" should "carry no decimal note" in {
    val s = exact()
    assert(s.execute("eigen([[0, -1], [1, 0]])") == "[[-i, i]]")
    assert(s.execute("eigen([[1, -2], [2, 1]])") == "[[(1.0 - 2.0i), (1.0 + 2.0i)]]")
    assert(s.execute("eigen([[1, -1], [1.5, 1]])").contains("a decimal approximation"))   // not whole: noted
  }
