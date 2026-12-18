package it.grypho.scala.leonardo
package control

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0489 (Leonardo_Training/L_0133): CT 04's step response at the prompt, exact and with no approximation note. */
class ExactStepResponseReplTest extends AnyFlatSpec:

  "a step response through a complex pair under exact on" should "print no decimal and no approximation note" in {
    val s = Session()
    s.execute("exact on")
    val answer = s.execute("step(1/(s^2 + 2*s + 5), s, t)")
    assert(!answer.contains(".") && !answer.contains("approximation") && answer.contains("exp"), answer)
  }
