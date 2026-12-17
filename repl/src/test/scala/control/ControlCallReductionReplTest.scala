package it.grypho.scala.leonardo
package control

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0488 (Leonardo_Training/L_0131): the steady-state error of a named closed loop, as CT 05 writes it. */
class ControlCallReductionReplTest extends AnyFlatSpec:

  "a named closed loop inside limit" should "answer, with no domain refusal" in {
    val s = Session()
    s.execute("G := 1/(s*(s+2))")
    s.execute("T := feedback(G, 1, s)")
    s.execute("E := 1 - T")
    for line <- List("limit(E/s, s, 0)", "limit(s*E/s^2, s, 0)") do
      val answer = s.execute(line)
      assert(answer.startsWith("2") && !answer.contains("domain"), s"$line gave $answer")
  }

  "a closed loop with bound gains" should "print as one rational, with no feedback call left" in {
    val s = Session()
    s.execute("G := 1/(s*(s+2))")
    s.execute("Kp := 4")
    s.execute("Ki := 2")
    val answer = s.execute("feedback((Kp + Ki/s)*G, 1, s)")
    assert(!answer.contains("feedback") && !answer.contains("Kp"), answer)
  }
