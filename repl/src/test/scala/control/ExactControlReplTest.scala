package it.grypho.scala.leonardo
package control

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0487 (Leonardo_Training/L_0130): under `exact on` the control commands print exact answers, with no
 *  rationalize offer, as CT 01 – 06 show them. */
class ExactControlReplTest extends AnyFlatSpec:

  private def exactSession(): Session =
    val s = Session()
    s.execute("exact on")
    s

  "the control commands under exact on" should "print no decimal and offer no rationalization" in {
    val s = exactSession()
    for line <- List("feedback(1/(s*(s+2)), 1, s)", "series(1/(s+1), 2/(s+3), s)",
                     "routhTable(1/(s^3 + s^2 + 2*s + 2), s)", "ctrb([[0, 1], [-2, -3]], [[0], [1/3]])",
                     "acker([[0, 1], [-2, -3]], [[0], [1]], [[-2, -3]])", "c2d(1/(s+1), s, z, 1/10, tustin)",
                     "ztrans(n, n, z)", "invztrans(z/((z - 1/2)*(z - 1/3)), z, n)") do
      val answer = s.execute(line)
      assert(!answer.contains(".") && !answer.contains("rationalize") && !answer.contains("approximation"),
             s"$line gave $answer")
  }

  "the DC gain of a zoh discretisation" should "be read by limit" in {
    val s = exactSession()
    val answer = s.execute("limit(c2d(1/((s+1)*(s+2)), s, z, 1/5, zoh), z, 1)")
    assert(answer.startsWith("0.5") || answer.startsWith("0.49999") || answer.startsWith("0.50000"), answer)
  }
