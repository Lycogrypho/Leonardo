package it.grypho.scala.leonardo
package transform

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0495 (Leonardo_Training/L_0138): the geometric spellings answer at the prompt, and a sequence no rule reads
 *  says so. */
class ZTransformFormsReplTest extends AnyFlatSpec:

  "ztrans at the prompt" should "answer 1/2^n and say why 1/n stays" in {
    val s = Session()
    val answer = s.execute("ztrans(1/2^n, n, z)")
    assert(!answer.contains("ztrans") && !answer.contains("note"), answer)
    val declined = s.execute("ztrans(1/n, n, z)")
    assert(declined.contains("ztrans declined:") && declined.contains("no rule"), declined)
  }
