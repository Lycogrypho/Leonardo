package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0473 at the prompt: `decimal` shows its digits, says when they are a `Double`'s or why it declined, and
 *  survives `:save`; `digits` measures an exact answer. */
class DecimalReadoutReplTest extends AnyFlatSpec:

  "decimal" should "show e to fifty decimals under exact on" in {
    val s = new Session()
    s.execute("exact on")
    assert(s.execute("decimal(exp(1), 50)") == "2.71828182845904523536028747135266249775724709369996")
    assert(s.execute("d := decimal(1/7, 12)") == "d := 0.142857142857")
  }

  it should "say that a Double's digits are its binary value's" in {
    val s = new Session()
    val out = s.execute("decimal(0.1, 20)")
    assert(out.startsWith("0.10000000000000000555"), out)
    assert(out.contains("note: the digits of a Double"), out)
  }

  it should "say why it declined" in {
    val s = new Session()
    val out = s.execute("decimal(1, 2.5)")
    assert(out.contains("note: decimal declined: the decimals must be a whole number from 0 to 1000"), out)
  }

  it should "survive save and load, in either mode" in {
    val s = new Session()
    s.execute("exact on")
    s.execute("d := decimal(exp(1), 40)")
    s.execute("exact off")
    val t = new Session()
    t.load(s.script)
    assert(t.execute("d") == "2.7182818284590452353602874713526624977572")
  }

  "digits" should "measure an exact answer" in {
    val s = new Session()
    s.execute("exact on")
    assert(s.execute("digits(harmonic(30))") == "13")   // 9304682830147/2329089562800
  }
