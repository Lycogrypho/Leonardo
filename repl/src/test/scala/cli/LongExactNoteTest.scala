package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec

/** F_0407 (the owner's Decision 2): an exact value too long to print as a fraction prints as a decimal, and
 *  says so, since the text alone cannot be told from a `Double`. */
class LongExactNoteTest extends AnyFlatSpec:

  private def exactSession: Session =
    val s = new Session()
    s.execute("exact on")
    s

  private val Note = "note: shown as a decimal: an exact"

  "a long exact fraction" should "say it is shown as a decimal" in {
    val s = exactSession
    for line <- Seq("2^(1/2) + 3^(1/2)", "lu([[2^(1/2), 1], [1, 3^(1/2)]])", "harmonic(30)") do
      val out = s.execute(line)
      assert(out.contains(Note + " fraction of "), line + ": " + out)
    assert(s.execute("x := 2^(1/2) + 3^(1/2)").contains(Note), "an assignment's note")
  }

  it should "name the digits of the longer term" in {
    val s = exactSession
    assert(s.execute("1/3 + 1/10^13").contains(Note + " fraction of 14 digits"))
  }

  "a long surd" should "say so too" in {
    val s = exactSession
    val out = s.execute("(10^13 + 7)^(1/2)")
    assert(out.contains(Note + " value with parts of up to "), out)
  }

  "a short fraction, a long integer, a surd shown as itself and a Double" should "carry no such note" in {
    val s = exactSession
    for line <- Seq("1/3", "fact(30)", "2^(1/2)", "1/10^11") do
      assert(!s.execute(line).contains("shown as a decimal"), line)
    assert(!new Session().execute("2^(1/2) + 3^(1/2)").contains("shown as a decimal"))
  }
