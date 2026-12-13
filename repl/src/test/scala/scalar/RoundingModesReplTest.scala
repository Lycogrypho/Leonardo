package it.grypho.scala.leonardo
package scalar

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0448 at the prompt: the rounding modes and the decimals, exact under `exact on`. */
class RoundingModesReplTest extends AnyFlatSpec:

  "the REPL" should "round in each mode and to decimals" in {
    val s = Session()
    assert(s.execute("round(2.5, even)") == "2.0" && s.execute("round(-2.7, zero)") == "-2.0")
    assert(s.execute("round(3.14159, 2)") == "3.14" && s.execute("round(0.125, 2, even)") == "0.12")
  }

  it should "answer exactly under exact on" in {
    val s = Session()
    s.execute("exact on")
    assert(s.execute("round(5/2, even)") == "2" && s.execute("round(1/3, 3)") == "333/1000")
  }

  it should "leave the mode words free as names" in {
    val s = Session()
    s.execute("even := 3")
    assert(s.execute("even + 1") == "4.0")
    // in the last slot the word is the mode, never the name
    assert(s.execute("round(2.5, even)") == "2.0")
  }

  it should "say why a number of decimals that is not whole declines" in {
    val out = Session().execute("round(3.14159, 1.5)")
    assert(out.contains("round declined:") && out.contains("whole number"), out)
  }
