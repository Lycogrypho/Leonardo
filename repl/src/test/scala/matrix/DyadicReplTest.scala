package it.grypho.scala.leonardo
package matrix

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0481 (Leonardo_Training/L_0124): a line whose answer is a `dyadic` call shows its fractions in full, whatever
 *  their length (the owner's decision 1); any other line keeps the `MaxDisplayDigits` rule. */
class DyadicReplTest extends AnyFlatSpec:

  private val Tenth = "3602879701896397/36028797018963968"

  "a dyadic line" should "show its fraction in full, with no shown-as-a-decimal note" in {
    val s = Session()
    assert(s.execute("dyadic(0.1)") == Tenth)
    assert(s.execute("d := dyadic(0.1)") == s"d := $Tenth")
    assert(s.execute("dyadic([[0.1, 0.5]])") == s"[[$Tenth, 1/2]]")
  }

  it should "leave every other line to the usual rule" in {
    val s = Session()
    s.execute("d := dyadic(0.1)")
    assert(!s.execute("d").contains(Tenth))
    assert(!s.execute("dyadic(0.1) + 1").contains("36028797018963968"))
  }

  it should "answer the exact literal under exact on, and say why it declines" in {
    val s = Session()
    s.execute("exact on")
    assert(s.execute("dyadic(0.1)") == "1/10")
    assert(Session().execute("dyadic(1 + i)").contains("note: dyadic declined: "))
  }
