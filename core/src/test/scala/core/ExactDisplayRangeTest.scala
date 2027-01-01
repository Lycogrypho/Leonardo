package it.grypho.scala.leonardo
package core

import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0555: an exact surd or interval end outside the `Double` range is shown by its own digits, never as `Infinity` or
 *  `0.0`. */
class ExactDisplayRangeTest extends AnyFlatSpec:

  private val env = new Environment().withExactMode(true)

  private def shown(s: String): String =
    Parser.parse(s, Some(30)).get.eval(env).fold(l => fail(s"$s stays $l"), _.toString)

  "An exact surd past the Double range" should "show its leading digits" in
  {
    assert(shown("2^(1/2)*10^400") == "1.4142E+400")
    assert(shown("-(2^(1/2)*10^400)") == "-1.4142E+400")
    assert(shown("10^400 + 2^(1/2)") == "1.0000E+400")
  }

  "An exact surd below the Double range" should "not show as zero" in
  {
    assert(shown("2^(1/2)/10^400") == "1.4142E-400")
    assert(shown("-(2^(1/2)/10^2000)") == "-1.4142E-2000")
  }

  "A surd inside the range" should "show as before" in
  {
    assert(shown("2^(1/2)") == "√2")
    assert(shown("2^(1/2)*10^40") == "1.414213562373095E40")
  }

  "An exact interval past the Double range" should "show ends rounded outward" in
  {
    assert(shown("[10^400 + 1/3, 10^401 + 1/7]") == "[1.0000E+400, 1.0001E+401]")
    assert(shown("[-(10^401) - 1/7, -(10^400) - 1/3]") == "[-1.0001E+401, -1.0000E+400]")
    assert(shown("[1/3, 10^401 + 1/7]") == "[1/3, 1.0001E+401]")
  }
