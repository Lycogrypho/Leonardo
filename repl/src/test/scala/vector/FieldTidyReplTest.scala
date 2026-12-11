package it.grypho.scala.leonardo
package vector

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** Leonardo_Training/L_0108: `curl` and `div` answer their entries tidied, as `derive` and `grad` do, and fractions
 *  over one denominator add under `simplify` when that cancels something. */
class FieldTidyReplTest extends AnyFlatSpec:

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  /** Whether an answer is a zero or a column of zeros: no letter, every digit a `0`. */
  private def zeros(answer: String): Boolean =
    !answer.exists(_.isLetter) && answer.exists(_.isDigit) && answer.filter(_.isDigit).forall(_ == '0')

  "curl and div" should "answer a zero entry as 0" in {
    for mode <- List("exact on", "exact off") do
      val s = new Session(); s.execute(mode)
      for line <- List(
            "curl([[2*x + y], [x + 2*y*z], [y^2]], x, y, z)",
            "curl([[y^2 + 2*x*z^2 - 1], [(2*x + 1)*y], [2*x^2*z + z^3]], x, y, z)",
            "div([[x^2*y], [-x*y^2], [0]], x, y, z)",
            "div([[1/r], [0], [0]], r, t, z, cylindrical)",
            "laplacian(1/r, r, t, p, spherical)") do
        val answer = first(s, line)
        assert(zeros(answer), mode + ": " + line + " = " + answer)
  }

  "simplify" should "add fractions over one denominator when that cancels" in {
    for mode <- List("exact on", "exact off") do
      val s = new Session(); s.execute(mode)
      for line <- List(
            "simplify ((y - x)/(x + y) + (x - y)/(x + y))",
            "simplify (derive(x/(x^2 + y^2), x) - derive(-y/(x^2 + y^2), y))") do
        val answer = first(s, line)
        assert(answer.toDoubleOption.contains(0.0), mode + ": " + line + " = " + answer)
  }
