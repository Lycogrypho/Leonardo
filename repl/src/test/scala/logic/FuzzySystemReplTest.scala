package it.grypho.scala.leonardo
package logic

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0417: a fuzzy inference system at the prompt -- bound to a name, stepped by `evalfis`, saved and
 *  replayed, and explaining a decline. */
class FuzzySystemReplTest extends AnyFlatSpec:

  private val tipper =
    "tipper := fis([[service, 0, 10, poor, trimf(0, 0, 10), good, trimf(0, 10, 10)]], " +
      "[[tip, 0, 30, low, trimf(0, 0, 30), high, trimf(0, 30, 30)]], " +
      "[\"if service is poor then tip is low\", \"if service is good then tip is high\"], mamdani)"

  private def first(s: Session, line: String): String = s.execute(line).linesIterator.next()

  private def stepped(exact: String, input: String): Double =
    val s = new Session(); s.execute(s"exact $exact"); s.execute(tipper)
    first(s, s"evalfis(tipper, $input)").toDouble

  "evalfis" should "step a system bound to a name, in both tiers" in {
    val off = stepped("off", "3")
    assert(off > 0 && off < 30, off)
    // the rules mirror each other about the middle, so 3 and 7 answer symmetric tips
    assert(math.abs(stepped("off", "7") - (30 - off)) < 1e-9)
    assert(math.abs(stepped("on", "[[3]]") - off) < 1e-12)
    assert(math.abs(stepped("off", "[[3]]") - off) < 1e-12)
  }

  "A saved session" should "replay the system and answer the same" in {
    val s = new Session(); s.execute(tipper)
    val script = s.script
    assert(script.contains("tipper := fis("), script)
    val replay = new Session()
    script.linesIterator.foreach(replay.execute)
    assert(first(replay, "evalfis(tipper, 3)") == first(s, "evalfis(tipper, 3)"))
  }

  "A system that does not build" should "say why under the unevaluated step" in {
    val s = new Session()
    val answer = s.execute("evalfis(fis([[x, 0, 1, a, trimf(0, 0, 1)]], [[y, 0, 1, b, trimf(0, 0, 1)]], " +
      "[\"if x is c then y is b\"], mamdani), 0.5)")
    assert(answer.contains("evalfis(") && answer.contains("evalfis declined:") && answer.contains("c"), answer)
  }
