package it.grypho.scala.leonardo
package probability

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0534 (Leonardo_Training/L_0144): the FP transcripts under `exact on`, which answered decimals with the
 *  "decimal approximation" or "look exact" note. */
class ExactDistributionReplTest extends AnyFlatSpec:

  private def exactSession(): Session =
    val s = Session()
    s.execute("exact on")
    s

  "a named distribution under exact on" should "echo exactly and answer exact fractions with no note" in {
    val s = exactSession()
    assert(s.execute("B := binomial(10, 1/2)") == "B := binomial(10, 1/2)")
    val expected = List(
      "pdf(B, 3)"                            -> "15/128",
      "cdf(B, 2)"                            -> "7/128",
      "prob(B, 2, 4)"                        -> "375/1024",
      "expect(B)"                            -> "5",
      "variance(B)"                          -> "5/2",
      "quantile(B, 1/2)"                     -> "5",
      "variance(hypergeometric(20, 7, 5))"   -> "273/304",
      "pdf(geometric(1/4), 3)"               -> "9/64",
      "pdf(uniform(0, 3), 1)"                -> "1/3")
    for (line, answer) <- expected do
      assert(s.execute(line) == answer, line)
  }

  "a random variable bound to an exact distribution" should "answer the predicate and linear forms exactly" in {
    val s = exactSession()
    s.execute("X := binomial(10, 1/2)")
    assert(s.execute("prob(X < 3)") == "7/128")
    assert(s.execute("expect(2*X + 3, X)") == "13")
    assert(s.execute("variance(2*X + 3, X)") == "10")
  }

  "the poisson" should "answer its closed form at the working precision, not a Double" in {
    val s = exactSession()
    val answer = s.execute("pdf(poisson(2), 3)")
    assert(answer.startsWith("0.18045") && !answer.contains("no exact method"), answer)
  }

  "a saved session" should "write an exact distribution under exact on and read it back exactly" in {
    val s = exactSession()
    s.execute("B := binomial(10, 1/3)")
    s.execute("exact off")
    val script = s.script
    val lines  = script.linesIterator.toList
    val at     = lines.indexWhere(_.contains("binomial(10, 1/3)"))
    assert(at > 0 && lines.take(at).findLast(_.startsWith("exact ")).contains("exact on"), script)
    val t = Session()
    t.load(script)
    // The script ends in the session's own mode, `exact off`; the binding itself came back exact.
    assert(t.execute("B") == "binomial(10, 1/3)")
    t.execute("exact on")
    assert(t.execute("pdf(B, 0)") == "1024/59049")
  }

  "exact off" should "keep the decimal distribution as before" in {
    val s = Session()
    assert(s.execute("B := binomial(10, 1/2)").contains("binomial(10.0, 0.5)"))
    assert(s.execute("pdf(B, 3)").startsWith("0.11719"))
  }
