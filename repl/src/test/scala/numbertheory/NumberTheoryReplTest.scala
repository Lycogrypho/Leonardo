package it.grypho.scala.leonardo
package numbertheory

import org.scalatest.flatspec.AnyFlatSpec

import cli.Session


/** F_0005 at the prompt: the answers, the note beside a refusal, and a saved session. */
class NumberTheoryReplTest extends AnyFlatSpec:

  private def exactSession(): Session =
    val s = Session()
    s.execute("exact on")
    s

  "the functions" should "answer exactly under exact on" in
  {
    val s = exactSession()
    for (line, answer) <- List(
        "gcd(84, 30)"                 -> "6",
        "factorint(360)"              -> "[[2, 3], [3, 2], [5, 1]]",
        "totient(360)"                -> "96",
        "isprime(2^61 - 1)"           -> "true",
        "modinv(3, 11)"               -> "4",
        "crt([[2, 3, 2]], [[3, 5, 7]])" -> "23",
        "primepi(10^6)"               -> "78498",
        "cfrac(415/93)"               -> "[[4, 2, 6, 7]]",
        "bernoulli(12)"               -> "-691/2730",
        "partitions(100)"             -> "190569292")
    do assert(s.execute(line) == answer, line)
  }

  it should "answer decimals outside it" in
  {
    val s = Session()
    assert(s.execute("gcd(84, 30)") == "6.0")
    assert(s.execute("isprime(97)") == "true")
    assert(s.execute("bernoulli(2)") == "0.16667")
  }

  "a refusal" should "leave the call as written and say why" in
  {
    val s = exactSession()
    for (line, why) <- List(
        "modinv(6, 9)"                             -> "share the factor 3",
        "crt([[1, 2]], [[4, 6]])"                  -> "no whole number satisfies all the congruences",
        "isprime(2^89 - 1)"                        -> "proves primality only below",
        "factorint(1000000000039*1000000000061)"   -> "MaxNumberTheoryWork",
        "gcd(5/2, 3)"                              -> "5/2 is not a whole number",
        "bell(-1)"                                 -> "at least 0")
    do
      val out  = s.execute(line)
      val name = line.takeWhile(_ != '(')
      assert(out.startsWith(s"$name(") && out.contains(s"note: $name declined: ") && out.contains(why), out)
  }

  it should "say that a decimal past 2^53 needs exact mode" in
  {
    val out = Session().execute("isprime(2^61 - 1)")
    assert(out.startsWith("isprime(") && out.contains("use exact on"), out)
  }

  "a call with a free name" should "wait without a note" in
  {
    val s = Session()
    assert(s.execute("gcd(n, 30)") == "gcd(n, 30.0)")
    s.execute("n := 84")
    assert(s.execute("gcd(n, 30)") == "6.0")
  }

  "the words" should "be reserved" in
  {
    for f <- NumberFunction.values do
      assert(Session().execute(s"${f.word} := 3") == s"cannot assign to '${f.word}': it is a reserved word")
  }

  "a saved definition" should "come back through :save and :load" in
  {
    val s = exactSession()
    s.execute("f := factorint(n)")
    s.execute("g := crt([[2, 3, 2]], [[3, 5, m]])")
    val t = Session()
    s.script.linesIterator.filter(_.nonEmpty).foreach(t.execute)
    for u <- List(s, t) do
      u.execute("n := 360")
      u.execute("m := 7")
    assert(t.execute("f") == "[[2, 3], [3, 2], [5, 1]]" && t.execute("g") == "23")
    assert(s.execute("f") == t.execute("f"))
  }

  "latex on" should "typeset a call as a named function" in
  {
    val s = Session()
    s.execute("latex on")
    s.execute("gcd(n, 30)")
    assert(s.lastLatex.exists(_.contains("gcd")), s.lastLatex)
  }

  "a call" should "be an integrand, a sample and a term like any other" in
  {
    val s = exactSession()
    assert(s.execute("sum(totient(k), k, 1, 10)") == "32")
    assert(s.execute("tabulate(bell(k), k, 0, 5)") == "[[1, 1, 2, 5, 15, 52]]")
    assert(s.execute("derive(bell(x), x)").startsWith("derive("))
  }
