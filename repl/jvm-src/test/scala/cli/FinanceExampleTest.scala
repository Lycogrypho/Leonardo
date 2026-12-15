package it.grypho.scala.leonardo
package cli

import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Path}


/** `examples/finance.leo` replayed through the real `:load` -- JVM ONLY, since it reads a file (F_0466).
 *
 *  Each function the script defines is checked against its closed form computed here in `Double`,
 *  so an edit to the script that changes what a name computes fails the build, as does a line the
 *  session refuses.  The script is found from the build's root or a module directory, whichever
 *  the test runs in.
 */
class FinanceExampleTest extends AnyFlatSpec:

  private val script: Path =
    Seq("examples", "../examples").map(d => Path.of(d, "finance.leo")).find(Files.exists(_))
      .getOrElse(fail("examples/finance.leo not found from the test's working directory"))

  /** A session with the script loaded and the display at full precision. */
  private def loaded(): Session =
    val s   = Session()
    val out = Session.loadFile(s, script.toString)
    assert(!out.startsWith("could not read"), out)
    assert(!out.linesIterator.exists(l => l.startsWith("parse error") || l.startsWith("error")), out)
    s.execute("precision 15")
    s

  private def value(s: Session, line: String): Double =
    val out = s.execute(line)
    out.toDoubleOption.getOrElse(fail(s"`$line` did not evaluate to a number: $out"))

  private def close(actual: Double, expected: Double): Boolean =
    math.abs(actual - expected) <= 1e-9 * math.max(1.0, math.abs(expected))

  "finance.leo" should "load without a refused line and define every function it documents" in
  {
    val s = loaded()
    val env = s.execute("env")
    Seq("fv", "pv", "annuity", "pmt", "effective", "continuous", "npv", "irr").foreach(name =>
      assert(env.contains(s"$name("), s"$name is not defined:\n$env"))
  }

  it should "compound and discount as the closed forms do" in
  {
    val s = loaded()
    assert(close(value(s, "fv(1000, 0.05, 10)"), 1000 * math.pow(1.05, 10)))
    assert(close(value(s, "pv(1000, 0.05, 10)"), 1000 / math.pow(1.05, 10)))
    assert(close(value(s, "annuity(0.05, 10)"), (1 - math.pow(1.05, -10)) / 0.05))
    assert(close(value(s, "pmt(10000, 0.05, 10)"), 10000 * 0.05 / (1 - math.pow(1.05, -10))))
    assert(close(value(s, "effective(0.12, 12)"), math.pow(1.01, 12) - 1))
    assert(close(value(s, "continuous(0.05)"), math.exp(0.05) - 1))
  }

  it should "discount a row of cash flows and find the rate that zeroes it" in
  {
    val s = loaded()
    assert(close(value(s, "npv(0.1, [[-100, 60, 60]])"), -100 + 60 / 1.1 + 60 / (1.1 * 1.1)))
    // -100 + 60/(1+r) + 60/(1+r)^2 = 0  is  10v^2 - 6v - 6 = 0 in v = 1 + r, so v = (3 + sqrt(69))/10
    val irr = value(s, "irr([[-100, 60, 60]])")
    assert(math.abs(irr - ((3 + math.sqrt(69)) / 10 - 1)) < 1e-6, irr)
  }

  it should "keep a function symbolic in an unbound argument" in
  {
    val s = loaded()
    s.execute("d := derive(pv(100, r, 5), r)")
    s.execute("r := 0.05")
    assert(close(value(s, "d"), -500 / math.pow(1.05, 6)))
  }
