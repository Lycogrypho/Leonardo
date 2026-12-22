package it.grypho.scala.leonardo
package transform

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0494 (Leonardo_Training/L_0137) -- `laplace` of a model in an unknown function at the prompt: CT 01's route
 *  from a model to its transfer function, the decline notes, and `:save`. */
class LaplaceUnknownReplTest extends AnyFlatSpec:

  private val ct01 = "laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0)"

  "CT 01's model" should "become an equation in Y that solve answers" in {
    val s = new Session()
    assert(s.execute(ct01) == "(((k * Y) + (c * (s * Y))) + (m * ((s ^ 2.0) * Y))) = U")
    assert(s.execute(s"solve($ct01, Y)") == "Y := (U / ((k + (c * s)) + (m * (s ^ 2.0))))")
    // checked numerically: at m = 1, c = 3, k = 2, s = 1 the transfer function Y/U is 1/6
    for line <- List("m := 1", "c := 3", "k := 2", "s := 1", "U := 6") do s.execute(line)
    assert(s.execute("Y") == "1.0")
  }

  it should "be solved through a name bound to the call, which stays late-bound as every functional does" in {
    val s = new Session()
    assert(s.execute(s"eq := $ct01").startsWith("eq := laplace("))
    assert(s.execute("solve(eq, Y)") == "Y := (U / ((k + (c * s)) + (m * (s ^ 2.0))))")
  }

  it should "keep the initial values as symbols, and read them when bound" in {
    val s = new Session()
    val free = s.execute("laplace(y'' + y = 0, y, t, s)")
    assert(free.contains("y0") && free.contains("dy0") && !free.contains("note"), free)
    s.execute("y0 := 1")
    s.execute("dy0 := 0")
    assert(s.execute("solve(laplace(y'' + y = 0, y, t, s), Y)").startsWith("Y := "))
    for line <- List("s := 2") do s.execute(line)
    assert(s.execute("Y") == "0.4")   // s/(s² + 1) at s = 2: the cosine's transform
  }

  "a model laplace cannot transform" should "stay as written with a note saying why" in {
    val s = new Session()
    assert(s.execute("laplace(y*y' = 0, y, t, s)") ==
      "laplace((y * y') = 0.0, y, t, s)\n  note: laplace declined: the model is not linear with constant " +
      "coefficients: the coefficient of y, y', depends on y'")
    assert(s.execute("laplace(y' = u', y, t, s)").contains(
      "note: laplace declined: u' is the derivative of u, which is not a named unknown"))
  }

  it should "survive :save and reload" in {
    val s = new Session()
    s.execute("bad := laplace(y*y' = 0, y, t, s)")
    val t = new Session()
    s.script.linesIterator.foreach(t.execute)
    assert(t.execute("bad") == s.execute("bad"))
  }

  "the prime" should "stay a parse error outside the call" in {
    assert(new Session().execute("y' + 1").startsWith("parse error:"))
  }
