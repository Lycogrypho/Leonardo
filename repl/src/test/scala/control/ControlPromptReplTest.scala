package it.grypho.scala.leonardo
package control

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0092 at the prompt: the analysis functions bind, compose with definitions, and a refusal
 *  says why. */
class ControlPromptReplTest extends AnyFlatSpec:

  "the REPL" should "answer stability and poles of a defined transfer function" in
  {
    val s = Session()
    s.execute("G := 1/(s^2 + 3*s + 2)")
    assert(s.execute("isStable(G, s)") == "true")
    assert(s.execute("tfpoles(G, s)") == s.execute("[[-2, -1]]"))
  }

  it should "bind A, B, C, D := stateSpace(...) and check a linearisation's controllability chain" in
  {
    val s = Session()
    s.execute("A, B, C, D := stateSpace([[0, 1], [-2, -3]], [[0], [1]], [[1, 0]], [[0]])")
    assert(s.execute("A") == s.execute("[[0, 1], [-2, -3]]"))
    assert(s.execute("D") == s.execute("[[0]]"))
  }

  it should "say why an analysis was declined" in
  {
    val s = Session()
    assert(s.execute("tfpoles(exp(-2*s)/(s + 1), s)").contains("note: tfpoles declined:"))
    assert(s.execute("isStable(1/(s^2 + a*s + 1), s)").contains("note: isStable declined:"))
    assert(s.execute("c2d(1/(s + 1), s, z, 0, tustin)").contains("note: c2d declined:"))
  }

  it should "answer damp and the parts of a pole, and say why damp or arg declined (F_0501)" in
  {
    val s = Session()
    s.execute("G := 1/((s + 1)*(s + 3))")
    assert(s.execute("damp(G, s)") == s.execute("[[-3, 1, 3], [-1, 1, 1]]"))
    assert(s.execute("re(-1 + 2*i)") == "-1.0" && s.execute("im(-1 + 2*i)") == "2.0")
    val origin = s.execute("damp(1/(s*(s + 1)), s)")
    assert(origin.contains("note: damp declined:") && origin.contains("origin"), origin)
    assert(s.execute("arg(0)").contains("note: arg declined:"))
  }

  it should "answer dcgain, bode and a model row's c2d, and say why each declined (F_0094)" in
  {
    val s = Session()
    s.execute("G := 5/(s + 2)")
    assert(s.execute("dcgain(G, s)") == "2.5")
    assert(s.execute("dcgain(1/(s*(s + 1)), s)").contains("note: dcgain declined:"))
    assert(s.execute("bode(1/s, s, 0)").contains("note: bode declined:"))
    assert(s.execute("nyquist(1/s, s, 0)").contains("note: nyquist declined:"))
    assert(s.execute("d2c(1/(z - 0.5), z, s, 0.1, zoh)").contains("note: d2c declined:"))
    s.execute("sys := stateSpace([[0, 1], [0, 0]], [[0], [1]], [[1, 0]], [[0]])")
    assert(s.execute("c2d(sys, 0.1, tustin)").contains("note: c2d declined:"))
    assert(!s.execute("c2d(sys, 0.1, zoh)").contains("note"))
  }

  it should "answer margin with a note for an infinite margin, and say why it declined (F_0491)" in
  {
    val s = Session()
    val finite = s.execute("margin(1/(s*(s + 1)*(s + 2)), s)")
    assert(finite.startsWith("[[6.0") && !finite.contains("note"), finite)
    val open = s.execute("margin(2/(s + 1), s)")
    assert(open.contains("note: margin: no phase crossover, so the gain margin is infinite"), open)
    assert(s.execute("margin(exp(-s)/(s + 1), s)").contains("note: margin declined:"))
  }

  it should "name the special rows of a Routh table, and say why one declined (F_0490)" in
  {
    val s = Session()
    assert(s.execute("routhTable(1/(s^3 + s^2 + 2*s + 2), s)").contains("note: routhTable: row s^1 is all zeros"))
    assert(s.execute("routhTable(1/(s^5 + 2*s^4 + 2*s^3 + 4*s^2 + 11*s + 10), s)").contains("replaced by eps"))
    assert(s.execute("routhTable(1/(s^2 + a*s + b), s)").contains("note: routhTable declined:"))
    assert(!s.execute("routhTable(1/(s^3 + 2*s^2 + 3*s + 4), s)").contains("note"))
  }

  it should "convert between a model and its transfer function, and say why one declines (F_0492)" in
  {
    val s = Session()
    s.execute("sys := stateSpace([[0, 1], [-2, -3]], [[0], [1]], [[1, 0]], [[0]])")
    val g = s.execute("ss2tf(sys, s)")
    assert(!g.contains("note") && !g.contains("ss2tf"), g)
    assert(!s.execute("tf2ss(1/(s^2 + 3*s + 2), s)").contains("note"))
    assert(s.execute("ss2tf([[1, 2]], s)").contains("note: ss2tf declined:"))
    assert(s.execute("tf2ss(s^2/(s + 1), s)").contains("note: tf2ss declined: G is improper"))
    assert(!s.execute("expm([[0, 1], [-2, -3]]*t)").contains("note"))
    assert(s.execute("expm([[t, 0], [0, 1]]*t)").contains("note: expm declined:"))
  }
