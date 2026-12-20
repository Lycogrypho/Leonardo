package it.grypho.scala.leonardo
package control

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0065 at the prompt: the LQR gain and the filter state bind by tuple assignment, the filter's
 *  output feeds back as its input, and a refusal says why. */
class RiccatiReplTest extends AnyFlatSpec:

  "the REPL" should "bind the LQR gain and solution, and close a stable loop" in
  {
    val s = Session()
    s.execute("K, P := dlqr([[1.2, 1], [0, 0.9]], [[0], [1]], eye(2), 1)")
    assert(s.execute("isStableDiscrete(1/(z - 0.5), z)") == "true")   // the predicate is wired
    val rho = s.execute("max(abs(eigen([[1.2, 1], [0, 0.9]] - [[0], [1]] * K)))")
    assert(rho.toDouble < 1.0, rho)
  }

  it should "feed kalmanStep's output back as its input" in
  {
    val s = Session()
    s.execute("sys := stateSpace(1, 0, 1, 0)")
    s.execute("x, P := kalmanStep(0, 1, 0, 2, sys, 0, 1)")
    s.execute("x, P := kalmanStep(x, P, 0, 2, sys, 0, 1)")
    assert(s.execute("x") == "[[1.33333]]")     // the running mean of a prior 0 (weight 1) and two 2s
  }

  it should "say why a problem with no stabilising solution was declined" in
  {
    val s = Session()
    val out = s.execute("dare([[2, 0], [0, 0.5]], [[0], [1]], eye(2), 1)")
    assert(out.contains("note: dare declined: no stabilising solution exists"), out)
  }

  // F_0496 (Leonardo_Training/L_0141): each call words the missing solution in its own terms.
  it should "give kalmanGain on an undetectable pair the estimator's reason, not the regulator's" in
  {
    // A velocity sensor: C = [0, 1] never sees the position, whose eigenvalue 1 is on the unit circle.
    val note = Session().execute("kalmanGain([[1, 1/10], [0, 1]], [[0, 1]], eye(2)/100, [[1/10]])")
    assert(note.contains("kalmanGain declined:") && note.contains("(A, C) is not detectable"), note)
    assert(!note.contains("(A, B)") && !note.contains("dlyap"), note)
  }

  it should "keep the regulator's reason for dlqr on an unstabilisable pair" in
  {
    // B = 0: the unstable mode 2 cannot be moved.
    val note = Session().execute("dlqr([[2]], [[0]], [[1]], [[1]])")
    assert(note.contains("dlqr declined:") && note.contains("(A, B) is not stabilisable"), note)
    assert(!note.contains("dlyap") && !note.contains("(A, C)"), note)
  }

  it should "say only that A is not stable when dlyap declines" in
  {
    val note = Session().execute("dlyap([[2]], [[1]])")
    assert(note.contains("dlyap declined:") && note.contains("A is not stable"), note)
    assert(!note.contains("(A, B)") && !note.contains("(A, C)"), note)
  }

  // F_0507: the decline also comes from a stability proof that ran out, so it must not assert an eigenvalue
  it should "not claim an eigenvalue outside the circle when stability was only not proved" in
  {
    // eigenvalues 1/2 and 1/2, but the powers pass 1e150 before they shrink
    val note = Session().execute("dlyap([[1/2, 10^151], [0, 1/2]], eye(2))")
    assert(note.contains("dlyap declined:") && note.contains("could not be proved"), note)
    assert(!note.contains("on or outside"), note)
  }

  // F_0514: A is proved stable, but the solution 2e308 is past the Double range
  it should "say the solution left the finite numbers when A is stable and the doubling overflows" in
  {
    val note = Session().execute("dlyap([[0.5]], [[1.5e308]])")
    assert(note.contains("dlyap declined:") && note.contains("finite numbers"), note)
    assert(!note.contains("not stable") && !note.contains("could not be proved"), note)
  }
