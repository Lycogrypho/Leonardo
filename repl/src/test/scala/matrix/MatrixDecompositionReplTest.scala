package it.grypho.scala.leonardo
package matrix

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** REPL-level behaviour of the `lu` and `qr` decompositions, whose results are row-vector
 *  matrices of matrices.
 *
 *  Split out of `MatrixDecompositionTest` by issue 5.2 phase 1.1.
 */
class MatrixDecompositionReplTest extends AnyFlatSpec:

  "jordan in exact mode" should "bind the exact Jordan form of a defective matrix (F_0176)" in
  {
    val s = Session()
    s.execute("exact on")
    assert(s.execute("P, J := jordan([[0, 4], [-1, 4]])") ==
      "P := [[-2, 1], [-1, 0]]\nJ := [[2, 1], [0, 2]]")
    assert(s.execute("P * J * inv(P) == [[0, 4], [-1, 4]]") == "true")
  }

  // F_0405: a declined decomposition says why, rather than echoing the call as a parse problem would.
  private def noteOf(out: String): Option[String] =
    out.linesIterator.find(_.startsWith("  note: ")).map(_.stripPrefix("  note: "))

  "a declined lu" should "say it is not square" in
  {
    val s = Session()
    assert(noteOf(s.execute("lu([[1, 2, 3], [4, 5, 6]])")).contains("lu declined: a 2×3 matrix is not square"))
  }

  it should "name the first cell that did not evaluate to a number" in
  {
    val s = Session()
    assert(noteOf(s.execute("lu([[1, 2], [k, 2]])")).contains("lu declined: entry (2, 1), k, did not evaluate to a number"))
  }

  it should "name a complex cell" in
  {
    val s = Session()
    assert(noteOf(s.execute("lu([[1, 2], [i, 2]])")).exists(n => n.startsWith("lu declined: entry (2, 1)") && n.endsWith("is complex: the decomposition is over the real numbers")))
  }

  it should "say a dense singular matrix needs exact on, which then factors it" in
  {
    val s = Session()
    assert(noteOf(s.execute("lu([[1, 2], [2, 4]])")).exists(n =>
      n.startsWith("lu declined: the matrix is singular (a zero pivot)") && n.contains("exact on")))
    s.execute("exact on")
    val out = s.execute("lu([[1, 2], [2, 4]])")
    assert(out.startsWith("[[") && !out.contains("declined"), out)
  }

  it should "carry no note when it answers, or when its argument is a free name" in
  {
    val s = Session()
    assert(noteOf(s.execute("lu([[1, 2], [3, 4]])")).isEmpty)
    assert(s.execute("lu(B)") == "lu(B)")
  }

  it should "be the message of a tuple assignment, not advice to use lu" in
  {
    val s = Session()
    assert(s.execute("L, U, P := lu([[1, 2], [k, 2]])") ==
      "tuple assignment: lu declined: entry (2, 1), k, did not evaluate to a number")
    // With no reason to give, the general message stands.
    assert(s.execute("L, U, P := 3").startsWith("tuple assignment: right-hand side must evaluate to a 1xn row"))
  }

  "a declined qr" should "name a cell that did not evaluate to a number" in
  {
    val s = Session()
    assert(noteOf(s.execute("qr([[k], [1]])")).contains("qr declined: entry (1, 1), k, did not evaluate to a number"))
  }

  "a declined eigen" should "say it is not square" in
  {
    val s = Session()
    assert(noteOf(s.execute("eigen([[1, 2, 3], [4, 5, 6]])")).contains("eigen declined: a 2×3 matrix is not square"))
  }

  "a declined eig" should "say the matrix is defective" in
  {
    val s = Session()
    assert(noteOf(s.execute("eig([[1, 1], [0, 1]])")).exists(n =>
      n.startsWith("eig declined: the eigenvectors do not form a basis: the matrix is defective") && n.contains("jordan")))
  }

  "a declined jordan" should "say a numeric Jordan block is not computable, and how to get the exact one" in
  {
    val s = Session()
    val note = noteOf(s.execute("jordan([[1, 1], [0, 1]])"))
    assert(note.exists(n => n.startsWith("jordan declined: the eigenvectors do not form a basis") &&
      n.contains("a Jordan block is not computable in floating point")), note)
    s.execute("exact on")
    assert(noteOf(s.execute("jordan([[1, 1], [0, 1]])")).isEmpty)
  }

  "the REPL" should "compute lu(A) and display [[L, U, P]]" in
  {
    val s = Session()
    s.execute("A := [[1, 2], [3, 4]]")
    val out = s.execute("lu(A)")
    // Result is a 1x3 matrix: [[L, U, P]] displayed as a _Matrix of _MatrixValue strings
    assert(out.nonEmpty, "expected non-empty output from lu(A)")
    assert(!out.startsWith("parse error"))
  }

  "the REPL" should "compute qr(A) and display [[Q, R]]" in
  {
    val s = Session()
    s.execute("A := [[1, 2], [3, 4]]")
    val out = s.execute("qr(A)")
    assert(out.nonEmpty, "expected non-empty output from qr(A)")
    assert(!out.startsWith("parse error"))
  }
