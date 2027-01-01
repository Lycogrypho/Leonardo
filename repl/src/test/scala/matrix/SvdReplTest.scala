package it.grypho.scala.leonardo
package matrix

import cli.Session
import org.scalatest.flatspec.AnyFlatSpec

/** F_0061 at the prompt: the factors bind by tuple assignment, the scalar answers print as
 *  numbers, and the four names are reserved while the slot word `full` is not.
 */
class SvdReplTest extends AnyFlatSpec:

  "the REPL" should "bind U, S, V := svd(A) and reconstruct A from them" in
  {
    val s = Session()
    s.execute("A := [[1, 2], [3, 4], [5, 6]]")
    s.execute("U, S, V := svd(A)")
    // Numerically (F_0470): a rounding residual now shows in significant digits, so the displays differ; `=` is
    // the session's tolerance.
    assert(s.execute("max(abs(U * S * transpose(V) - A)) = 0") == "true")
    s.execute("Uf, Sf, Vf := svd(A, full)")
    assert(s.execute("max(abs(Uf * Sf * transpose(Vf) - A)) = 0") == "true")
    assert(s.execute("max(abs(transpose(Uf) * Uf - eye(3))) = 0") == "true")
  }

  it should "print rank, cond and pinv as values" in
  {
    val s = Session()
    assert(s.execute("rank([[1, 2], [2, 4]])") == s.execute("1"))
    assert(s.execute("cond([[1, 2], [2, 4]])") == "inf")
    assert(s.execute("pinv([[4, 7], [2, 6]])") == s.execute("inv([[4, 7], [2, 6]])"))
  }

  it should "reserve svd, pinv, rank and cond but leave full usable as a name" in
  {
    val s = Session()
    for name <- List("svd", "pinv", "rank", "cond") do
      assert(s.execute(s"$name := 3") == s"cannot assign to '$name': it is a reserved word")
    s.execute("full := 3")
    assert(s.execute("full + 1") == s.execute("4"))
  }

  it should "append the reason when a real matrix is refused, and nothing for a symbolic one" in
  {
    val s = Session()
    val big = s.execute("svd(ones(1001, 100))")
    assert(big.startsWith("svd(ones(1001.0, 100.0))") && big.contains("note: svd declined: the matrix is 1001x100"), big)
    assert(s.execute("rank([[1, 0], [0, 1]], 2)").contains("note: rank declined: the tolerance must be a number in [0, 1)"))
    assert(s.execute("cond(ones(1001, 100))").contains("note: cond declined"))
    assert(s.execute("pinv(ones(1001, 100))").contains("note: pinv declined"))
    assert(!s.execute("svd([[x, 1], [0, 1]])").contains("note"))
  }

  it should "say that the inverse of a numerically singular matrix is rounding noise" in
  {
    val s = Session()
    s.execute("A := [[1, 2, 3], [4, 5, 6], [7, 8, 9]]")
    for line <- List("inv(A)", "A^(-1)", "A^(-2)", "1/A", "A/A", "inv(10^6*A)") do
      val out = s.execute(line)
      assert(out.contains("note: the matrix is singular to working precision"), s"$line: $out")
      assert(!out.startsWith("inv("), s"the answer stays: $out")
    // a matrix that is only badly conditioned has a good inverse, and an exact zero pivot already declines
    for line <- List("inv([[1, 2], [3, 4]])", "inv(tabulate(1/(r + c - 1), r, c, 5, 5))", "A^2", "A/2",
                     "inv([[1, 2], [2, 4]])", "inv([[10^(-9), 0], [0, 10^(-9)]])") do
      val out = s.execute(line)
      assert(!out.contains("rounding noise") && !out.contains("error"), s"$line: $out")
    s.execute("exact on")
    assert(!s.execute("inv([[1, 2, 3], [4, 5, 6], [7, 8, 9]])").contains("rounding noise"))
  }

  it should "round-trip a session holding the factors through script and load" in
  {
    // Before F_0088 the factors were saved at display precision, and the reconstruction from
    // the reloaded U and V came back as [[3.00002, 1.0E-5], [4.0, 5.00001]].
    val s = Session()
    s.execute("U, S, V := svd([[3, 0], [4, 5]])")
    val t = Session()
    t.load(s.script)
    for name <- List("U", "S", "V") do assert(t.execute(name) == s.execute(name), name)
    assert(t.execute("U * S * transpose(V)") == s.execute("[[3, 0], [4, 5]]"))
  }
