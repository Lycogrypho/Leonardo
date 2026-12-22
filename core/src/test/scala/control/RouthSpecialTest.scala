package it.grypho.scala.leonardo
package control

import core.*
import matrix._Matrix
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0490 -- the Routh table with a free gain, and its two special cases in the textbook form: a zero first
 *  entry replaced by `eps`, a row of zeros by the derivative of the auxiliary polynomial, each with a note. */
class RouthSpecialTest extends AnyFlatSpec:

  private val env = new Environment()

  private def parse(src: String, exact: Option[Int] = None): _Expression =
    val r = Parser.parse(src, exact)
    assert(r.successful, s"parse failed for \"$src\": $r")
    r.get

  private def close(a: Double, b: Double) = math.abs(a - b) <= 1e-9 * math.max(1.0, math.abs(b))

  /** The table's cells as expressions, row by row. */
  private def table(r: Either[_Expression, _Value]): Vector[Vector[_Expression]] = r match
    case Right(m: _MatrixValue) => Vector.tabulate(m.rows)(i => Vector.tabulate(m.cols)(j => _Number(m(i, j))))
    case Left(m: _Matrix)       => m.elems.grouped(m.cols).toVector
    case other                  => fail(s"expected a table, got $other")

  /** A cell read as a number with `name` bound to `x`. */
  private def at(cell: _Expression, name: String, x: Double): Double =
    cell.eval(env.withBinding(name, _Number(x))) match
      case Right(_Number(d)) => d
      case other             => fail(s"$cell at $name = $x: $other")

  private def signChanges(xs: Seq[Double]): Int = xs.sliding(2).count(p => math.signum(p(0)) != math.signum(p(1)))

  "a free gain" should "give the first column as expressions in it" in
  {
    // s³ + K s² + 2s + 1: rows [1, 2], [K, 1], [(2K − 1)/K, 0], [1, 0].
    val t = table(parse("routhTable(1/(s^3 + K*s^2 + 2*s + 1), s)").eval(env))
    assert(t.size == 4 && t.forall(_.size == 2), t)
    for k <- Seq(3.0, 0.25, 1e-3, 1e4) do
      val col = t.map(row => at(row(0), "K", k))
      assert(close(col(0), 1) && close(col(1), k) && close(col(2), (2 * k - 1) / k) && close(col(3), 1), s"K = $k: $col")
    // Stable exactly when K > 1/2: no sign change there, two below.
    assert(signChanges(t.map(row => at(row(0), "K", 3))) == 0)
    assert(signChanges(t.map(row => at(row(0), "K", 0.25))) == 2)
  }

  it should "decline two free names, saying why" in
  {
    val n = parse("routhTable(1/(s^2 + a*s + b), s)").asInstanceOf[_Routh]
    assert(n.eval(env) == Left(n))
    assert(n.declineReason(env).exists(_.contains("one free parameter")))
  }

  "a row of zeros" should "be replaced by the derivative of the auxiliary polynomial, with a note" in
  {
    // s³ + s² + 2s + 2 = (s + 1)(s² + 2): row s¹ vanishes; A(s) = s² + 2, A'(s) = 2s.
    val expected = Vector(Vector(1.0, 2.0), Vector(1.0, 2.0), Vector(2.0, 0.0), Vector(2.0, 0.0))
    val n = parse("routhTable(1/(s^3 + s^2 + 2*s + 2), s)").asInstanceOf[_Routh]
    n.eval(env) match
      case Right(m: _MatrixValue) =>
        assert(Vector.tabulate(m.rows)(i => Vector.tabulate(m.cols)(j => m(i, j))) == expected, m)
      case other => fail(s"a Double plant keeps a dense table: $other")
    assert(n.note(env).exists(nt => nt.contains("auxiliary") && nt.contains("s^1")), n.note(env))
    // Exact input: the same table, in exact cells.
    val exact = parse("routhTable(1/(s^3 + s^2 + 2*s + 2), s)", exact = Some(30)).eval(env)
    val cells = table(exact).map(_.map {
      case r: _Rational => r.toDouble
      case other        => fail(s"not exact: $other")
    })
    assert(cells == expected, cells)
  }

  it should "be read in a decimal plant where the Double table reads it, not hidden by binary rounding (F_0521)" in
  {
    // s³ + 0.1s² + 0.3s + 0.03 = (s² + 0.3)(s + 0.1): marginally stable.  By the coefficients' binary values row s¹
    // is a residue near 1e-17, not 0; read at RationalEps of its terms, as routhTable reads it, it is the zero row.
    val n = parse("routhTable(1/(s^3 + 0.1*s^2 + 0.3*s + 0.03), s)").asInstanceOf[_Routh]
    val t = table(n.eval(env)).map(_.map(c => at(c, "s", 0)))
    val expected = Vector(Vector(1.0, 0.3), Vector(0.1, 0.03), Vector(0.2, 0.0), Vector(0.03, 0.0))
    assert(t.size == 4 && t.zip(expected).forall((r, e) => r.zip(e).forall(close)), t)
    assert(n.note(env).exists(nt => nt.contains("auxiliary") && nt.contains("s^1")), n.note(env))
  }

  "a zero first entry" should "be replaced by eps, read as eps -> 0+" in
  {
    // s⁵ + 2s⁴ + 2s³ + 4s² + 11s + 10: row s³ is [0, 6]; two right-half-plane poles.
    val n = parse("routhTable(1/(s^5 + 2*s^4 + 2*s^3 + 4*s^2 + 11*s + 10), s)").asInstanceOf[_Routh]
    val t = table(n.eval(env))
    assert(t.size == 6, t)
    assert(close(at(t(2)(0), "eps", 0.5), 0.5), "the eps row starts with eps itself")
    for eps <- Seq(1e-3, 1e-6) do
      assert(signChanges(t.map(row => at(row(0), "eps", eps))) == 2, s"eps = $eps")
    assert(n.note(env).exists(nt => nt.contains("eps") && nt.contains("s^3")), n.note(env))
  }

  it should "take a fresh name when G already uses eps" in
  {
    val src = "routhTable(eps/(s^5 + 2*s^4 + 2*s^3 + 4*s^2 + 11*s + 10), s)"
    val n = parse(src).asInstanceOf[_Routh]
    assert(n.note(env).exists(nt => !nt.contains(" eps ") && nt.contains("eps1")), n.note(env))
  }

  "a denominator free of s" should "give its one-row table with a gain as it does without one (F_0529)" in
  {
    val k = table(parse("routhTable(1/K, s)").eval(env))
    assert(k.size == 1 && k.head.size == 1 && close(at(k.head.head, "K", 3), 3), k)
  }

  "a regular table" should "carry no note" in
  {
    assert(parse("routhTable(1/(s^3 + 2*s^2 + 3*s + 4), s)").asInstanceOf[_Routh].note(env).isEmpty)
  }
