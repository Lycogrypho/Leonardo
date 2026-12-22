package it.grypho.scala.leonardo
package control

import core.*
import matrix._Matrix
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0492 -- `ss2tf(sys, s)`, the transfer function of a model row, and `tf2ss(G, s)`, its controllable canonical
 *  realisation; both exact for exact input, and each the other's inverse. */
class RealisationTest extends AnyFlatSpec:

  private val env = new Environment()

  private def parse(src: String, exact: Option[Int] = None): _Expression =
    val r = Parser.parse(src, exact)
    assert(r.successful, s"parse failed for \"$src\": $r")
    r.get

  private def allExact(e: _Expression): Boolean = e match
    case _: _Rational => true
    case _: _Number   => false
    case _            => e.children.forall(allExact)

  private def value(e: _Expression, name: String, x: Double): Double =
    e.eval(env.withBinding(name, _Number(x))) match
      case Right(_Number(d)) => d
      case other             => fail(s"$e at $name = $x: $other")

  /** `e` against the transfer function written as `reference`, at several real `s`. */
  private def agrees(e: _Expression, reference: String): Unit =
    val ref = parse(reference)
    for x <- Seq(0.5, 2.0, -0.3, 7.0) do
      val (a, b) = (value(e, "s", x), value(ref, "s", x))
      assert(math.abs(a - b) <= 1e-9 * math.max(1.0, math.abs(b)), s"$e against $reference at s = $x: $a, $b")

  private def evaluated(src: String, exact: Option[Int] = None): _Expression = parse(src, exact).eval(env).toExpression

  /** The cells of a model row's block `k` (0 = A … 3 = D) as numbers. */
  private def block(row: _Expression, k: Int): Vector[Vector[Double]] = row match
    case r: _Matrix if r.rows == 1 && r.cols == 4 => r.elems(k).eval(env) match
      case Right(m: _MatrixValue) => Vector.tabulate(m.rows, m.cols)((i, j) => m(i, j))
      case Right(_Number(d))      => Vector(Vector(d))
      case Left(m: _Matrix)       => Vector.tabulate(m.rows, m.cols)((i, j) => value(m.elems(i * m.cols + j), "s", 0))
      case other                  => fail(s"block $k: $other")
    case other => fail(s"not a model row: $other")

  private val plant = "stateSpace([[0, 1], [-2, -3]], [[0], [1]], [[1, 0]], [[0]])"

  "ss2tf" should "give the transfer function of a one-input, one-output model" in
  {
    agrees(evaluated(s"ss2tf($plant, s)"), "1/(s^2 + 3*s + 2)")
  }

  it should "be exact, in lowest terms from the highest power down, for an exact model" in
  {
    val g = evaluated(s"ss2tf($plant, s)", Some(30))
    assert(allExact(g), g)
    assert(g.toString == "(1 / (((s ^ 2) + (3 * s)) + 2))", g)
  }

  it should "cancel an uncontrollable mode exactly" in
  {
    // The second state is not driven: G = 1/(s + 1), not (s + 2)/((s + 1)(s + 2)).
    val src = "ss2tf(stateSpace([[-1, 0], [0, -2]], [[1], [0]], [[1, 1]], [[0]]), s)"
    for exact <- Seq(None, Some(30)) do
      val g = evaluated(src, exact)
      agrees(g, "1/(s + 1)")
      assert(!g.toString.contains("^"), g)
  }

  it should "add the direct term" in
  {
    agrees(evaluated("ss2tf(stateSpace([[0, 1], [-2, -3]], [[0], [1]], [[1, 0]], [[2]]), s)"), "1/(s^2 + 3*s + 2) + 2")
  }

  it should "answer a matrix of transfer functions for several inputs" in
  {
    evaluated("ss2tf(stateSpace([[0, 1], [-2, -3]], [[1, 0], [0, 1]], [[1, 0]], [[0, 0]]), s)") match
      case m: _Matrix =>
        assert(m.rows == 1 && m.cols == 2, m)
        agrees(m.elems(0), "(s + 3)/(s^2 + 3*s + 2)")
        agrees(m.elems(1), "1/(s^2 + 3*s + 2)")
      case other => fail(s"expected a 1×2 matrix: $other")
  }

  it should "decline, saying why, what is not a numeric model" in
  {
    for src <- Seq("ss2tf([[1, 2]], s)", "ss2tf(stateSpace([[a]], [[1]], [[1]], [[0]]), s)",
                   "ss2tf(stateSpace([[0, 1], [-2, -3]], [[0], [1], [1]], [[1, 0]], [[0]]), s)") do
      val n = parse(src).asInstanceOf[_Ss2tf]
      assert(n.eval(env) == Left(n), src)
      assert(n.declineReason(env).nonEmpty, src)
  }

  it should "decline past its work budget, saying so (F_0526)" in
  {
    // A dense 10-state model of decimal cells: its binary values cost about 6.6·10⁵ word products, 7 s uncharged.
    val n = 10
    def cell(i: Int, j: Int) = s"${(i * 7 + j * 3) % 19 - 9}/10"
    val a   = (0 until n).map(i => (0 until n).map(cell(i, _)).mkString("[", ", ", "]")).mkString("[", ", ", "]")
    val col = (0 until n).map(i => s"[${cell(i, 1)}]").mkString("[", ", ", "]")
    val row = (0 until n).map(cell(2, _)).mkString("[[", ", ", "]]")
    val node = parse(s"ss2tf(stateSpace($a, $col, $row, [[0]]), s)").asInstanceOf[_Ss2tf]
    assert(node.eval(env) == Left(node))
    assert(node.declineReason(env).exists(_.contains("MaxExactResolventWork")), node.declineReason(env))
  }

  "tf2ss" should "give the controllable canonical form" in
  {
    val row = evaluated("tf2ss((s + 3)/(s^2 + 3*s + 2), s)")
    assert(block(row, 0) == Vector(Vector(0.0, 1.0), Vector(-2.0, -3.0)), row)
    assert(block(row, 1) == Vector(Vector(0.0), Vector(1.0)), row)
    assert(block(row, 2) == Vector(Vector(3.0, 1.0)), row)
    assert(block(row, 3) == Vector(Vector(0.0)), row)
  }

  it should "take the direct term of a biproper G, and make the denominator monic" in
  {
    val biproper = evaluated("tf2ss((2*s^2 + 1)/(s^2 + 3*s + 2), s)")
    assert(block(biproper, 2) == Vector(Vector(-3.0, -6.0)) && block(biproper, 3) == Vector(Vector(2.0)), biproper)
    val scaled = evaluated("tf2ss(1/(2*s^2 + 4), s)")
    assert(block(scaled, 0) == Vector(Vector(0.0, 1.0), Vector(-2.0, 0.0)) && block(scaled, 2) == Vector(Vector(0.5, 0.0)), scaled)
  }

  it should "be exact for an exact G, and minimal after cancelling a common factor" in
  {
    val row = evaluated("tf2ss((s + 1)/((s + 1)*(s + 2)), s)", Some(30))
    assert(allExact(row), row)
    assert(block(row, 0) == Vector(Vector(-2.0)), row)
  }

  it should "invert ss2tf" in
  {
    for g <- Seq("(s^2 + 2*s + 3)/(s^3 + 4*s^2 + 5*s + 2)", "(3*s + 1)/(s^2 + 2*s + 5)", "(s^2 - 1)/(s^2 + s + 1)") do
      for exact <- Seq(None, Some(30)) do
        agrees(evaluated(s"ss2tf(tf2ss($g, s), s)", exact), g)
  }

  it should "decline, saying why, an improper, constant or non-rational G" in
  {
    for src <- Seq("tf2ss(s^2/(s + 1), s)", "tf2ss(3, s)", "tf2ss(exp(-s)/(s + 1), s)", "tf2ss(K/(s + 1), s)") do
      val n = parse(src).asInstanceOf[_Tf2ss]
      assert(n.eval(env) == Left(n), src)
      assert(n.declineReason(env).nonEmpty, src)
  }

  "the Scala functions" should "answer as the prompt does" in
  {
    val g = ss2tf(parse(plant), _Variable("s"))
    assert(g.isDefined, g)
    agrees(g.get, "1/(s^2 + 3*s + 2)")
    assert(tf2ss(parse("1/(s + 1)"), _Variable("s")).isDefined)
    assert(tf2ss(parse("s^2/(s + 1)"), _Variable("s")).isEmpty)
  }

  "both nodes" should "round-trip through toString" in
  {
    for src <- Seq(s"ss2tf($plant, s)", "tf2ss(1/(s + 1), s)") do
      val e = parse(src)
      assert(parse(e.toString) == e, src)
  }
