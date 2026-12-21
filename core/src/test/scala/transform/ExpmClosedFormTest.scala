package it.grypho.scala.leonardo
package transform

import core.*
import matrix._Matrix
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0492 -- `expm(A*t)` in closed form: each cell the inverse Laplace transform of `(sI − A)⁻¹`, exact for an
 *  exact `A`, checked against the numeric `expm` at several times. */
class ExpmClosedFormTest extends AnyFlatSpec:

  private val env = new Environment()

  private def parse(src: String, exact: Option[Int] = None): _Expression =
    val r = Parser.parse(src, exact)
    assert(r.successful, s"parse failed for \"$src\": $r")
    r.get

  /** Every leaf an exact rational or a variable: no `Double` anywhere. */
  private def allExact(e: _Expression): Boolean = e match
    case _: _Rational => true
    case _: _Number   => false
    case _            => e.children.forall(allExact)

  private def closedForm(src: String, exact: Option[Int] = None): _Matrix =
    val node = parse(src, exact)
    node.eval(env) match
      case Left(m: _Matrix) => m
      case other            => fail(s"$src: expected a closed-form matrix, got $other (${node.asInstanceOf[_Expm].declineReason(env)})")

  /** The closed form at `t = x` against the numeric `expm` of `A·x`. */
  private def agrees(a: String, closed: _Matrix, times: Seq[Double] = Seq(0.0, 0.3, 1.7, 4.0)): Unit =
    for x <- times do
      val reference = parse(s"expm($a*$x)").eval(env) match
        case Right(m: _MatrixValue) => m
        case other                  => fail(s"numeric expm of $a at $x: $other")
      val bound = env.withBinding("t", _Number(x))
      for i <- 0 until closed.rows; j <- 0 until closed.cols do
        val got = closed.elems(i * closed.cols + j).eval(bound) match
          case Right(_Number(d)) => d
          case other             => fail(s"cell ($i, $j) at t = $x: $other")
        val want = reference(i, j)
        assert(math.abs(got - want) <= 1e-9 * math.max(1.0, math.abs(want)), s"$a, cell ($i, $j) at t = $x: $got against $want")

  "expm(A*t)" should "answer the closed form for distinct real eigenvalues" in
  {
    val m = closedForm("expm([[0, 1], [-2, -3]]*t)")
    assert(m.rows == 2 && m.cols == 2)
    agrees("[[0, 1], [-2, -3]]", m)
  }

  it should "keep a zero cell of a diagonal A as zero, with no spurious pole" in
  {
    val m = closedForm("expm([[-1, 0], [0, -2]]*t)")
    agrees("[[-1, 0], [0, -2]]", m)
    assert(m.elems(1).eval(env) match { case Right(_Number(z)) => z == 0.0; case _ => false }, m)
    // exp(-t) alone in the first cell: the common (s + 2) of adj/det cancelled.
    assert(!m.elems(0).toString.contains("2"), m.elems(0))
  }

  it should "write a complex pair with cos and sin" in
  {
    val m = closedForm("expm([[0, 1], [-5, -2]]*t)")
    agrees("[[0, 1], [-5, -2]]", m)
    assert(m.elems.exists(c => c.toString.contains("cos") || c.toString.contains("sin")), m)
  }

  it should "give the polynomial factors of a Jordan block" in
  {
    val a = "[[-1, 1, 0], [0, -1, 1], [0, 0, -1]]"
    val m = closedForm(s"expm($a*t)")
    agrees(a, m)
  }

  it should "be exact for an exact A" in
  {
    for a <- Seq("[[0, 1], [-2, -3]]", "[[0, 1], [-5, -2]]", "[[-1, 0], [0, -2]]") do
      val m = closedForm(s"expm($a*t)", Some(30))
      assert(m.elems.forall(allExact), s"$a: $m")
      agrees(a, m)
  }

  it should "read t*A, a scalar factor, and a bound A" in
  {
    agrees("[[0, 1], [-2, -3]]", closedForm("expm(t*[[0, 1], [-2, -3]])"))
    agrees("[[0, 2], [-4, -6]]", closedForm("expm(2*([[0, 1], [-2, -3]]*t))"))
    val a     = _MatrixValue(2, 2, Array(0.0, 1.0, -2.0, -3.0))
    val bound = env.withBinding("A", a)
    parse("expm(A*t)").eval(bound) match
      case Left(m: _Matrix) => agrees("[[0, 1], [-2, -3]]", m)
      case other            => fail(s"bound A: $other")
  }

  it should "read a literal whose cells are each a multiple of t" in
  {
    agrees("[[0, 1], [-2, -3]]", closedForm("expm([[0, t], [-2*t, -3*t]])"))
  }

  it should "still answer a numeric operand numerically" in
  {
    assert(parse("expm([[0, 1], [0, 0]])").eval(env).isInstanceOf[Right[?, ?]])
  }

  it should "decline, saying why, an operand that is not A*t" in
  {
    for src <- Seq("expm([[t, 0], [0, 1]]*t)", "expm([[a, 0], [0, 1]]*t)", "expm([[1, 0], [0, 1]] + [[0, t], [0, 0]])") do
      val n = parse(src)
      n.eval(env) match
        case Left(e: _Expm) => assert(n.asInstanceOf[_Expm].declineReason(env).nonEmpty, src)
        case other          => fail(s"$src should stay unevaluated: $other")
  }

  it should "decline past the symbolic order cap" in
  {
    val n   = 7
    val a   = (0 until n).map(i => (0 until n).map(j => if i == j then "-1" else if j == i + 1 then "1" else "0").mkString("[", ", ", "]")).mkString("[", ", ", "]")
    val src = s"expm($a*t)"
    val e   = parse(src).asInstanceOf[_Expm]
    assert(e.eval(env).isLeft && e.eval(env).left.toOption.exists(_.isInstanceOf[_Expm]), src)
    assert(e.declineReason(env).exists(_.contains("6")), e.declineReason(env))
  }

  it should "round-trip through toString" in
  {
    val e = parse("expm([[0, 1], [-2, -3]]*t)")
    assert(parse(e.toString) == e)
  }

  "expmAt" should "answer the closed form in Scala" in
  {
    val a = parse("[[0, 1], [-2, -3]]")
    expmAt(a, _Variable("t")) match
      case Some(m: _Matrix) => agrees("[[0, 1], [-2, -3]]", m)
      case other            => fail(s"expmAt: $other")
    assert(expmAt(parse("[[a, 0], [0, 1]]"), _Variable("t")).isEmpty)
  }
