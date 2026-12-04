package it.grypho.scala.leonardo
package matrix

import core.*
import scalar.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec


/** Issue 4.8: a square dense matrix raised to an integer power via the `^` operator
 *  and `pow(M, n)`. A^n by binary exponentiation, A^0 = I, A^-n = (A⁻¹)^n; non-square
 *  bases and non-integer exponents stay symbolic.
 */
class MatrixPowerTest extends AnyFlatSpec:

  val env = new Environment()

  def parse(input: String): _Expression =
    val result = Parser.parse(input)
    assert(result.successful, s"parse failed for \"$input\": $result")
    result.get

  def dense(rows: Int, cols: Int, elems: Double*): _MatrixValue =
    _MatrixValue(rows, cols, elems.toArray)

  def evalMatrix(e: _Expression): _MatrixValue =
    e.eval(env) match
      case Right(m: _MatrixValue) => m
      case other                  => fail(s"expected a dense matrix value but got: $other")

  // --- direct node evaluation ---

  "A^2" should "equal A·A" in
  {
    val a = dense(2, 2, 1, 2, 3, 4)
    assert(evalMatrix(Power(a, _Number(2))) == a.multiply(a))
  }

  "A^3" should "equal A·A·A" in
  {
    val a = dense(2, 2, 1, 2, 3, 4)
    assert(evalMatrix(Power(a, _Number(3))) == a.multiply(a).multiply(a))
  }

  "A^1" should "equal A" in
  {
    val a = dense(2, 2, 1, 2, 3, 4)
    assert(evalMatrix(Power(a, _Number(1))) == a)
  }

  "A^0" should "equal the identity matrix" in
  {
    val a = dense(2, 2, 1, 2, 3, 4)
    assert(evalMatrix(Power(a, _Number(0))) == _MatrixValue.identity(2))
  }

  "A^-1" should "equal inv(A)" in
  {
    val a   = dense(2, 2, 1, 2, 3, 4)
    val inv = a.inverse match
      case Some(m) => m
      case None    => fail("expected an invertible matrix")
    assert(evalMatrix(Power(a, _Number(-1))) == inv)
  }

  "A^-2" should "equal (A⁻¹)²" in
  {
    val a   = dense(2, 2, 1, 2, 3, 4)
    val inv = a.inverse match
      case Some(m) => m
      case None    => fail("expected an invertible matrix")
    assert(evalMatrix(Power(a, _Number(-2))) == inv.multiply(inv))
  }

  // --- degenerate / symbolic cases ---

  "a non-square matrix power" should "stay symbolic" in
  {
    val a = dense(2, 3, 1, 2, 3, 4, 5, 6)
    Power(a, _Number(2)).eval(env) match
      case Left(_)  => succeed
      case Right(v) => fail(s"expected a symbolic result but got: $v")
  }

  "a non-integer matrix power" should "stay symbolic" in
  {
    val a = dense(2, 2, 1, 2, 3, 4)
    Power(a, _Number(0.5)).eval(env) match
      case Left(_)  => succeed
      case Right(v) => fail(s"expected a symbolic result but got: $v")
  }

  "a negative power of a singular matrix" should "stay symbolic" in
  {
    // [[1, 2], [2, 4]] is singular (det = 0), so it has no inverse.
    val a = dense(2, 2, 1, 2, 2, 4)
    Power(a, _Number(-1)).eval(env) match
      case Left(_)  => succeed
      case Right(v) => fail(s"expected a symbolic result but got: $v")
  }

  // --- parser dispatch: M^2 and pow(M, 2) build Power over the matrix ---

  "the parsed expression [[1,2],[3,4]]^2" should "reduce to A·A" in
  {
    val a = dense(2, 2, 1, 2, 3, 4)
    assert(evalMatrix(parse("[[1, 2], [3, 4]]^2")) == a.multiply(a))
  }

  "pow([[1,2],[3,4]], 3)" should "reduce to A·A·A" in
  {
    val a = dense(2, 2, 1, 2, 3, 4)
    assert(evalMatrix(parse("pow([[1, 2], [3, 4]], 3)")) == a.multiply(a).multiply(a))
  }

  // --- F_0409: a symbolic matrix to a whole power ---

  /** A symbolic power's value at `x`: the symbolic result evaluated with `x` bound. */
  def at(e: _Expression, x: Double): _MatrixValue =
    e.eval(env.withBinding("x", _Number(x))) match
      case Right(m: _MatrixValue) => m
      case other                  => fail(s"expected a dense matrix at x = $x but got: $other")

  /** The symbolic result of evaluating `e` with `x` free, required to be a matrix literal. */
  def symbolic(e: _Expression, in: Environment = env): _Matrix =
    e.eval(in) match
      case Left(m: _Matrix) => m
      case other            => fail(s"expected a symbolic matrix but got: $other")

  "[[x, 1], [1, 2]]^3" should "equal the threefold product at every x" in
  {
    val power   = symbolic(parse("[[x, 1], [1, 2]]^3"))
    val product = parse("[[x, 1], [1, 2]] * [[x, 1], [1, 2]] * [[x, 1], [1, 2]]")
    for x <- Seq(-2.0, 0.0, 0.7, 1.3, 5.0) do
      val (p, q) = (at(power, x).toVector, at(product, x).toVector)
      assert(p.zip(q).forall((a, b) => math.abs(a - b) <= 1e-12 * math.max(1.0, math.abs(b))), s"x = $x: $p vs $q")
  }

  it should "have expanded polynomial cells, not a nest of products" in
  {
    val m = symbolic(parse("[[x, 1], [1, 2]]^2"))
    // x^2 + 1, x + 2, x + 2, 5: each cell a polynomial in x of the right degree.
    assert(m.elems.map(c => collect(c, _Variable("x")).map(_.size)) ==
      Vector(Some(3), Some(2), Some(2), Some(1)), m.toString)
  }

  "[[x, 1], [1, 2]]^0" should "be the identity" in
  {
    assert(evalMatrix(parse("[[x, 1], [1, 2]]^0")) == _MatrixValue.identity(2))
  }

  "[[pi, 1], [1, 2]]^2 under exact on" should "keep pi and agree with the reading" in
  {
    val exactEnv = env.withExactMode(true)
    val parsed   = Parser.parse("[[pi, 1], [1, 2]]^2", Some(30))
    assert(parsed.successful, parsed.toString)
    val m = symbolic(parsed.get, exactEnv)
    assert(m.elems(0).toString.contains("pi"), m.toString)
    assert(m.elems(3) == _Rational(5), m.toString)
    evalNumeric(m.elems(0), exactEnv) match
      case Right(_Number(d)) => assert(math.abs(d - (math.Pi * math.Pi + 1)) < 1e-12)
      case other            => fail(s"no reading of ${m.elems(0)}: $other")
  }

  it should "decline a 6x6 matrix of distinct names to the 20th, at expand's budget" in
  {
    val names = (1 to 36).map(i => s"a$i").grouped(6).map(_.mkString("[", ", ", "]")).mkString("[", ", ", "]")
    val start = System.nanoTime
    parse(s"$names^20").eval(env) match
      case Left(_: Power) => succeed
      case other          => fail(s"expected the power unevaluated but got: ${other.toString.take(200)}")
    info(f"declined in ${(System.nanoTime - start) / 1e9}%.2f s")
  }

  "a symbolic matrix power" should "stay unevaluated when negative, fractional, past the expansion's power cap or non-square" in
  {
    for input <- Seq("[[x, 1], [1, 2]]^(-1)", "[[x, 1], [1, 2]]^0.5", "[[x, 1], [1, 2]]^21", "[[x, 1, 2], [1, 2, 3]]^2") do
      parse(input).eval(env) match
        case Left(_: Power) => succeed
        case other          => fail(s"$input: expected the power unevaluated but got: $other")
  }
