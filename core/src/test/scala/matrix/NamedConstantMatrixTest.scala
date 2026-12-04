package it.grypho.scala.leonardo
package matrix

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec


/** F_0404 -- under `exact on` a named constant stays a symbol (F_0289), and a matrix holding one made
 *  every numeric node echo itself where `exact off` answers.  The numeric nodes now read such a cell as
 *  its `Double`; `lu` and `chol` factor it symbolically (Decision A1). */
class NamedConstantMatrixTest extends AnyFlatSpec:

  private val env = new Environment()

  private def exact(s: String): Either[_Expression, _Value] = Parser.parse(s, Some(30)).get.eval(env)
  private def inexact(s: String): Either[_Expression, _Value] = Parser.parse(s).get.eval(env)

  /** The numbers an answer holds, nested rows of matrices flattened, or `None` for a symbolic one. */
  private def numbers(r: Either[_Expression, _Value]): Option[Vector[Double]] = r.toExpression match
    case _Number(d)                                       => Some(Vector(d))
    case c: _Complex                                      => Some(Vector(c.re, c.im))
    case m: _MatrixValue                                  => Some(m.toVector)
    case m: _MatrixShaped if m.children.forall(c => numbers(Left(c)).isDefined) =>
      Some(m.children.toVector.flatMap(c => numbers(Left(c)).getOrElse(Vector.empty)))
    case _                                                => None

  private def agree(call: String): Unit =
    val (a, b) = (numbers(exact(call)), numbers(inexact(call)))
    assert(a.isDefined, s"$call under exact on: ${exact(call)}")
    assert(a.map(_.size) == b.map(_.size), call)
    a.zip(b).foreach((xs, ys) => xs.zip(ys).foreach((x, y) =>
      assert(math.abs(x - y) <= 1e-12 * math.max(1.0, math.abs(y)), s"$call: $x vs $y")))

  private val C = "[[pi, 1], [1, 2]]"

  "a numeric node of a matrix holding pi" should "answer under exact on as exact off does" in {
    for call <- Seq(s"qr($C)", s"eigen($C)", s"eig($C)", s"jordan($C)", s"svd($C)", s"pinv($C)",
                    s"rank($C)", s"cond($C)", s"expm($C)", s"norm($C)", s"orth($C)") do agree(call)
  }

  it should "reach every package's readers: statistics, probability, transforms, control, optimization" in {
    for call <- Seq("mean([[pi, 1, 2]])", "variance([[pi, 1, 2]])", "median([[pi, 1, 2]])",
                    "sort([[pi, 1, 2]])", "covariance([[pi, 1, 2]], [[1, 2, 4]])",
                    "regress([[1, 1], [1, 2], [1, pi]], [[1], [2], [3]])",
                    "bayes([[1/2, 1/2]], [[pi/4, 1/2]])", "dft([[pi, 1, 2, 3]])", "conv([[pi, 1]], [[1, 1]])",
                    "dlyap([[1/2, 0], [0, 1/pi]], [[1, 0], [0, 1]])",
                    "dlsim(stateSpace(1/2, 1, pi, 0), [[1, 1, 1]], 0)",
                    "qp([[2, 0], [0, 2]], [[-pi], [0]], 0, 0, -inf, inf)",
                    "lp([[-1], [-1]], [[1, 1]], pi, 0, inf)",
                    "ode([[0, 1], [-1, 0]] * y, y, t, 0, [[pi], [0]], 1)") do agree(call)
    assert(exact("controllable([[0, 1], [-pi, 0]], [[0], [1]])") == Right(_Bool(true)))
  }

  it should "stay unevaluated when a cell has a free name" in {
    for f <- Seq("qr", "eigen", "lu", "chol") do
      assert(exact(s"$f([[pi, k], [k, 2]])").left.exists(_.toString.startsWith(s"$f(")), f)
  }

  /** A matrix's cells read as numbers, `pi` included. */
  private def dense(e: _Expression): _MatrixValue = e match
    case m: _Matrix => _MatrixValue(m.rows, m.cols, m.elems.map {
      case _Number(d) => d
      case c          => doubleReading(c).collect { case _Number(d) => d }.getOrElse(fail(s"cell $c"))
    }.toArray)
    case other => fail(s"not a matrix: $other")

  private def close(a: _MatrixValue, b: _MatrixValue): Boolean =
    a.toVector.zip(b.toVector).forall((x, y) => math.abs(x - y) <= 1e-12 * math.max(1.0, math.abs(y)))

  private def factors(call: String): Vector[_Expression] = exact(call) match
    case Left(_Matrix(1, _, fs)) => fs
    case other                   => fail(s"$call: $other")

  "lu of a matrix holding pi" should "factor symbolically, pi kept, P·A = L·U (Decision A1)" in {
    val Vector(l, u, p) = factors(s"lu($C)"): @unchecked
    assert(u.children.headOption.contains(_Constant(ConstantKind.Pi, exact = true)), u)
    assert(u.children.exists(c => c.children.nonEmpty && containsConstant(c)), u)   // 2 − 1/pi
    val a = dense(Parser.parse(C, Some(30)).get.eval(env).toExpression)
    assert(close(dense(p).multiply(a), dense(l).multiply(dense(u))))
  }

  it should "pivot as the dense kernel does" in {
    val Vector(_, _, p) = factors("lu([[1, pi], [pi, 2]])"): @unchecked
    assert(dense(p).toVector == Vector(0.0, 1.0, 1.0, 0.0))
  }

  it should "factor a singular one, its last pivot reading zero" in {
    val Vector(_, u, _) = factors("lu([[pi, 2*pi], [1, 2]])"): @unchecked
    assert(math.abs(dense(u)(1, 1)) <= 1e-12)
  }

  "chol of a matrix holding pi" should "factor symbolically, L·Lᵀ = A" in {
    exact(s"chol($C)") match
      case Left(l: _Matrix) =>
        assert(containsConstant(l.elems.head), l)
        val a = dense(Parser.parse(C, Some(30)).get.eval(env).toExpression)
        assert(close(dense(l).multiply(dense(l).transpose), a))
      case other => fail(s"chol: $other")
  }

  it should "stay unevaluated for a matrix that is not positive definite, or not symmetric" in {
    for m <- Seq("[[1, pi], [pi, 1]]", "[[pi, 1], [2, 2]]") do
      assert(exact(s"chol($m)").left.exists(_.toString.startsWith("chol(")), m)
  }
