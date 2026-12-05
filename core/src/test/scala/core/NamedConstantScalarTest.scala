package it.grypho.scala.leonardo
package core

import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec


/** F_0408 -- under `exact on` a named constant stays a symbol (F_0289), and a SCALAR parameter holding one made
 *  many functions echo themselves where `exact off` answers.  Decision 1: each family's reader reads the constant
 *  (`numberOf`, the distribution nodes, the order functions, `MatScale`'s factor); the order functions select the
 *  symbol itself. */
class NamedConstantScalarTest extends AnyFlatSpec:

  private val env = new Environment()

  private def exact(s: String): Either[_Expression, _Value] = Parser.parse(s, Some(30)).get.eval(env)
  private def inexact(s: String): Either[_Expression, _Value] = Parser.parse(s).get.eval(env)

  private def numbers(r: Either[_Expression, _Value]): Option[Vector[Double]] = r.toExpression match
    case _Number(d)       => Some(Vector(d))
    case m: _MatrixValue  => Some(m.toVector)
    case m: _MatrixShaped if m.children.forall(c => numbers(Left(c)).isDefined) =>
      Some(m.children.toVector.flatMap(c => numbers(Left(c)).getOrElse(Vector.empty)))
    case c                => doubleReading(c).collect { case _Number(d) => Vector(d) }

  private def agree(call: String): Unit =
    val (a, b) = (numbers(exact(call)), numbers(inexact(call)))
    assert(a.isDefined, call + " under exact on: " + exact(call))
    assert(a.map(_.size) == b.map(_.size), call)
    a.zip(b).foreach((xs, ys) => xs.zip(ys).foreach((x, y) =>
      assert(math.abs(x - y) <= 1e-12 * math.max(1.0, math.abs(y)), call + ": " + x + " vs " + y)))

  "a distribution's parameter or query argument holding pi" should "answer under exact on as exact off does" in {
    for call <- Seq("cdf(normal(0, 1), pi)", "pdf(normal(0, 1), pi/2)", "mean(normal(pi, 1))",
                    "variance(normal(0, pi))", "prob(uniform(0, 2*pi), 1, pi)", "quantile(normal(pi, 1), 1/2)",
                    "draw(normal(0, pi), 2, 1)") do agree(call)
  }

  "a scalar read by numberOf" should "take pi as exact off does" in {
    for call <- Seq("ttest([[1, 2, 4]], pi)", "bincounts([[1, 2, 3]], 0, pi, 3)") do agree(call)
  }

  "the order functions" should "select the constant itself, comparing readings" in {
    assert(exact("maximum(pi, 2)").toExpression.toString == "pi")
    assert(exact("minimum(pi, 2)") == Right(_Rational(2)))
    assert(exact("max([[pi, 1, 2]])").toExpression.toString == "pi")
    assert(exact("min([[pi, 1, 4]])") == Right(_Rational(1)))
    assert(exact("max(pi)").toExpression.toString == "pi")
    assert(exact("clamp(pi, 0, 3)") == Right(_Rational(3)))
    assert(exact("clamp(pi/4, 0, 1)").toExpression.toString == exact("pi/4").toExpression.toString)
    assert(exact("maximum(e, pi)").toExpression.toString == "pi")
    assert(exact("maximum(pi, pi)").toExpression.toString == "pi")
    for call <- Seq("maximum([[1, 4]], pi)", "clamp([[0], [5]], 1, pi)", "softplus(pi, 1)") do agree(call)
  }

  it should "still wait on a free name" in {
    assert(exact("maximum(pi, k)").left.exists(_.toString.startsWith("maximum(")))
  }

  "a matrix scaled by pi" should "answer under exact on, keeping the symbol in its cells" in {
    for call <- Seq("eye(2) * pi", "pi * [[1, 2]]", "[[1, 2]] * (pi/2)") do agree(call)
    assert(exact("eye(2) * pi").toExpression.toString.contains("pi"))
  }
