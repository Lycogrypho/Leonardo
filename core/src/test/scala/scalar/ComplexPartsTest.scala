package it.grypho.scala.leonardo
package scalar

import org.scalatest.flatspec.AnyFlatSpec

import core.*
import matrix._Matrix
import parser.Parser

/** F_0501 -- the real part, the imaginary part, the argument and the conjugate at the prompt.
 *
 *  Before them `re(-1 + 2*i)` parsed as a product with a free variable `re`, and only `abs` could
 *  read a complex value.  Each node keeps the tier of a real argument: `re` and `conj` of an exact
 *  value are that value, `im` of it is an exact `0`, and `arg` of a negative one is the named `pi`.
 */
class ComplexPartsTest extends AnyFlatSpec:

  private def evalOf(src: String, exact: Option[Int] = None): Either[_Expression, _Value] =
    val p = Parser.parse(src, exact)
    assert(p.successful, s"'$src' must parse: $p")
    p.get.eval(new Environment(5, Map.empty))

  private def parts(r: Either[_Expression, _Value]): (Double, Double) = r match
    case Right(v) => _Complex.parts(v).getOrElse(fail(s"not a number: $v"))
    case other    => fail(s"expected a number, got $other")

  /** The real cells of a matrix answer, dense or symbolic. */
  private def cells(r: Either[_Expression, _Value]): Vector[Double] = r match
    case Right(m: _MatrixValue) => m.toVector
    case Left(m: _Matrix)       => m.elems.map {
      case _Number(d) => d
      case other      => fail(s"not a real cell: $other")
    }
    case other                  => fail(s"expected a matrix, got $other")

  private def close(a: Double, b: Double) = math.abs(a - b) <= 1e-12 * math.max(1.0, math.abs(b))

  "re and im" should "split a complex value into its parts" in
  {
    assert(evalOf("re(-1 + 2i)") == Right(_Number(-1.0)))
    assert(evalOf("im(-1 + 2i)") == Right(_Number(2.0)))
  }

  they should "read a real as itself and zero" in
  {
    assert(evalOf("re(-3)") == Right(_Number(-3.0)))
    assert(evalOf("im(-3)") == Right(_Number(0.0)))
  }

  "conj" should "negate the imaginary part, and leave a real alone" in
  {
    assert(parts(evalOf("conj(-1 + 2i)")) == (-1.0, -2.0))
    assert(evalOf("conj(2.5)") == Right(_Number(2.5)))
  }

  "arg" should "be the angle in (-pi, pi]" in
  {
    val (a, _) = parts(evalOf("arg(-1 + 2i)"))
    assert(close(a, math.atan2(2, -1)), a)
    assert(close(parts(evalOf("arg(-1 - 2i)"))._1, math.atan2(-2, -1)))
    assert(evalOf("arg(3)") == Right(_Number(0.0)))
    assert(close(parts(evalOf("arg(-3)"))._1, math.Pi), "a negative real is on the branch cut's upper side")
  }

  it should "leave arg(0) unevaluated: the angle of zero is undefined" in
  {
    val r = evalOf("arg(0)")
    assert(r.isLeft, r)
    assert(r.left.toOption.exists(_.isInstanceOf[Arg]), r)
    assert(Arg(_Number(0)).declined(new Environment()).isDefined)
    assert(Arg(_Number(1)).declined(new Environment()).isEmpty)
  }

  "the four functions" should "keep an exact argument exact" in
  {
    evalOf("re(-1/3)", exact = Some(30)) match
      case Right(r: _Rational) => assert(r.exact == "-1/3", r.exact)
      case other               => fail(s"re lost the exact tier: $other")
    evalOf("conj(2/5)", exact = Some(30)) match
      case Right(r: _Rational) => assert(r.exact == "2/5", r.exact)
      case other               => fail(s"conj lost the exact tier: $other")
    evalOf("im(-1/3)", exact = Some(30)) match
      case Right(r: _Rational) => assert(r.isZero, r)
      case other               => fail(s"im lost the exact tier: $other")
    evalOf("arg(1/3)", exact = Some(30)) match
      case Right(r: _Rational) => assert(r.isZero, r)
      case other               => fail(s"arg lost the exact tier: $other")
    assert(evalOf("arg(-1/3)", exact = Some(30)) == Left(_Constant(ConstantKind.Pi, exact = true)),
           "the argument of an exact negative is the named pi, not its reading")
  }

  they should "keep a surd exact" in
  {
    val surd = evalOf("1 - √2", exact = Some(30))
    assert(evalOf("re(1 - √2)", exact = Some(30)) == surd)
    assert(evalOf("conj(1 - √2)", exact = Some(30)) == surd)
    evalOf("im(1 - √2)", exact = Some(30)) match
      case Right(r: _Rational) => assert(r.isZero, r)
      case other               => fail(s"im of a surd: $other")
    assert(evalOf("arg(1 - √2)", exact = Some(30)) == Left(_Constant(ConstantKind.Pi, exact = true)))
  }

  they should "map over a matrix element by element" in
  {
    assert(cells(evalOf("re([[1, -2]])")) == Vector(1.0, -2.0))
    assert(cells(evalOf("im([[1, -2]])")) == Vector(0.0, 0.0))
    assert(cells(evalOf("re([[1 + 2i, -3 - 4i]])")) == Vector(1.0, -3.0))
    assert(cells(evalOf("im([[1 + 2i, -3 - 4i]])")) == Vector(2.0, -4.0))
  }

  they should "stay as written on a free variable, and round-trip" in
  {
    for src <- Seq("re(x)", "im(x)", "arg(x)", "conj(x)") do
      val e = Parser.parse(src)
      assert(e.successful && e.get.toString == src, s"$src -> $e")
      assert(e.get.eval(new Environment()) == Left(e.get), src)
      assert(Parser.parse(e.get.toString).get == e.get, "the round-trip invariant")
  }

  they should "be reserved words, so re(x) is never again a silent product" in
  {
    for w <- Seq("re", "im", "arg", "conj") do assert(Parser.ReservedWords.contains(w), w)
    assert(Parser.parse("re(x)").get == Re(_Variable("x")))
    // A name merely starting with one stays free.
    assert(Parser.parse("rex").get == _Variable("rex"))
  }
