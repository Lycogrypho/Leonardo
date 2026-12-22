package it.grypho.scala.leonardo
package control

import core.*
import parser.Parser
import matrix._Matrix
import org.scalatest.flatspec.AnyFlatSpec

/** F_0502 (Leonardo_Training/L_0139) -- under `exact on`, `tfpoles`, `tfzeros` and `damp` answer exact roots
 *  when every root has an exact form: rationals with their multiplicity, a quadratic's surds, and a Gaussian
 *  conjugate pair.  Otherwise the `Double` roots stand, as they do under `exact off`. */
class ExactPolesTest extends AnyFlatSpec:

  private val exactEnv = new Environment(exactMode = true)

  private def eval(s: String, exact: Boolean = true): Either[_Expression, _Value] =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(if exact then exactEnv else new Environment())

  private def q(n: Int, d: Int = 1): _Rational = _Rational.of(BigInt(n), BigInt(d)).get

  /** The cells of a one-row answer. */
  private def row(s: String, exact: Boolean = true): Vector[_Expression] = eval(s, exact) match
    case Left(m: _Matrix) if m.rows == 1 => m.elems
    case other                           => fail(s"$s: $other")

  "tfpoles" should "answer a complex pair as exact Gaussian rationals" in {
    assert(row("tfpoles(1/(s^2 + 2*s + 5), s)") ==
      Vector(_ExactComplex.of(q(-1), q(-2)), _ExactComplex.of(q(-1), q(2))))
  }

  it should "answer rational poles exactly, each with its multiplicity" in {
    assert(row("tfpoles(1/((s + 1/2)*(s + 3)^2), s)") == Vector(q(-3), q(-3), q(-1, 2)))
  }

  it should "answer a quadratic's irrational poles as surds" in {
    val ps = row("tfpoles(1/(s^2 + 2*s - 1), s)")
    assert(ps.forall(_.isInstanceOf[_Surd]), ps)
    val ds = ps.collect { case s: _Surd => s.toDouble }
    assert(math.abs(ds(0) - (-1 - math.sqrt(2))) < 1e-12 && math.abs(ds(1) - (-1 + math.sqrt(2))) < 1e-12)
  }

  it should "cancel a common factor before reading the poles" in {
    assert(row("tfpoles((s + 1)/((s + 1)*(s^2 + 2*s + 5)), s)").size == 2)
  }

  it should "keep the decimal roots when one has no exact form" in {
    // a cubic with no rational root, and a pair whose imaginary part is a surd
    for g <- Seq("1/(s^3 + s + 1)", "1/(s^2 + 2*s + 3)") do
      val ps = row(s"tfpoles($g, s)")
      assert(ps.forall(p => p.isInstanceOf[_Number] || p.isInstanceOf[_Complex]), s"$g: $ps")
  }

  "tfzeros" should "read the numerator the same way" in {
    assert(row("tfzeros((s^2 + 4)/(s + 1), s)") ==
      Vector(_ExactComplex.of(q(0), q(-2)), _ExactComplex.of(q(0), q(2))))
  }

  "damp" should "keep the ratio and the frequency in the exact tier" in {
    eval("damp(1/(s^2 + 2*s + 5), s)") match
      case Left(m: _Matrix) if m.rows == 2 && m.cols == 3 =>
        m.elems(1) match
          case z: _Surd => assert(math.abs(z.toDouble - 1 / math.sqrt(5)) < 1e-12)
          case other    => fail(s"ratio $other")
        m.elems(2) match
          case w: _Surd => assert(math.abs(w.toDouble - math.sqrt(5)) < 1e-12)
          case other    => fail(s"frequency $other")
      case other => fail(s"damp: $other")
  }

  "exact off" should "keep the decimal poles" in {
    val ps = row("tfpoles(1/(s^2 + 2*s + 5), s)", exact = false)
    assert(ps.forall(_.isInstanceOf[_Complex]), ps)
  }
