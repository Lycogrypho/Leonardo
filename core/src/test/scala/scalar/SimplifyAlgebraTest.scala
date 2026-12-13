package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec


/** F_0292 (LT L_0053): like terms, the Pythagorean pair and common factors. */
class SimplifyAlgebraTest extends AnyFlatSpec:

  private def p(s: String, exact: Boolean = false): _Expression =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get

  private val env = new Environment()

  private def valueAt(e: _Expression, bindings: (String, Double)*): Double =
    bindings.foldLeft(env)((en, b) => en.withBinding(b._1, _Number(b._2))) match
      case en => e.eval(en) match
        case Right(_Number(d)) => d
        case other             => fail(s"$e: $other")

  "like terms" should "collect, whatever the order of their factors (F_0292)" in {
    assert(valueAt(simplifyAlgebraic(p("2*sin(x)*cos(x) - 2*cos(x)*sin(x)"))) == 0.0)
    assert(simplifyAlgebraic(p("x*y + 3*y*x")).toString.count(_ == '+') == 0)
  }

  "the Pythagorean pair" should "read as 1" in {
    assert(valueAt(simplifyAlgebraic(p("cos(t)^2 + sin(t)^2"))) == 1.0)
    assert(simplifyAlgebraic(p("cos(t)*r*cos(t) + r*sin(t)*sin(t)")) == _Variable("r"))
  }

  "a common factor" should "cancel across a quotient" in {
    val q = simplifyAlgebraic(p("((x + h)^2 - x^2)/h"))
    assert(!q.toString.contains("/"), s"$q")
    assert(math.abs(valueAt(q, "x" -> 2, "h" -> 0.5) - 4.5) < 1e-12)
    assert(simplifyAlgebraic(p("(x*y)/x")) == _Variable("y"))
  }

  "a number times a quotient by a number" should "fold into one coefficient, in the input's tier (F_0412)" in {
    simplifyAlgebraic(p("1/2*(u/(5/2))", exact = true)) match
      case Product(c: _Rational, _Variable("u")) => assert(c.toString == "1/5")
      case other                                => fail(s"$other")
    simplifyAlgebraic(p("0.5*(u/2.5)")) match
      case Product(_Number(c), _Variable("u")) => assert(math.abs(c - 0.2) < 1e-15)
      case other                              => fail(s"$other")
    assert(simplifyAlgebraic(p("(3*u)/6")) == Product(_Number(0.5), _Variable("u")))
    assert(simplifyAlgebraic(p("-(2*u)")).toString == "(-2.0 * u)")
    // a lone number is nothing combined, and a zero divisor is never folded into a product
    Seq("x/2", "2*x", "2*x/0").foreach { s =>
      val e = p(s)
      assert(simplifyAlgebraic(e) eq e, s)
    }
  }

  "an expression with nothing to combine" should "keep its form" in {
    val e = p("x*y + z")
    assert(simplifyAlgebraic(e) eq e)
  }

  "derive" should "answer in collected form" in {
    assert(p("derive(sin(x)^2 + cos(x)^2, x)").eval(env) == Right(_Number(0)))
    val d = p("derive(x^x, x)").eval(env).toExpression
    assert(!d.toString.contains("(x / x)"), s"$d")
    assert(math.abs(valueAt(d, "x" -> 2) - 4 * (math.log(2) + 1)) < 1e-12)
  }

  "an exact sum" should "collect exactly" in {
    val e = simplifyAlgebraic(p("x/3 + x/6", exact = true))
    assert(e.eval(env.withBinding("x", _Rational(2))) == Right(_Rational(1)))
  }

  // The pass meets an exponent already folded to one exact value: `==`, `derive` and `integral` simplify first.
  private def tidied(s: String, exact: Boolean): _Expression = simplifyAlgebraic(simplifyFully(p(s, exact)))

  private def mentions(e: _Expression, name: String): Boolean = e match
    case _Variable(`name`) => true
    case other             => other.children.exists(mentions(_, name))

  "an exact exponent" should "be compared, merged and cancelled by its exact value, never its Double (F_0457)" in {
    val exactEnv = new Environment(workingPrecision = 30, exactMode = true)
    // 2 + 2/10^20 reads 2.0: x^2 and x^(2 + 2/10^20) are different powers, and `==` must not call them equal
    assert(!isZeroLiteral(tidied("x^2 - x^(2 + 2/10^20)", exact = true)))
    assert(p("x^2 == x^(2 + 2/10^20)", exact = true).eval(exactEnv) != Right(_Bool(true)))
    // ... nor `expand` read that power as x^2: the identity check expands the difference
    expand(simplifyFully(p("x^(2 + 2/10^20)", exact = true))) match
      case Power(_Variable("x"), k) => assert(!wholeExponent(k), s"$k")
      case other                    => fail(s"$other")
    // 1 + 1/10^20 reads 1.0, whole: (x^2)^k is real at x = -1 where x^(2k) is not, so the two never merge
    assert(!isZeroLiteral(tidied("(x^2)^(1 + 1/10^20) - x^(2 + 2/10^20)", exact = true)))
    // 10^17 + 1/2 reads 1e17, whole: (x^2)^(n + 1/2) is |x|^(2n + 1), not x^(2n + 1)
    assert(!isZeroLiteral(tidied("(x^2)^(10^17 + 1/2) - x^(2*10^17 + 1)", exact = true)))
    // the cancelled power is the exact minimum: x^(1/3) less its Double left x^1.85E-17 in each term
    Seq(true, false).foreach { exact =>
      val q = tidied("(x^(1/3)*y + x^(1/3))/x^(1/3)", exact)
      assert(!mentions(q, "x"), s"exact = $exact: $q")
      assert(valueAt(q, "y" -> 2) == 3.0, s"exact = $exact: $q")
    }
    // F_0435's pair needs a whole exponent: an exact one a hair above 2 is not
    assert(!isOneLiteral(tidied("cos(t)^(2 + 1/10^20) + sin(t)^2", exact = true)))
    assert(math.abs(valueAt(tidied("sin(t)^3 + cos(t)^2*sin(t)", exact = true), "t" -> 0.7) - math.sin(0.7)) < 1e-15)
  }

  "a power of a power" should "be one power only for a whole exponent (F_0456, F_0457)" in {
    // a whole exponent, exact or Double, still merges (F_0456): the merged power meets x^6 and cancels
    Seq(true, false).foreach { exact =>
      val s = simplifyAlgebraic(p("(x^2)^3 - x^6", exact))
      assert(isZeroLiteral(s), s"exact = $exact: $s")
    }
    assert(math.abs(valueAt(simplifyAlgebraic(p("(x^2)^1.5 + x")), "x" -> -1) - 0.0) < 1e-15)
    // Leonardo_Training's lessons CA 01B and CA 04B: (x^2)^(1/2) stays |x|, or the limit flips its sign
    p("limit((x + 1)/(x^2)^(1/2), x, -inf)").eval(env) match
      case Right(_Number(d)) => assert(math.abs(d + 1) < 1e-12, s"$d")
      case other             => fail(s"$other")
    assert(math.abs(valueAt(simplifyAlgebraic(p("(x^2)^1 + x")), "x" -> -3) - 6.0) < 1e-15)
  }
