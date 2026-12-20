package it.grypho.scala.leonardo
package core

import org.scalatest.flatspec.AnyFlatSpec

/** F_0470 (Leonardo_Training/L_0124): a non-zero `Double` that rounds to zero at the display precision shows
 *  in significant digits, the rule an exact value has had since 4.N; `toString`, a format, is unchanged. */
class SmallDoubleDisplayTest extends AnyFlatSpec:

  "a small Double" should "display in significant digits rather than as 0.0" in {
    assert(_Number(1e-8).display(5) == "1.0E-8")
    assert(_Number(-1e-8).display(5) == "-1.0E-8")
    assert(_Number(1e-17).display(15) == "1.0E-17")
    assert(_Number(0.1 + 0.2 - 0.3).display(15) == "5.55111512312578E-17")
    assert(_Number(1.6534391534391535e-7).display(5) == "1.6534E-7")
  }

  it should "leave a true zero, a value that survives rounding and toString as they were" in {
    assert(_Number(0.0).display(5) == "0.0")
    assert(_Number(1.23456789).display(5) == "1.23457")
    assert(_Number(1e-8).display(10) == "1.0E-8")
    assert(_Number(1e-8).toString == "0.0")
  }

  it should "show a small complex value, but not a part negligible beside the other" in {
    assert(complex(1e-9, 2e-10).display(5) == "(1.0E-9 + 2.0E-10i)")
    assert(complex(0.0, -3e-12).display(5) == "-3.0E-12i")
    assert(complex(-1.0, 1.2246467991473532e-16).display(5) == "-1.0")
    assert(complex(1e-9, 1.0).display(5) == "i")
    assert(complex(1e-9, 2e-10).toString == "0.0")
  }

  it should "drop a negligible part of a value that rounds to zero too" in {
    // F_0508: 1e-10*exp(i*pi) at precision 5, its noise relative to the value as in exp(i*pi)
    assert(complex(-1e-10, 1.2246467991473532e-26).display(5) == "-1.0E-10")
    assert(complex(1e-27, -3e-10).display(5) == "-3.0E-10i")
    assert(complex(1e-9, 2e-10).display(5) == "(1.0E-9 + 2.0E-10i)")
  }

  // F_0515: the relative test applies only when the whole value rounds to zero; otherwise each part is rounded
  // to the precision, so one ratio of parts keeps both at one scale and drops one at another
  it should "drop a part by its own rounding when the value does not round to zero" in {
    assert(complex(1e-3, 4e-6).display(5) == "0.001")
    assert(complex(1e-8, 4e-11).display(5) == "(1.0E-8 + 4.0E-11i)")
  }

  private def complex(re: Double, im: Double): _Complex = _Complex.of(re, im) match
    case c: _Complex => c
    case other       => fail(s"not complex: $other")
