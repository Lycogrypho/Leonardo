package it.grypho.scala.leonardo
package scalar

import core.*
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0475 (Leonardo_Training/L_0129): an interval literal's decimal ends are rounded outward, so the interval
 *  contains the values typed, not only their nearest `Double`s. */
class IntervalLiteralOutwardTest extends AnyFlatSpec:

  private def interval(s: String, exact: Boolean = false): _Interval =
    val r = Parser.parse(s, if exact then Some(30) else None)
    assert(r.successful, s"parse failed: $s")
    r.get.eval(new Environment(exactMode = exact)) match
      case Right(i: _Interval) => i
      case other               => fail(s"$s did not evaluate to an interval: $other")

  private def ends(i: _Interval): (Double, Double) = (i.lo, i.hi) match
    case (_Number(a), _Number(b)) => (a, b)
    case other                    => fail(s"not Double ends: $other")

  private def dec(s: String): _Rational = _Rational.fromDecimalString(s).get
  private def exact(d: Double): _Rational = _Rational.fromDouble(d).get

  /** `lo` is the greatest `Double` at or below `l`, and `hi` the least at or above `h`. */
  private def tightlyOutward(i: _Interval, l: String, h: String): Unit =
    val (lo, hi) = ends(i)
    assert(exact(lo).compare(dec(l)) <= 0 && exact(Math.nextUp(lo)).compare(dec(l)) > 0, s"lower end $lo for $l")
    assert(exact(hi).compare(dec(h)) >= 0 && exact(Math.nextDown(hi)).compare(dec(h)) < 0, s"upper end $hi for $h")

  "an interval literal" should "contain its typed decimal ends" in {
    // `[2.95, 3.05]` stored 2.95's nearest Double, above 295/100, and 3.05's, below 305/100
    tightlyOutward(interval("[2.95, 3.05]"), "2.95", "3.05")
    tightlyOutward(interval("[0.1, 1]"), "0.1", "1")
    tightlyOutward(interval("[-3.05, -2.95]"), "-3.05", "-2.95")
    tightlyOutward(interval("[1e-1, 2.5e0]"), "0.1", "2.5")
  }

  it should "leave an end that is exactly a Double as it is" in {
    assert(ends(interval("[1, 2]")) == (1.0, 2.0))
    assert(ends(interval("[0.5, 0.75]")) == (0.5, 0.75))
    assert(ends(interval("[-0.25, 3]")) == (-0.25, 3.0))
  }

  it should "read a computed end as before, and stay exact under exact mode" in {
    // a computed end is an operation's result, rounded outward by the interval arithmetic, not a typed literal
    assert(ends(interval("[2*1.5, 4]")) == (3.0, 4.0))
    val i = interval("[2.95, 3.05]", exact = true)
    assert(i.isExact && i.lo == dec("2.95") && i.hi == dec("3.05"))
  }

  it should "print as typed" in {
    assert(Parser.parse("[2.95, 3.05]", None).get.toString == "[2.95, 3.05]")
  }
