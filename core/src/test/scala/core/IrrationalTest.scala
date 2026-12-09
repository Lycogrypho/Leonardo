package it.grypho.scala.leonardo
package core

import parser.Parser
import equation._Equation
import org.scalatest.flatspec.AnyFlatSpec


/** Arbitrary-precision transcendentals — issue 4.N, tier 2 of the exact-arithmetic plan.
 *
 *  Tier 1 made the *arithmetic* exact but still evaluated every transcendental in `Double`
 *  and re-approximated, capped at `_Rational.DoubleReliableDigits`.  So `exact precision 60`
 *  sharpened everything around a `sin()` and nothing about the `sin()` itself, and
 *  `exp(1000)` overflowed to an infinity.  These tests pin the two acceptance cases that
 *  were deferred out of tier 1 for exactly that reason.
 */
class IrrationalTest extends AnyFlatSpec:

  /** Parses in exact mode at `digits` and evaluates at the same working precision. */
  private def at(input: String, digits: Int): Either[_Expression, _Value] =
    Parser.parse(input, Some(digits)) match
      case Parser.Success(e, _) => e.eval(new Environment(workingPrecision = digits))
      case other                => fail(s"parse failed for \"$input\": $other")

  private def rational(input: String, digits: Int): _Rational = at(input, digits) match
    case Right(r: _Rational) => r
    // F_0425: `atan(1)` is `pi/4`, a closed multiple of the constant, read here at the working precision
    case Left(e) if e.freeVars.isEmpty && containsConstant(e) =>
      foldConstants(e, new Environment(workingPrecision = digits)).eval(new Environment(workingPrecision = digits)) match
        case Right(r: _Rational) => r
        case other               => fail(s"\"$input\" @$digits did not read exactly: $other")
    case other               => fail(s"\"$input\" @$digits did not stay exact: $other")

  // --- the two deferred acceptance cases ---

  "exp(1000)" should "be an exact 435-digit value rather than an overflow" in
  {
    // The Double kernel returns Infinity here, so tier 1 had to stay symbolic. The true
    // value is finite and perfectly representable once the kernel is not a Double.
    assert(math.exp(1000.0).isInfinite, "the Double path really does overflow")
    val v = rational("exp(1000)", 30)
    val whole = v.toBigDecimal(30).toBigInt
    assert(whole.toString.length == 435, s"exp(1000) has 435 integer digits, got ${whole.toString.length}")
    assert(v.toBigDecimal(20).toString.startsWith("1.9700711140170469939E+434"),
           s"got ${v.toBigDecimal(20)}")
  }

  "the ill-conditioned quadratic" should "be solved exactly, whatever the working precision" in
  {
    // Since F_0231 the roots are quadratic surds, `-5·10⁷ ± √(25·10¹⁴ − 1)` exactly: the residual
    // is zero, not merely small, at every working precision -- the knob the test below pinned
    // before no longer has anything to improve.
    for digits <- List(10, 30, 60) do
      at("solve(x^2 + 1e8*x + 1 = 0, x)", digits) match
        case Left(m) =>
          val roots = m.children.collect { case eq: _Equation => eq.rhs }.collect { case v: _Value => v }
          assert(roots.size == 2, s"$m")
          for r <- roots do
            val residual = for sq <- _Surd.multiply(r, r)
                               lin <- _Surd.multiply(_Rational(BigInt(100000000)), r)
                               s1 <- _Surd.add(sq, lin)
                               s2 <- _Surd.add(s1, _Rational.One) yield s2
            assert(residual.contains(_Rational.Zero), s"root $r at $digits digits: residual $residual")
        case other => fail(s"solve did not produce a solution set: $other")
  }

  "a quadratic surd's working-precision reading" should "improve monotonically with the precision" in
  {
    // The property tier 2 adds over issue 1.1's per-case fix: 1.1 made this one formula
    // correct, this makes the accuracy a knob the user controls.
    //
    // Measured by the RESIDUAL of the recovered root, not against a reference constant --
    // an early version of this compared against a 30-digit literal and "found" an error of
    // 2e-40, which was the error in the literal, not in the root.
    // The same property survives for a surd read as a rational (`exactOf`), which is what every
    // computation needing a rational sees: the reading improves as the precision rises.
    def residualAt(digits: Int): BigDecimal =
      at("solve(x^2 + 1e8*x + 1 = 0, x)", digits) match
        case Left(m) =>
          val small = m.children.collect { case eq: _Equation => eq.rhs }
                       .collect { case v: _Value => v }.flatMap(_Surd.exactOf(_, digits))
                       .filter(_.abs < _Rational.One)
          small.headOption match
            case None    => fail(s"no small root at $digits digits")
            case Some(r) =>
              val p = _Rational.thresholdFor(digits)
              r.multiply(r, p)
               .add(_Rational(BigInt(100000000)).multiply(r, p), p)
               .add(_Rational.One, p)
               .toBigDecimal(10).abs
        case other => fail(s"solve did not produce a solution set: $other")

    val residuals = List(20, 30, 40, 60).map(residualAt)
    for (a, b) <- residuals.zip(residuals.tail) do
      assert(b < a, s"residual must shrink as precision rises, got $residuals")
    // A 60-digit reading leaves ~1e-60 per root, times the coefficient 1e8 in the residual.
    assert(residuals.last < BigDecimal("1e-55"), s"60 digits should be very accurate: ${residuals.last}")
    // ...and every one of them already beats what a Double can do.
    val doubleResidual = BigDecimal(1.1102230246251565E-16)
    assert(residuals.head < doubleResidual, s"even 20 digits must beat Double: ${residuals.head}")
  }

  // --- precision is genuinely delivered, not merely requested ---

  "a transcendental" should "carry as many correct digits as were asked for" in
  {
    // sin(1/3) to 40 places, independently computed.
    val reference = BigDecimal("0.3271946967961522441733440852676206060643")
    for digits <- List(20, 30, 40) do
      val v = rational("sin(1/3)", digits)
      val err = (v.toBigDecimal(45) - reference).abs
      assert(err < BigDecimal(s"1e-${digits - 2}"), s"sin(1/3) @$digits off by $err")
  }

  it should "cover the whole elementary set" in
  {
    val cases = List(
      ("exp(1)",   "2.718281828459045235360287471352662497757"),
      ("ln(2)",    "0.693147180559945309417232121458176568076"),
      ("sin(1)",   "0.841470984807896506652502321630298999622"),
      ("cos(1)",   "0.540302305868139717400936607442976603733"),
      ("tan(1)",   "1.557407724654902230506974807458360173087"),
      ("atan(1)",  "0.785398163397448309615660845819875721049"),
      ("asin(1/2)","0.523598775598298873077107230546583814032"),
      ("acos(1/2)","1.047197551196597746154214461093167628066")
    )
    for (input, expected) <- cases do
      val v = rational(input, 30)
      assert((v.toBigDecimal(38) - BigDecimal(expected)).abs < BigDecimal("1e-28"),
             s"$input gave ${v.toBigDecimal(38)}, expected $expected")
  }

  "pi and e" should "be computed rather than read off a Double" in
  {
    // Tier 1 approximated these from math.Pi / math.E, so they could never exceed 15 places.
    // Since F_0289 the constants stay symbols in exact mode, and this is their reading.
    def reading(k: ConstantKind): _Rational =
      _Constant(k).reading(new Environment(workingPrecision = 40).withExactMode(true)) match
        case r: _Rational => r
        case other        => fail(s"$k read as $other")
    val pi = reading(ConstantKind.Pi)
    assert((pi.toBigDecimal(45) - BigDecimal("3.14159265358979323846264338327950288419716939937510")).abs
             < BigDecimal("1e-38"), s"pi @40 = ${pi.toBigDecimal(45)}")
    val e = reading(ConstantKind.E)
    assert((e.toBigDecimal(45) - BigDecimal("2.71828182845904523536028747135266249775724709369995")).abs
             < BigDecimal("1e-38"), s"e @40 = ${e.toBigDecimal(45)}")
    // F_0289: the Euler-Mascheroni constant, by Brent-McMillan
    val g = reading(ConstantKind.EulerGamma)
    assert((g.toBigDecimal(45) - BigDecimal("0.57721566490153286060651209008240243104215933593992")).abs
             < BigDecimal("1e-38"), s"gamma @40 = ${g.toBigDecimal(45)}")
  }

  "a fractional power" should "reach the working precision too" in
  {
    // A cube root is not a quadratic surd, so it is still the working-precision rational.
    val root3 = rational("2^(1/3)", 30)
    assert((root3.toBigDecimal(35) - BigDecimal("1.25992104989487316476721060727822835057")).abs
             < BigDecimal("1e-28"), s"got ${root3.toBigDecimal(35)}")
  }

  "a half-integer power" should "be the exact surd since F_0231, not a rational" in
  {
    at("2^0.5", 30) match
      case Right(s: _Surd) =>
        assert(_Surd.multiply(s, s).contains(_Rational(2)))
        assert(_Surd.exactOf(s, 30).exists(r =>
          (r.toBigDecimal(35) - BigDecimal("1.41421356237309504880168872420969807857")).abs < BigDecimal("1e-28")))
      case other => fail(s"2^0.5 @30 is not a surd: $other")
  }

  // --- domain handling is unchanged ---

  "an out-of-domain argument" should "still take the complex or symbolic route" in
  {
    // The exact kernels report their own domain rather than computing in Double first and
    // testing for a finite result -- that oracle gets exp(1000) exactly wrong.
    assert(at("ln(-1)", 30).exists(_.isInstanceOf[_Complex]), "ln of a negative is complex")
    assert(at("ln(0)", 30).isLeft, "ln(0) is undefined")
    assert(at("asin(2)", 30).isLeft || at("asin(2)", 30).exists(_.isInstanceOf[_Complex]),
           "asin beyond 1 is not a real value")
  }

  "sin(pi)" should "be below the working precision and equal to 0 at it" in
  {
    // `pi` is its reading at the working precision, so sin(pi) is the sine of that reading:
    // exactly 0 by decimal places until F_0271, a nonzero value below 10^-wp since (the
    // owner's Decision 3 keeps the working precision in significant digits for a nonzero value).
    // Its equality with 0 is decided at the working precision (F_0177), and holds.
    for digits <- List(15, 30, 60) do
      val s = rational("sin(pi)", digits)
      assert(s.abs.toBigDecimal(digits + 20) < BigDecimal(s"1e-$digits"), s"sin(pi) @$digits = $s")
      at("sin(pi) == 0", digits) match
        case Right(b) => assert(b == _Bool(true), s"sin(pi) == 0 @$digits")
        case other    => fail(s"$other")
  }

  // --- display must not report a non-zero value as zero ---

  "a small exact value" should "never display as zero" in
  {
    // Rounding -1e-8 to five decimals gives 0.0, which for a Double is merely ambiguous but
    // for an exact value is false -- and it is precisely the value the tier exists to
    // recover.  Below the display precision the rendering switches to significant digits.
    // A short one is still readable as a fraction, which already says it is not zero.
    val short = _Rational.of(BigInt(-1), BigInt(10).pow(8)).getOrElse(fail("unreachable"))
    assert(short.display(5) == "-1/100000000", s"got ${short.display(5)}")

    // A long one has to fall back to the decimal form, and that is where rounding used to
    // turn it into "0.0".  This is the shape the quadratic's small root actually takes.
    val long = _Rational.of(BigInt(-3), BigInt(10).pow(20) + 7).getOrElse(fail("unreachable"))
    val shown = long.display(5)
    assert(BigDecimal(shown) != BigDecimal(0), s"a non-zero value displayed as zero: $shown")
    assert(BigDecimal(shown).abs < BigDecimal("1e-19"), s"magnitude must survive: $shown")

    // A genuine zero still prints as a plain zero.
    assert(_Rational.Zero.display(5) == "0")
  }

  "a value beyond Double's range" should "display as a decimal, not an 800-digit fraction" in
  {
    // exp(1000) is exact but its fraction is unreadable, and toDouble is an infinity, so
    // neither of the other two renderings says anything useful.  BigDecimal has no range
    // limit.  :save still writes the exact fraction, so nothing is lost by this.
    val big = rational("exp(1000)", 40)
    assert(big.display(5) == "1.9701E+434", s"got ${big.display(5)}")
    assert(big.exact.contains("/"), "serialization is still the exact fraction")
    // An exact INTEGER of any size still prints in full -- 171! must not become 1.2410E+308.
    val f171 = rational("fact(171)", 30)
    assert(f171.display(5).length == 310, s"171! should print all 310 digits, got ${f171.display(5).take(30)}")
  }

  // --- the Double fast path ---

  "a low working precision" should "keep using the Double kernel" in
  {
    // Nothing to gain below ~15 digits and roughly 110x to lose, so the Double kernel is
    // kept there.  The two agree to within the precision either claims, which is what makes
    // the choice unobservable apart from the speed.
    val fast = rational("sin(1/3)", 10)
    val slow = rational("sin(1/3)", 30)
    assert((fast.toBigDecimal(20) - slow.toBigDecimal(20)).abs < BigDecimal("1e-9"),
           s"the two paths must agree to the lower precision: $fast vs $slow")
  }

  "the default path" should "be completely untouched by any of this" in
  {
    // Nothing above is reachable without exact mode, which is off by default.
    Parser.parse("sin(1/3)", None) match
      case Parser.Success(e, _) =>
        assert(e.eval(new Environment()) == Right(_Number(math.sin(1.0 / 3.0))))
      case other => fail(s"parse failed: $other")
  }

  // --- F_0271: decimal places, but never fewer significant digits for a nonzero value ---

  /** The relative difference of an exact reading from a reference decimal. */
  private def relativeError(r: _Rational, reference: String): BigDecimal =
    val ref = BigDecimal(reference)
    ((r.toBigDecimal(80) - ref) / ref).abs

  "a small irrational" should "keep the working precision in significant digits, not read as 0 (F_0271)" in
  {
    // By decimal places alone exp(-100) read as 0 at 30 digits and exp(-60) kept one digit.  Each
    // is checked against its reciprocal, which is above one and so read exactly as before.
    for k <- List(60, 100, 1000) do
      val small = rational(s"exp(-$k)", 30)
      val large = rational(s"exp($k)", 30)
      assert(!small.isZero, s"exp(-$k) read as 0")
      assert((small.multiply(large).toBigDecimal(60) - 1).abs < BigDecimal("1e-28"), s"exp(-$k) = $small")
    // ln(1 + 10^-40) is 10^-40 to forty digits; it read as 0.
    val l = rational("ln(1 + 10^-40)", 30)
    assert(relativeError(l, "1e-40") < BigDecimal("1e-29"), s"$l")
  }

  it should "leave a value of one or more exactly as it was" in
  {
    // The places only grow below one: e and exp(10) read as before.
    val e = rational("exp(1)", 30)
    assert(e == fromReal(spire.math.Real.e, 30).getOrElse(fail("no e")))
    assert(e.den.bitLength <= 100, s"e carries 30 places, not more: ${e.den.bitLength} bits")
  }

  "a kernel's rational zero" should "be exactly zero, read without a search (F_0271)" in
  {
    // sin(0), tan(0), asin(0), atan(0), ln(1) and acos(1) are built as exact Reals, so the
    // magnitude search, which cannot end on a true zero before its cap, never runs.
    for s <- List("sin(0)", "tan(0)", "asin(0)", "atan(0)", "ln(1)", "acos(1)") do
      val start = System.nanoTime
      assert(rational(s, 30).isZero, s)
      assert((System.nanoTime - start) / 1e9 < 0.5, s"$s took the search path")
  }

  "a value below the reading's reach" should "read at the decimal places, as before (F_0271)" in
  {
    // Past MaxReadingDecades the search settles for the places alone.
    assert(rational(s"exp(-${3 * MaxReadingDecades})", 30).isZero)
  }

  // F_0284 (LT L_0073): a power whose exponent is a long decimal was a 10⁶-th root at the working
  // precision, ~20× slower per digit (2^(1.00001) took 38.6 s).
  "a power with a long decimal exponent" should "answer promptly and agree with the Double (F_0284)" in {
    for (src, want) <- Seq("2^(1.000001)" -> math.pow(2, 1.000001), "3^(2.0000001)" -> math.pow(3, 2.0000001),
                           "(7/5)^(0.333333333)" -> math.pow(1.4, 0.333333333)) do
      val t0 = System.nanoTime
      val r  = rational(src, 30)
      val s  = (System.nanoTime - t0) / 1e9
      assert(math.abs(r.toDouble - want) <= 1e-14 * want, s"$src: ${r.toDouble} vs $want")
      assert(s < 2, s"$src took $s s")
    // a root of small degree keeps its exact reading
    assert(rational("8^(1/3)", 30) == _Rational(2))
    // LT's case, a sum of such powers: it answers (or the exact budget declines it) promptly.
    val t0 = System.nanoTime
    val s  = at("sum(1/k^(1.000001), k, 1, 100)", 30)
    val dt = (System.nanoTime - t0) / 1e9
    info(f"sum of 100 terms: $dt%.2f s, ${s.isRight}")
    assert(dt < 8, s"took $dt s")
  }
