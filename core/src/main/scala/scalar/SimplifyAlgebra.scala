package it.grypho.scala.leonardo
package scalar

import core.*


// Like terms, the Pythagorean pair and common factors (F_0292).
//
// `simplify` is structural and cheap: it folds constants and identities but neither collects like
// terms across a sum nor cancels a factor shared by a numerator and a denominator, so
// `2*sin(x)*cos(x) - 2*cos(x)*sin(x)` stayed, `cos(t)*r*cos(t) + r*sin(t)*sin(t)` was not `r`, and
// `((x + h)^2 - x^2)/h` kept its `/h`.  This pass does those three things, and is applied where the
// owner decided (2026-11-04): the `simplify` command and the answer `derive` returns -- not inside
// `simplifyFully`, which every other pass runs in its fixpoints.  **A subtree is replaced only when
// something actually combined**, so an expression with nothing to collect keeps its printed form.

/** A product as a coefficient and the powers of its bases, a base appearing once (first-seen
 *  order), exponents numeric. */
private final case class AlgTerm(coef: _Value, factors: List[(_Expression, _Value)]):
  /** The factors as a multiset, the grouping key: order does not matter, exponents by exact value (F_0457). */
  def key: Set[(_Expression, _Value)] = factors.map((b, k) => (b, exponentKey(k))).toSet
  /** The exponent of `b`, `None` when the term does not carry it. */
  def exponentOf(b: _Expression): Option[_Value] = factors.find(_._1 == b).map(_._2)

private def asDouble(v: _Value): Double = v match
  case _Number(d) => d
  case _          => Double.NaN

/** An exponent as an exact rational (F_0457): a rational is itself, a `Double` its binary value; a surd, or a
 *  value with no rational reading, `None`.  Exponents are compared and subtracted through this, never through
 *  their `Double`: `2 + 2/10^20` reads `2.0`, so `x^2 == x^(2 + 2/10^20)` answered `true`.  An exact exponent that
 *  is an integer at the working precision is that integer (F_0464): a carried `ln(8)/ln(2)` is `3`. */
private def exponentValue(k: _Value): Option[_Rational] = k match
  case r: _Rational => Some(integerReading(r).fold(r)(_Rational(_)))
  case s: _Surd     => integerReading(s).map(_Rational(_))
  case other        => _Rational.fromDouble(asDouble(other))

/** An exponent's grouping key: its exact value, a surd that is no integer as itself (value equality), anything else
 *  unchanged. */
private def exponentKey(k: _Value): _Value = exponentValue(k).getOrElse(k)

private def addV(a: _Value, b: _Value): _Value = Sum(a, b).eval(EmptyEnv).getOrElse(a)
private def mulV(a: _Value, b: _Value): _Value = Product(a, b).eval(EmptyEnv).getOrElse(a)

/** `x` as a coefficient and powers of bases.  A numeric power of a base is read as one; a
 *  quotient's denominator contributes negated exponents. */
private def algTerm(x: _Expression)(using t: Tier): AlgTerm =
  def raw(e: _Expression, sign: Int): List[Either[_Value, (_Expression, _Value)]] = e match
    case Product(a, b) => raw(a, sign) ++ raw(b, sign)
    case Ratio(a, b)   => raw(a, sign) ++ raw(b, -sign)
    case v @ (_: _Number | _: _Rational) =>
      List(Left(if sign > 0 then v.asInstanceOf[_Value]
                else Ratio(t.n(1), v).eval(EmptyEnv).getOrElse(v.asInstanceOf[_Value])))
    // `(b^a)^k` is `b^(a*k)` for an integer `k` (F_0456: the spherical `laplacian(1/r)` left `r^3*(r^2)^-2` beside
    // `r^-1`, the terms never meeting)
    case Power(Power(b, a: _Value), k: _Value) if asDouble(a).isFinite && wholeExponent(k) =>
      raw(Power(b, mulV(a, k)), sign)
    case Power(b, k: _Value) if asDouble(k).isFinite && !b.isInstanceOf[_Number] =>
      List(Right((b, if sign > 0 then k else mulV(t.n(-1).asInstanceOf[_Value], k))))
    case other => List(Right((other, t.n(sign).asInstanceOf[_Value])))
  val parts = raw(x, 1)
  val coef  = parts.collect { case Left(v) => v }.foldLeft(t.n(1).asInstanceOf[_Value])(mulV)
  val merged = parts.collect { case Right(f) => f }.foldLeft(List.empty[(_Expression, _Value)]) { case (acc, (b, k)) =>
    acc.indexWhere(_._1 == b) match
      case -1 => acc :+ (b, k)
      case i  => acc.updated(i, (b, addV(acc(i)._2, k)))
  }.filterNot((_, k) => isZeroLiteral(k))
  AlgTerm(coef, merged)

/** The term as an expression. */
private def algExpr(term: AlgTerm)(using t: Tier): _Expression =
  val body = term.factors.map((b, k) => if isOneLiteral(k) then b else Power(b, k))
    .reduceLeftOption[_Expression](Product(_, _))
  body match
    case None                              => term.coef
    case Some(b) if isOneLiteral(term.coef) => b
    case Some(b)                           => Product(term.coef, b)

/** The terms of a sum with like terms collected and each `c*m*cos(u)^2 + c*m*sin(u)^2` pair read as
 *  `c*m`; `None` when nothing combined. */
private def collected(terms: List[AlgTerm])(using t: Tier): Option[List[AlgTerm]] =
  val grouped = terms.foldLeft(List.empty[AlgTerm]) { (acc, x) =>
    acc.indexWhere(_.key == x.key) match
      case -1 => acc :+ x
      case i  => acc.updated(i, acc(i).copy(coef = addV(acc(i).coef, x.coef)))
  }.filterNot(x => isZeroLiteral(x.coef))
  // A term's factors with `b`'s exponent lowered by two, the factor dropped at zero.  F_0435 (Leonardo_Training/
  // L_0104): the pair was read at exponent exactly 2, so `sin(p)^3 + cos(p)^2*sin(p)` -- `sin·(sin² + cos²)` --
  // stayed; any `cosᵃ·R` and `sinᵇ·R'` with `a, b ≥ 2` whose factors agree once each loses its square combine.
  def lowered(x: AlgTerm, b: _Expression): List[(_Expression, _Value)] =
    x.factors.flatMap { (f, k) =>
      if f != b then List((f, k))
      else
        val rest = Sum(k, t.n(-2)).eval(EmptyEnv).getOrElse(k)
        if isZeroLiteral(rest) then Nil else List((f, rest))
    }
  def keyOf(fs: List[(_Expression, _Value)]): Set[(_Expression, _Value)] = fs.map((b, k) => (b, exponentKey(k))).toSet
  @annotation.tailrec
  def pythagoras(ts: List[AlgTerm], changed: Boolean): (List[AlgTerm], Boolean) =
    val pair = (for
      (c, i) <- ts.zipWithIndex.iterator
      (cosArg, two) <- c.factors.iterator.collect { case (Cos(u), k) if wholeAtLeastTwo(k) => (u, k) }
      rest = lowered(c, Cos(cosArg))
      (s, j) <- ts.zipWithIndex.iterator
      if j != i && s.coef == c.coef && s.exponentOf(Sin(cosArg)).exists(wholeAtLeastTwo)
      if keyOf(lowered(s, Sin(cosArg))) == keyOf(rest)
    yield (i, j, AlgTerm(c.coef, rest))).nextOption()
    pair match
      case None            => (ts, changed)
      case Some((i, j, r)) => pythagoras(ts.zipWithIndex.collect { case (x, k) if k != j => if k == i then r else x }, true)
  val (out, pyth) = pythagoras(grouped, false)
  Option.when(pyth || out.size != terms.size)(out)

/** Whether the exponent `k` is a whole number (F_0456), decided on the exact value first (F_0457): a rational whose
 *  `Double` is whole need not be (`1 + 1/10^20` reads `1.0`, and `(x^2)^k` is real at `x = -1` where `x^(2k)` is
 *  not).  An exact exponent is whole when it is an integer at the working precision (F_0464, [[integerReading]]);
 *  only a `Double` is read as its `Double`.  Shared with `expand`'s whole power.
 *  @param k the exponent
 *  @return true when `k` is a number that is whole */
private[scalar] def wholeExponent(k: _Expression): Boolean = integerReading(k).isDefined

/** A whole exponent of at least two: `cosᵃ = cos²·cosᵃ⁻²` for every real `cos` (F_0435), whole decided exactly
 *  (F_0457). */
private def wholeAtLeastTwo(k: _Value): Boolean = wholeExponent(k) && asDouble(k) >= 2.0

private def sumOf(ts: List[AlgTerm])(using t: Tier): _Expression =
  ts.map(algExpr).reduceLeftOption[_Expression](Sum(_, _)).getOrElse(t.n(0))

private def flatSum(e: _Expression): List[_Expression] = e match
  case Sum(a, b) => flatSum(a) ++ flatSum(b)
  case other     => List(other)

/** `n/d` with the factors of `d` that every term of `n` carries cancelled; `None` when none is. */
private def cancelled(n: _Expression, d: _Expression)(using t: Tier): Option[_Expression] =
  def attempt(num: List[AlgTerm]): Option[_Expression] =
    val den = algTerm(d)
    // the smallest exponent of each factor of `d` across `d` and every term (absent is 0), exactly (F_0457: read
    // through `Double`, cancelling `x^(1/3)` left `x^1.85E-17`); a factor with an exponent of no rational reading
    // is not cut
    val cuts = den.factors.flatMap { (b, k) =>
      val all = (Some(k) +: num.map(_.exponentOf(b))).map(_.fold(Option(_Rational.Zero))(exponentValue))
      Option.when(all.forall(_.isDefined))(all.flatten.reduceLeft((x, y) => if x.compare(y) <= 0 then x else y))
        .filter(_.signum > 0).map(m => (b, m))
    }
    Option.when(cuts.nonEmpty) {
      def less(x: AlgTerm): AlgTerm = x.copy(factors = x.factors.map { (b, k) =>
        cuts.find(_._1 == b).fold((b, k)) { (_, m) =>
          val mv: _Value = if t.exact then m else _Number(m.toDouble)
          (b, addV(k, mulV(t.n(-1), mv)))
        }
      }.filterNot((_, k) => isZeroLiteral(k)))
      val num2 = sumOf(num.map(less))
      val den2 = less(den)
      if den2.factors.isEmpty && isOneLiteral(den2.coef) then num2 else Ratio(num2, algExpr(den2))
    }
  val direct = flatSum(n).map(algTerm)
  attempt(direct).orElse {
    val terms = flatSum(expand(n)).map(algTerm)
    attempt(collected(terms).getOrElse(terms))
  }

/** The F_0292 pass: like terms collected, the Pythagorean pair, common factors cancelled.
 *  @param e the expression
 *  @return the expression with those reductions applied, unchanged where nothing combined */
private[leonardo] def simplifyAlgebraic(e: _Expression): _Expression =
  given Tier = Tier(_Rational.containsExact(e))
  // F_0437: a division by a zero number reads its reciprocal as `0` below (`1/0` does not evaluate), so
  // `x/0 - y/0` collected to `0`; an expression holding one is left as it is.
  if holdsZeroDivisor(e) then e
  else
    val out = algebraic(e)
    if out == e then e else simplifyFullyInTier(out, _Rational.containsExact(e))

/** Whether `e` divides anywhere by zero: a zero number (F_0437), or a divisor that expands and simplifies to one
 *  (F_0452: `(x+1)^2/(y - y) == (x^2 + 2*x + 1)/(y - y)` answered `true`).  The one test the algebraic pass, the
 *  identity check of `==` and the `simplify` command's expanded retry share.
 *  @param e the expression
 *  @return true when a division by zero is found */
private[leonardo] def holdsZeroDivisor(e: _Expression): Boolean = e match
  case Ratio(_, d) if isZeroLiteral(d) || (!d.isInstanceOf[_Value] && isZeroLiteral(simplifyFully(expand(d)))) => true
  case other => other.children.exists(holdsZeroDivisor)

private def algebraic(e: _Expression)(using t: Tier): _Expression =
  val inner = if e.children.isEmpty then e else e.rebuild(e.children.map(algebraic))
  inner match
    case s: Sum   =>
      val summands = flatSum(s)
      overOneDenominator(summands).getOrElse {
        val terms = summands.map(algTerm)
        collected(terms).fold(inner)(sumOf)
      }
    case Ratio(n, d) if dependsOnAny(d) =>
      val c = cancelled(n, d).getOrElse(inner)
      coefficientsFolded(c).getOrElse(c)
    case _: Product | _: Ratio => coefficientsFolded(inner).getOrElse(inner)
    case other    => other

/** A product or quotient with its numeric factors folded into one coefficient (F_0412): `1/2*(u/(5/2))`
 *  is `1/5*u`, `(3*u)/6` is `0.5*u`.  `None` unless at least two numbers met, so a lone `x/2` or `2*x`
 *  keeps its form, and never across a zero divisor or an operation the exact budget declines.  Not named
 *  `folded`: a top-level private definition is visible to the whole package, and `Expand.scala` has one
 *  (an incremental compile let the clash through; a clean build refuses it). */
private def coefficientsFolded(e: _Expression)(using t: Tier): Option[_Expression] =
  /** The numbers of `e`'s product-and-quotient spine (a divisor's inverted later) and what is left. */
  def split(x: _Expression): (List[(_Value, Boolean)], Option[_Expression]) = x match
    case Product(a, b) =>
      val ((ca, ra), (cb, rb)) = (split(a), split(b))
      (ca ++ cb, (ra, rb) match
        case (Some(l), Some(r)) => Some(Product(l, r))
        case (l, r)             => l.orElse(r))
    case Ratio(a, b) =>
      val ((ca, ra), (cb, rb)) = (split(a), split(b))
      (ca ++ cb.map((v, inv) => (v, !inv)), rb.fold(ra)(r => Some(Ratio(ra.getOrElse(t.n(1)), r))))
    case v @ (_: _Number | _: _Rational) => (List((v.asInstanceOf[_Value], false)), None)
    case other                         => (Nil, Some(other))
  val (numbers, rest) = split(e)
  val divisorZero = numbers.exists((v, inv) => inv && isZeroLiteral(v))
  Option.when(numbers.size >= 2 && !divisorZero) {
    numbers.foldLeft(Option(t.n(1))) { case (acc, (v, inv)) =>
      acc.flatMap(a => (if inv then Ratio(a, v) else Product(a, v)).eval(EmptyEnv).toOption)
    }
  }.flatten.map { c =>
    rest match
      case None                                     => c
      case Some(r) if isOneLiteral(c)               => r
      case Some(Ratio(one, r)) if isOneLiteral(one) => Ratio(c, r)
      case Some(r)                                  => Product(c, r)
  }

/** A sum's terms with those over one denominator added over it (F_0456, Leonardo_Training/L_0108):
 *  `(y - x)/(x + y) + (x - y)/(x + y)` is `0`.  A term is `n/d` or a number times one, `d` not a number; a group of
 *  two or more over a structurally equal `d` is added only when its expanded numerators collect (like terms meet or
 *  cancel), and the quotient then has its common factors cancelled.  `None` when no group combined, so a sum of
 *  fractions with nothing to collect keeps its printed form.  The caller has already refused a zero divisor.
 *  @param summands the sum's terms
 *  @return the sum with each combining group replaced, or `None` */
private def overOneDenominator(summands: List[_Expression])(using t: Tier): Option[_Expression] =
  def asFraction(x: _Expression): Option[(_Value, _Expression, _Expression)] = x match
    case Ratio(n, d) if dependsOnAny(d)                                            => Some((t.n(1).asInstanceOf[_Value], n, d))
    case Product(c @ (_: _Number | _: _Rational), Ratio(n, d)) if dependsOnAny(d) => Some((c.asInstanceOf[_Value], n, d))
    case Product(Ratio(n, d), c @ (_: _Number | _: _Rational)) if dependsOnAny(d) => Some((c.asInstanceOf[_Value], n, d))
    case _                                                                       => None
  val fractions = summands.zipWithIndex.flatMap((x, i) => asFraction(x).map(f => (i, f)))
  // each denominator met at least twice, with the summands over it; the first one's position keeps the result
  val groups = fractions.groupBy(_._2._3).values.filter(_.sizeIs >= 2).toList.sortBy(_.head._1)
  val combined = groups.flatMap { g =>
    val d   = g.head._2._3
    val num = g.map { case (_, (c, n, _)) => if isOneLiteral(c) then n else Product(c, n) }.reduceLeft(Sum(_, _))
    val ts  = flatSum(expand(num)).map(algTerm)
    collected(ts).map { out =>
      val n2 = sumOf(out)
      val r  = if out.isEmpty then None else Some(cancelled(n2, d).getOrElse(Ratio(n2, d)))
      (g.map(_._1), r)
    }
  }
  Option.when(combined.nonEmpty) {
    val replaced = combined.flatMap((is, r) => r.map(is.min -> _)).toMap
    val dropped  = combined.flatMap(_._1).toSet
    val kept = summands.zipWithIndex.flatMap((x, i) => if dropped(i) then replaced.get(i) else Some(x))
    kept.reduceLeftOption[_Expression](Sum(_, _)).getOrElse(t.n(0))
  }

/** Whether `d` carries a factor worth cancelling: anything but a number. */
private def dependsOnAny(d: _Expression): Boolean = d match
  case _: _Number | _: _Rational => false
  case _                         => true
