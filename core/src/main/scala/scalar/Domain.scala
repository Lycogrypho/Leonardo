package it.grypho.scala.leonardo
package scalar

import core.*


/** Where an expression is *defined* and where it is *differentiable*.
 *
 *  A **correctness** feature rather than a capability one: `solve`, `integrate` and `limit`
 *  all fall back to staying symbolic without saying why, and the answer is usually that some
 *  sub-expression left its domain.
 *
 *  **Two representations, because one cannot do both jobs.**  [[DomainSet.constraints]] is
 *  always present and is the honest general answer — it survives symbolic coefficients, so
 *  `ln(x - a)` yields `x - a > 0` with `a` still free.  [[DomainSet.intervals]] is `Some`
 *  only when every constraint resolved numerically.  `None` there means *"the constraints
 *  are known but could not be turned into intervals"*, which is a **different statement**
 *  from "unbounded" and must never be conflated with it.
 *
 *  **The analysis describes what the library computes, not what is mathematically true.**
 *  `Asin`/`Acos`/`Atan` stay symbolic on complex input (the documented "Asin convention"),
 *  so over [[DomainKind.Complex]] their domain here is reported **empty** even though the
 *  functions extend analytically.  Reporting the mathematical truth would make this promise
 *  results `eval` refuses to produce — the same failure mode the probability-predicate reader avoids when it
 *  declines `prob(2*X < 6)` rather than guessing.
 *
 *  This lives in `scalar` on purpose: `_Comparison` is an `equation` type and `equation`
 *  imports `scalar`, so an answer shaped as a predicate could never be consumed by
 *  `integrate` or `Limit`.  The neutral [[DomainSet]] is computed here and rendered into
 *  relation nodes above the `equation` line — the split `logic.simplifyLogic` already uses
 *  with its injected `simplifyLeaf`.
 */

/** What a node demands of one of its arguments. */
enum Requirement:
  /** `> 0` — `ln(g)`, and a logarithm base. */
  case Positive
  /** `!= 0` — a denominator, or a negative integer power. */
  case NonZero
  /** `>= 0` — a fractional power, i.e. an even root. */
  case NonNegative
  /** `-1 <= g <= 1` — `asin` / `acos`. */
  case InClosedUnit
  /** `g != (2k+1)·π/2` — `tan`.  Infinitely many exclusions, so never resolves to intervals. */
  case NotOddMultipleOfHalfPi
  /** `g` is not `0, -1, -2, …` — the `Gamma` / `fact` poles.  Also infinitely many. */
  case NotNonPositiveInteger
  /** `g` is not an integer -- where `floor(g)` and `ceil(g)` jump (F_0324).  Differentiability only:
   *  those functions are defined everywhere.  Infinitely many exclusions, so never intervals. */
  case NotInteger
  /** `2g` is not an odd integer -- where `round(g)` jumps (F_0324).  Infinitely many exclusions. */
  case NotHalfInteger
  /** Never satisfiable.
   *
   *  Not a mathematical requirement but a statement about *this library*: the argument sits
   *  in a position the evaluator refuses, so no value makes the expression computable.  It
   *  is what makes the Asin convention expressible over the complex plane.
   */
  case Never
  /** `g` is not a non-zero integer -- where `round(g, zero)`, truncation, jumps (F_0448): it is `0`
   *  on all of `(−1, 1)`.  Last, so the earlier cases keep their ordinals.  Infinitely many exclusions. */
  case NotNonZeroInteger

/** Which number system the question is being asked in. */
enum DomainKind:
  case Real, Complex

/** One requirement placed on one sub-expression. */
case class Constraint(arg: _Expression, req: Requirement)

/** A closed/open real interval; endpoints may be infinite. */
case class Interval(lo: Double, loIncl: Boolean, hi: Double, hiIncl: Boolean):
  /** Whether `x` lies inside. */
  def contains(x: Double): Boolean =
    (if loIncl then x >= lo else x > lo) && (if hiIncl then x <= hi else x < hi)

  /** Whether the interval holds no points at all. */
  def isEmpty: Boolean = lo > hi || (lo == hi && !(loIncl && hiIncl))

object Interval:
  /** The whole real line. */
  val All: Interval = Interval(Double.NegativeInfinity, false, Double.PositiveInfinity, false)

/** The domain of an expression in one variable.
 *
 *  @param constraints every requirement the expression places, always populated
 *  @param intervals   the resolved real intervals, or `None` when they could not be derived
 */
case class DomainSet(constraints: Vector[Constraint], intervals: Option[Vector[Interval]]):
  /** Whether the analysis proved the domain empty. */
  def isEmpty: Boolean =
    constraints.exists(_.req == Requirement.Never) || intervals.exists(_.isEmpty)

  /** Whether the expression is defined everywhere this analysis can see. */
  def isUnrestricted: Boolean = constraints.isEmpty

object DomainSet:
  /** No requirement at all — defined everywhere. */
  val Unrestricted: DomainSet = DomainSet(Vector.empty, Some(Vector(Interval.All)))


/** The domain of `e` as a function of `v`.
 *
 *  @param e    the expression to analyse
 *  @param v    the variable the domain is expressed in
 *  @param kind real or complex
 *  @param env  bindings, so a bound coefficient participates
 *  @return the constraints, plus intervals when they could be resolved
 */
private[leonardo] def domainOf(e: _Expression, v: _Variable, kind: DomainKind,
                               env: Environment): DomainSet =
  val cs = collectConstraints(e, kind)
  DomainSet(cs, resolveIntervals(cs, v, env))

/** The domain on which `e` is differentiable in `v`.
 *
 *  The derivative's own domain intersected with the function's — `ln(x)` is differentiable
 *  exactly where it is defined, but `x^(1/2)` loses the endpoint its derivative divides by.
 *  **Kinks** are excluded as points: a step is differentiable everywhere but where its argument
 *  is zero, a join where its two sides meet, a clamp at either bound — each contributes
 *  `NonZero` on that difference (F_0056).  An isolated excluded point where `f` is nonetheless
 *  differentiable — `x·abs(x)` at `0` — is put back by [[withSmoothPoints]] (F_0278). A step used to contribute `Never`, which emptied the
 *  whole domain and answered `differentiable(step(x), x)` with `false`: a confident wrong answer
 *  for every `x` but one.
 *
 *  Note `digamma` exists, so `Gamma` / `fact` / `lgamma` *are* differentiable; they
 *  contribute only their own pole constraints.
 */
private[leonardo] def differentiableDomainOf(e: _Expression, v: _Variable, kind: DomainKind,
                                             env: Environment): DomainSet =
  val kinks = kinkArgs(e).map(a => Constraint(a, Requirement.NonZero))
  val de    = derive(e, v)
  val cs    = (collectConstraints(e, kind) ++
               collectConstraints(de, kind) ++ kinks ++ jumpConstraints(e, v)).distinct
  val is    = resolveIntervals(cs, v, env)
  DomainSet(cs, if kind == DomainKind.Real then is.map(withSmoothPoints(_, e, de, v, env)) else is)

/** `is` with each isolated excluded point `p` put back where `f` is in fact differentiable (F_0278).
 *
 *  A point is excluded because some formula — usually the derivative's `u·u′/abs(u)` or a quotient —
 *  is undefined there, which says nothing about `f` itself: `x·abs(x)` has `f′(0) = 0`.  By the
 *  mean value theorem, a function continuous at `p` and differentiable around it whose derivative has
 *  a limit `L` at `p` has `f′(p) = L`.  So `p` returns when `f(p)` is the limit of `f` there, `f′` has a
 *  finite two-sided limit, and the library's own `f′(p)` evaluates to that limit — the analysis
 *  describes what the library computes.  Every doubt (no limit, no value, a disagreement) keeps the
 *  exclusion: `abs(x)`, `step(x)` and `1/x` keep theirs.
 */
private def withSmoothPoints(is: Vector[Interval], e: _Expression, de: _Expression, v: _Variable,
                             env: Environment): Vector[Interval] =
  val gaps = is.sliding(2).collect {
    case Vector(a, b) if a.hi == b.lo && !a.hiIncl && !b.loIncl => a.hi
  }.toVector
  val smooth = gaps.filter(p => smoothAt(e, de, v, p, env))
  if smooth.isEmpty then is else merge(is ++ smooth.map(p => Interval(p, true, p, true)))

/** Whether `e` is differentiable at the isolated point `p` its differentiable domain's constraints
 *  exclude (F_0278), for a renderer that charts the constraints itself (F_0343).
 *  @param e   the expression
 *  @param v   the variable
 *  @param p   the point
 *  @param env bindings
 *  @return whether `p` belongs to the differentiable domain after all */
private[leonardo] def smoothPointAt(e: _Expression, v: _Variable, p: Double, env: Environment): Boolean =
  smoothAt(e, derive(e, v), v, p, env)

/** Whether `e` is continuous at `p` and its derivative `de`, as the library computes it there, is the
 *  derivative's two-sided limit (see [[withSmoothPoints]]).  The comparison is relative and has no
 *  floor, so a value that only nears zero disagrees with an exact `0`: the doubt keeps the point out. */
private def smoothAt(e: _Expression, de: _Expression, v: _Variable, p: Double, env: Environment): Boolean =
  def limitAt(f: _Expression): Option[Double] =
    evalLimit(f, v, _Number(p), LimitDir.Both, env) match
      case _Number(d) if d.isFinite => Some(d)
      case _                        => None
  def agree(a: Double, b: Double): Boolean =
    a == b || math.abs(a - b) <= 1e-6 * math.max(math.abs(a), math.abs(b))
  (valueAt(e, v, p, env), limitAt(e), valueAt(de, v, p, env), limitAt(de)) match
    case (Some(f), Some(lf), Some(d), Some(ld)) => agree(f, lf) && agree(d, ld)
    case _                                      => false

/** The first requirement `e` violates when `v` takes the value `x`, if any.
 *
 *  This is the *diagnostic* half of the analysis: `limit(ln(x), x, -1)` stays symbolic today
 *  and says nothing about why, when the reason is simply that `-1` is outside `ln`'s domain.
 *
 *  Deliberately a **query, not a guard**.  Wiring the domain analysis into `eval` as a
 *  precondition would change what existing expressions evaluate to, for no gain: the caller
 *  already knows it failed, and what it lacks is the reason.  Asking afterwards keeps every
 *  existing result byte-identical.
 *
 *  Only requirements that can be *tested at a point* participate; `NotOddMultipleOfHalfPi`
 *  and `NotNonPositiveInteger` are checked too, since at a concrete point they are decidable
 *  even though their full exclusion set is not enumerable.
 *
 *  @return the violated constraint, or `None` when `x` is inside the domain or undecidable
 */
private[leonardo] def violatedAt(e: _Expression, v: _Variable, x: Double,
                                 env: Environment): Option[Constraint] =
  domainOf(e, v, DomainKind.Real, env).constraints.find { c =>
    valueAt(c.arg, v, x, env).exists(d => !satisfies(c.req, d))
  }

/** Evaluates `arg` with `v` bound to `x`. */
private def valueAt(arg: _Expression, v: _Variable, x: Double,
                    env: Environment): Option[Double] =
  arg.eval(env.withBinding(v.variable, _Number(x))) match
    case Right(_Number(d)) if d.isFinite => Some(d)
    case _                                              => None

/** Whether a concrete value meets a requirement. */
private def satisfies(req: Requirement, d: Double): Boolean =
  import Requirement.*
  req match
    case Positive     => d > 0
    case NonNegative  => d >= 0
    case NonZero      => d != 0
    case InClosedUnit => d >= -1 && d <= 1
    case Never        => false
    case NotOddMultipleOfHalfPi =>
      val k = d / (math.Pi / 2)
      !(math.abs(k - math.round(k)) < 1e-9 && math.round(k) % 2 != 0)
    case NotNonPositiveInteger =>
      !(d <= 0 && math.abs(d - math.round(d)) < 1e-9)
    case NotInteger     => d != math.floor(d)
    case NotHalfInteger => { val t = 2.0 * d; !(t == math.floor(t) && math.floor(t) % 2.0 != 0.0) }
    case NotNonZeroInteger => d == 0.0 || d != math.floor(d)

/** A human-readable form of a requirement, for diagnostics. */
private[leonardo] def describe(req: Requirement): String =
  import Requirement.*
  req match
    case Positive                => "must be > 0"
    case NonNegative             => "must be >= 0"
    case NonZero                 => "must be != 0"
    case InClosedUnit            => "must lie in [-1, 1]"
    case NotOddMultipleOfHalfPi  => "must not be an odd multiple of pi/2"
    case NotNonPositiveInteger   => "must not be zero or a negative integer"
    case NotInteger              => "must not be an integer"
    case NotHalfInteger          => "must not be half an odd integer"
    case NotNonZeroInteger       => "must not be a non-zero integer"
    case Never                   => "is not computable here"

/** Every kink in `e`, as the expression that is zero there (F_0056): a step's argument; for a
 *  join, the running join minus each next argument (the left fold the derivative follows); for
 *  a clamp, the value minus either bound. */
private def kinkArgs(e: _Expression): Vector[_Expression] =
  def minus(a: _Expression, b: _Expression): _Expression = Sum(a, Product(_Number(-1), b))
  val here = e match
    case _Heaviside(a)     => Vector(a)
    case _Join(k, args)    =>
      args.tail.foldLeft((args.head, Vector.empty[_Expression])) { case ((acc, ks), b) =>
        (_Join(k, List(acc, b)), ks :+ minus(acc, b))
      }._2
    case _Clamp(x, lo, hi) => Vector(minus(x, lo), minus(x, hi))
    case _                 => Vector.empty
  here ++ e.children.toVector.flatMap(kinkArgs)

/** Where the integer parts jump, as constraints on the argument (F_0324): `floor` and `ceil` at the
 *  integers, `round` at the half-integers, `mod(a, b)` where `a/b` is an integer.  A staircase has
 *  derivative zero between its jumps and none at them, so only `differentiable` asks -- `domain`
 *  does not, they are defined everywhere.  Only an argument that depends on `v` jumps in `v`. */
private def jumpConstraints(e: _Expression, v: _Variable): Vector[Constraint] =
  val here = e match
    case Floor(g)  => Vector(Constraint(g, Requirement.NotInteger))
    case Ceil(g)   => Vector(Constraint(g, Requirement.NotInteger))
    case Round(g)  => Vector(Constraint(g, Requirement.NotHalfInteger))
    // F_0448: a nearest mode at the half-integers, truncation at the non-zero integers; the decimals scaled
    case RoundBy(g, m) => Vector(Constraint(g, roundJumps(m)))
    case r: RoundTo    => Vector(Constraint(r.scaled, roundJumps(r.mode)))
    case Mod(a, b) => Vector(Constraint(Ratio(a, b), Requirement.NotInteger))
    case _         => Vector.empty
  here.filter(c => dependsOn(c.arg, v)) ++ e.children.toVector.flatMap(jumpConstraints(_, v))

/** Where a rounding in `mode` jumps (F_0448). */
private def roundJumps(mode: RoundMode): Requirement =
  if mode.nearest then Requirement.NotHalfInteger else Requirement.NotNonZeroInteger

/** Walks the tree and unions the requirements each node places on its arguments. */
private def collectConstraints(e: _Expression, kind: DomainKind): Vector[Constraint] =
  (own(e, kind) ++ e.children.toVector.flatMap(collectConstraints(_, kind))).distinct

/** The requirements a single node places, ignoring its children. */
private def own(e: _Expression, kind: DomainKind): Vector[Constraint] =
  import Requirement.*
  val real = kind == DomainKind.Real
  e match
    // Over the complex plane a logarithm needs only a non-zero argument; the branch cut is a
    // choice of value, not an absence of one, and `_Complex.logc` makes that choice.
    case Ln(g)         => Vector(Constraint(g, if real then Positive else NonZero))
    case LogBase(g, b) => Vector(Constraint(g, if real then Positive else NonZero),
                                 Constraint(b, if real then Positive else NonZero))

    case Ratio(_, d)   => Vector(Constraint(d, NonZero))
    case Mod(_, b)     => Vector(Constraint(b, NonZero))   // F_0324: a remainder mod zero is undefined

    // A fractional exponent is an even root over the reals; over the complex plane the
    // principal value exists for every base, so only the negative-integer case survives.
    // The exponent is read as the constant it evaluates to (F_0278): `x^(2/3)` arrives as an
    // unfolded `Ratio`, which a literal pattern missed, and `domain` answered the whole line
    // where the library computes a complex value for every negative `x`.  A negative fractional
    // exponent divides by the base, so the base must be positive, not merely non-negative.
    case Power(b, ConstantExponent(n)) if n != n.toInt =>
      if real then Vector(Constraint(b, if n < 0 then Positive else NonNegative))
      else if n < 0 then Vector(Constraint(b, NonZero)) else Vector.empty
    case Power(b, ConstantExponent(n)) if n < 0 => Vector(Constraint(b, NonZero))

    // The Asin convention: these stay symbolic on complex input, so over `Complex` the
    // library computes nothing at all and the honest report is an empty domain.
    // (Scala 3 forbids binding a variable inside a pattern alternative, so these are
    // three separate arms rather than one.)
    case Asin(g) => if real then Vector(Constraint(g, InClosedUnit)) else Vector(Constraint(g, Never))
    case Acos(g) => if real then Vector(Constraint(g, InClosedUnit)) else Vector(Constraint(g, Never))
    case Atan(g) => if real then Vector.empty else Vector(Constraint(g, Never))

    case Tg(g) => Vector(Constraint(g, NotOddMultipleOfHalfPi))
    // F_0436: the reciprocal functions' poles.  They carried none, so `domain(csc(x), x)` was `true` and
    // `integral(csc(x)^2, x, -1, 1)` answered `-2*cot(1)` across the pole at 0.  `g` is a multiple of `pi`
    // exactly where `g - pi/2` is an odd multiple of `pi/2`, which keeps one periodic requirement.
    case Sec(g)  => Vector(Constraint(g, NotOddMultipleOfHalfPi))
    case Csc(g)  => Vector(Constraint(Sum(g, _Number(-math.Pi / 2)), NotOddMultipleOfHalfPi))
    case Cot(g)  => Vector(Constraint(Sum(g, _Number(-math.Pi / 2)), NotOddMultipleOfHalfPi))
    case Csch(g) => Vector(Constraint(g, NonZero))
    case Coth(g) => Vector(Constraint(g, NonZero))

    case _Softplus(_, k) => Vector(Constraint(k, Positive))   // F_0056: the sharpness

    case Gamma(g)      => Vector(Constraint(g, NotNonPositiveInteger))
    case Factorial(g)  => Vector(Constraint(g, NotNonPositiveInteger))
    case LogGamma(g)   => Vector(Constraint(g, NotNonPositiveInteger))

    case _ => Vector.empty


// ── Interval resolution ───────────────────────────────────────────────────────
//
// Only attempted when every constraint argument is a numeric polynomial in `v`. Two
// requirements are deliberately unresolvable: `tan`'s exclusions and the `Gamma` poles are
// both infinite sets, so a finite interval list cannot represent them and the honest answer
// is `None` rather than a truncated approximation.

/** Whether a domain holds on the whole closed interval `[l, r]` (F_0433): through its intervals when they
 *  resolve, and otherwise when the only unresolved constraints are `tan`'s exclusions, each on an argument
 *  linear in `v` whose range over `[l, r]` holds no odd multiple of `pi/2`, and the rest resolve and cover
 *  the interval.  `sec(t)^3` has `tan` in its derivative, so its differentiable domain never resolved, and
 *  `F(b) - F(a)` over `[0, pi/4]` was refused.
 *
 *  @param ds  the domain
 *  @param v   the variable
 *  @param l   the interval's lower end
 *  @param r   the interval's upper end
 *  @param env the environment
 *  @return whether every constraint holds throughout `[l, r]` */
private[leonardo] def holdsOnInterval(ds: DomainSet, v: _Variable, l: Double, r: Double, env: Environment): Boolean =
  def covers(is: Vector[Interval]): Boolean = is.exists(i => i.contains(l) && i.contains(r))
  ds.intervals match
    case Some(is) => covers(is)
    case None =>
      val (periodic, rest) = ds.constraints.partition(_.req == Requirement.NotOddMultipleOfHalfPi)
      def clear(c: Constraint): Boolean =
        def at(x: Double): Option[Double] = c.arg.eval(env.withBinding(v.variable, _Number(x))) match
          case Right(_Number(y)) if y.isFinite => Some(y)
          case _                               => None
        linearSlope(c.arg, v)(using Tier(false)).isDefined && (for p <- at(l); q <- at(r) yield
          val (lo, hi) = (math.min(p, q), math.max(p, q))
          // the odd multiples (k + 1/2)pi with lo <= (k + 1/2)pi <= hi, with a margin of rounding at each end
          val margin = 1e-12 * math.max(1.0, math.max(math.abs(lo), math.abs(hi)))
          math.ceil((lo - margin) / math.Pi - 0.5) > math.floor((hi + margin) / math.Pi - 0.5)).contains(true)
      periodic.nonEmpty && periodic.forall(clear) && resolveIntervals(rest, v, env).exists(covers)

/** Intersects the interval form of every constraint, or `None` if any cannot be resolved. */
private def resolveIntervals(cs: Vector[Constraint], v: _Variable,
                             env: Environment): Option[Vector[Interval]] =
  if cs.isEmpty then Some(Vector(Interval.All))
  else
    val each = cs.map(c => intervalsFor(c, v, env))
    if each.exists(_.isEmpty) then None
    else Some(each.flatten.foldLeft(Vector(Interval.All))(intersectSets))

/** An exponent free of every name, read as the real number it evaluates to. */
private object ConstantExponent:
  def unapply(k: _Expression): Option[Double] =
    if k.freeVars.nonEmpty then None
    else k.eval(new Environment()) match
      case Right(_Number(d)) if d.isFinite => Some(d)
      case _                               => None

/** The real intervals on which one constraint holds.  `abs(g)` is read through `g` (F_0278):
 *  `abs(g) != 0` and `abs(g) > 0` are `g != 0`, and `abs(g) >= 0` always holds — the kink of `abs`
 *  never resolved to intervals before, so `differentiable(x*abs(x), x)` could not be examined. */
private def intervalsFor(c: Constraint, v: _Variable,
                         env: Environment): Option[Vector[Interval]] =
  import Requirement.*
  c match
    case Constraint(Abs(g), NonZero | Positive) => intervalsFor(Constraint(g, NonZero), v, env)
    case Constraint(Abs(_), NonNegative)        => Some(Vector(Interval.All))
    case _                                      => plainIntervalsFor(c, v, env)

/** [[intervalsFor]] for an argument read as it stands.  Each requirement is a condition on a **sign**:
 *  `-1 <= g <= 1` is `g + 1 >= 0` and `g - 1 <= 0`, whose charts are intersected — the cut points are
 *  where `g` crosses each threshold, not where it is zero (cutting at the roots of `g` reports
 *  `asin(x)` as defined on the whole line). */
private def plainIntervalsFor(c: Constraint, v: _Variable,
                              env: Environment): Option[Vector[Interval]] =
  import Requirement.*
  c.req match
    case Never                                     => Some(Vector.empty)
    case NotOddMultipleOfHalfPi | NotNonPositiveInteger | NotInteger | NotHalfInteger | NotNonZeroInteger =>
      None   // infinite exclusion set
    case Positive    => signIntervals(c.arg, v, env, _ > 0)
    case NonNegative => signIntervals(c.arg, v, env, _ >= 0)
    case NonZero     => signIntervals(c.arg, v, env, _ != 0)
    case InClosedUnit =>
      for
        above <- signIntervals(Sum(c.arg, _Number(1.0)), v, env, _ >= 0)
        below <- signIntervals(Sum(c.arg, _Number(-1.0)), v, env, _ <= 0)
      yield intersectSets(above, below)

/** The intervals where the sign of a numeric polynomial `f` in `v` satisfies `holds`, by the sign
 *  chart of its written factors ([[factoredIn]], F_0351).
 *
 *  **A cut point is a zero of `f`, so it belongs exactly when `holds(0)`.**  Its membership used to
 *  be decided by evaluating the polynomial at the computed root, which is `4·10⁻¹⁶` there and not
 *  `0`: `domain(1/(x^2 - 2), x)` put both poles back and answered `true`, and `ln(x^2 - 2)` kept one
 *  end closed (F_0353).  The roots come from each written factor alone, at its own scale (F_0121), a
 *  repeated one from its square-free part (F_0278, the 2.5 rule).
 */
private def signIntervals(f: _Expression, v: _Variable, env: Environment,
                          holds: Int => Boolean): Option[Vector[Interval]] =
  factoredIn(f, v, env).filter(_.isPolynomial).map { fd =>
    val cuts = fd.cuts.map(_.at)
    val open = (0 to cuts.size).toVector.filter(i => holds(fd.intervalSign(i))).map { i =>
      Interval(if i == 0 then Double.NegativeInfinity else cuts(i - 1), false,
               if i == cuts.size then Double.PositiveInfinity else cuts(i), false)
    }
    val points = if holds(0) then cuts.map(r => Interval(r, true, r, true)) else Vector.empty
    merge(open ++ points)
  }

/** Intersects two interval sets: every pairwise overlap, coalesced. */
private def intersectSets(a: Vector[Interval], b: Vector[Interval]): Vector[Interval] =
  merge(b.foldLeft(Vector.empty[Interval])((acc, i) => acc ++ intersect(a, i)))

/** Intersects an interval list with one more interval. */
private def intersect(acc: Vector[Interval], i: Interval): Vector[Interval] =
  acc.map { a =>
    val (lo, loIncl) =
      if i.lo > a.lo then (i.lo, i.loIncl)
      else if i.lo < a.lo then (a.lo, a.loIncl)
      else (a.lo, a.loIncl && i.loIncl)
    val (hi, hiIncl) =
      if i.hi < a.hi then (i.hi, i.hiIncl)
      else if i.hi > a.hi then (a.hi, a.hiIncl)
      else (a.hi, a.hiIncl && i.hiIncl)
    Interval(lo, loIncl, hi, hiIncl)
  }.filterNot(_.isEmpty)

/** Sorts and coalesces intervals that touch or overlap. */
private def merge(is: Vector[Interval]): Vector[Interval] =
  val sorted = is.filterNot(_.isEmpty).sortBy(i => (i.lo, !i.loIncl))
  sorted.foldLeft(Vector.empty[Interval]) { (acc, i) =>
    acc.lastOption match
      case Some(p) if i.lo < p.hi || (i.lo == p.hi && (i.loIncl || p.hiIncl)) =>
        val hiIncl = if i.hi > p.hi then i.hiIncl else if i.hi < p.hi then p.hiIncl else p.hiIncl || i.hiIncl
        acc.init :+ Interval(p.lo, p.loIncl, math.max(p.hi, i.hi), hiIncl)
      case _ => acc :+ i
  }
