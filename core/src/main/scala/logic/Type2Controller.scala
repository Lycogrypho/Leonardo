package it.grypho.scala.leonardo
package logic

import core.*


/** An interval type-2 fuzzy set of a [[Type2Variable]] (F_0418): the footprint of uncertainty between an upper
 *  membership function and a lower one, scaled to `lowerHeight`.  At `x` the degree is the interval
 *  `[lowerHeight · lower(x), upper(x)]`, which must be ordered (the lower curve under the upper one).
 *
 *  @param name        the term's name, unique within its variable
 *  @param upper       the upper membership function
 *  @param lower       the lower membership function, before scaling
 *  @param lowerHeight the lower function's height, in `(0, 1]`
 */
final case class Type2Term(name: String, upper: MembershipFunction, lower: MembershipFunction, lowerHeight: Double):
  /** The degree interval at `x`, each end as the prompt carries a degree. */
  def degrees(x: Double): (Double, Double) = (carried(lowerHeight * lower(x)), carried(upper(x)))


/** A crisp quantity read through interval type-2 fuzzy sets (F_0418).
 *
 *  @param name  the variable's name
 *  @param lo    the universe's lower end
 *  @param hi    the universe's upper end, `lo < hi`, both finite
 *  @param terms its fuzzy sets
 */
final case class Type2Variable(name: String, lo: Double, hi: Double, terms: Vector[Type2Term])


/** An output of a [[Type2Controller]], with the value it answers when none of its rules fires.
 *
 *  @param variable the output's universe and terms (a Sugeno controller reads only the name)
 *  @param default  the answer when no rule for this output fires, or `None` to decline then
 */
final case class Type2Output(variable: Type2Variable, default: Option[Double])


/** Why an interval type-2 controller was not built or a step not taken (F_0418). */
enum Type2Failure:
  /** What a type-1 controller over the upper curves refuses: names, universes, curves, weights, budget. */
  case Structure(failure: FuzzyFailure)
  /** A lower curve whose parameters define no curve. */
  case InvalidLowerCurve(variable: String, term: String, reason: String)
  /** A lower height outside `(0, 1]`. */
  case InvalidHeight(variable: String, term: String, height: Double)
  /** A lower degree above the upper one at `x`: on an output's grid at construction, at an input during a step. */
  case NotNested(variable: String, term: String, x: Double)
  /** Type reduction here is the centroid's (Karnik–Mendel); a Mamdani controller naming another defuzzifier is
   *  refused rather than answered by a different one. */
  case NotCentroid(method: DefuzzMethod)

  /** The reason in words. */
  def message: String = this match
    case Structure(f)               => f.message
    case InvalidLowerCurve(v, t, r) => s"the lower curve of $v is $t is invalid: $r"
    case InvalidHeight(v, t, h)     => s"the lower height of $v is $t is $h, outside (0, 1]"
    case NotNested(v, t, x)         => s"the lower curve of $v is $t lies above the upper one at $x"
    case NotCentroid(m)             => s"interval type-2 reduction is a centroid, so Mamdani with ${m.word} is not offered"


/** The connectives as the prompt's `And`/`Or` evaluate them (F_0326), shared by both controllers: the zero
 *  decides and the unit leaves the other degree, exactly, before the kernel is asked. */
private[logic] final class PromptConnectives(semantics: LogicSemantics):
  private val tnorm   = kleeneAnd(semantics)
  private val tconorm = kleeneOr(semantics)

  def and(a: Double, b: Double): Double =
    if a == 0.0 || b == 0.0 then 0.0 else if a == 1.0 then b else if b == 1.0 then a else carried(tnorm(a, b))

  def or(a: Double, b: Double): Double =
    if a == 1.0 || b == 1.0 then 1.0 else if a == 0.0 then b else if b == 0.0 then a else carried(tconorm(a, b))


/** The internal antecedent of a type-2 rule, its names resolved. */
private[logic] enum Firing2:
  case Leaf(input: Int, variable: String, term: Type2Term)
  case Neg(a: Firing2)
  case Conj(a: Firing2, b: Firing2)
  case Disj(a: Firing2, b: Firing2)
  case Conc(a: Firing2)
  case Dil(a: Firing2)


/** The type-reduced interval `[yl, yr]` of points `xs` (ascending) with weights ranging over `[lo(i), hi(i)]`:
 *  the least and greatest weighted average (F_0418).  Each extreme takes the upper weights on one side of a
 *  switch point and the lower ones on the other, the Karnik–Mendel characterisation; here the `n + 1` switch
 *  points are enumerated, which finds exactly the switch point KM's iteration converges to.  The two sides are
 *  summed from their own ends, never as a total minus a prefix.
 *
 *  @return the interval, or `None` when every upper weight is zero
 */
private[logic] def karnikMendel(xs: Array[Double], lo: Array[Double], hi: Array[Double]): Option[(Double, Double)] =
  val n = xs.length
  // left(k) sums the first k points, right(k) the points from k on
  def left(w: Array[Double], weighted: Boolean): Array[Double] =
    val s = new Array[Double](n + 1)
    for i <- 0 until n do s(i + 1) = s(i) + (if weighted then xs(i) * w(i) else w(i))
    s
  def right(w: Array[Double], weighted: Boolean): Array[Double] =
    val s = new Array[Double](n + 1)
    for i <- n - 1 to 0 by -1 do s(i) = s(i + 1) + (if weighted then xs(i) * w(i) else w(i))
    s
  val (hiL, hiXL, loL, loXL) = (left(hi, false), left(hi, true), left(lo, false), left(lo, true))
  val (hiR, hiXR, loR, loXR) = (right(hi, false), right(hi, true), right(lo, false), right(lo, true))
  Option.when(hiL(n) > 0.0) {
    def extreme(num: Int => Double, den: Int => Double, better: (Double, Double) => Boolean): Double =
      (0 to n).iterator.filter(k => den(k) > 0.0).map(k => num(k) / den(k)).reduce((a, b) => if better(b, a) then b else a)
    val yl = extreme(k => hiXL(k) + loXR(k), k => hiL(k) + loR(k), _ < _)
    val yr = extreme(k => loXL(k) + hiXR(k), k => loL(k) + hiR(k), _ > _)
    (yl, yr)
  }


/** An interval type-2 fuzzy controller (F_0418): F_0415's controller over sets whose membership is a band.
 *
 *  A rule fires over an interval: the t-norm and t-conorm act on each end, `not` swaps them, the hedges and the
 *  weight act on both.  The fired sets are type-reduced to an interval `[yl, yr]` by [[karnikMendel]] -- a Mamdani
 *  controller over its output's grid with the aggregated lower and upper degrees, a Sugeno one over the rules'
 *  crisp conclusions with their firing intervals (centre of sets) -- and [[step]] answers its midpoint.  When
 *  every lower curve equals its upper one the interval closes and the answer is the type-1 controller's, up to
 *  summation order.  Library-only; built by [[type2Controller]].
 *
 *  @param inputs    the input variables, in the order a step takes them
 *  @param outputs   the outputs, in the order a step answers them
 *  @param rules     the rule base
 *  @param inference Mamdani (centroid only) or Sugeno
 *  @param semantics the t-norm family
 */
final class Type2Controller private[logic] (
    val inputs:    Vector[Type2Variable],
    val outputs:   Vector[Type2Output],
    val rules:     Vector[FuzzyRule],
    val inference: FuzzyInference,
    val semantics: LogicSemantics,
    firings:       Vector[Firing2],
    outputOf:      Vector[Int],
    concluded:     Vector[Option[Type2Term]]
):
  private val connectives = PromptConnectives(semantics)
  import connectives.{and, or}

  private val grids: Vector[Array[Double]] = inference match
    case FuzzyInference.Mamdani(_, n) => outputs.map(o => defuzzGrid(o.variable.lo, o.variable.hi, n).toArray)
    case FuzzyInference.Sugeno        => outputs.map(_ => Array.emptyDoubleArray)

  private val byOutput: Vector[Vector[Int]] = outputs.indices.toVector.map(k => rules.indices.toVector.filter(outputOf(_) == k))

  // Each Mamdani rule's conclusion tabulated on its grid once: (lower degrees, upper degrees).
  private val tables: Vector[(Array[Double], Array[Double])] =
    concluded.indices.toVector.map { r =>
      concluded(r).fold((Array.emptyDoubleArray, Array.emptyDoubleArray)) { t =>
        val ds = grids(outputOf(r)).map(t.degrees)
        (ds.map(_._1), ds.map(_._2))
      }
    }

  private def fire(f: Firing2, xs: Vector[Double]): Either[Type2Failure, (Double, Double)] = f match
    case Firing2.Leaf(i, v, t) =>
      val (l, u) = t.degrees(xs(i))
      if l > u then Left(Type2Failure.NotNested(v, t.name, xs(i))) else Right((l, u))
    case Firing2.Neg(a)     => fire(a, xs).map((l, u) => (carried(kleeneNot(u)), carried(kleeneNot(l))))
    case Firing2.Conj(a, b) => fire(a, xs).flatMap(p => fire(b, xs).map(q => (and(p._1, q._1), and(p._2, q._2))))
    case Firing2.Disj(a, b) => fire(a, xs).flatMap(p => fire(b, xs).map(q => (or(p._1, q._1), or(p._2, q._2))))
    case Firing2.Conc(a)    => fire(a, xs).map((l, u) => (carried(l * l), carried(u * u)))
    case Firing2.Dil(a)     => fire(a, xs).map((l, u) => (carried(math.sqrt(l)), carried(math.sqrt(u))))

  /** Each rule's firing interval at `xs`: its antecedent's degree interval times its weight.
   *  @param xs one value per input, in [[inputs]]' order
   *  @return the intervals in the rules' order, or why the inputs were refused
   */
  def firingIntervals(xs: Vector[Double]): Either[Type2Failure, Vector[(Double, Double)]] =
    if xs.size != inputs.size then Left(Type2Failure.Structure(FuzzyFailure.WrongInputCount(inputs.size, xs.size)))
    else xs.indexWhere(!_.isFinite) match
      case i if i >= 0 => Left(Type2Failure.Structure(FuzzyFailure.NonFiniteInput(i)))
      case _ =>
        rules.indices.foldLeft[Either[Type2Failure, Vector[(Double, Double)]]](Right(Vector.empty)) { (acc, r) =>
          acc.flatMap(done => fire(firings(r), xs).map((l, u) =>
            done :+ (carried(l * rules(r).weight), carried(u * rules(r).weight))))
        }

  /** The type-reduced interval `[yl, yr]` of each output at `xs`; an output none of whose rules fired answers its
   *  default as a point, or the step declines `NoRuleFired`.
   *  @param xs one value per input, in [[inputs]]' order
   *  @return one interval per output, in [[outputs]]' order, or why there is none
   */
  def typeReduced(xs: Vector[Double]): Either[Type2Failure, Vector[(Double, Double)]] =
    firingIntervals(xs).flatMap { fs =>
      outputs.indices.foldLeft[Either[Type2Failure, Vector[(Double, Double)]]](Right(Vector.empty)) { (acc, k) =>
        acc.flatMap { done =>
          val fired = byOutput(k).filter(r => fs(r)._2 > 0.0)
          val answer: Either[Type2Failure, Option[(Double, Double)]] = if fired.isEmpty then Right(None) else inference match
            case FuzzyInference.Mamdani(_, _) => Right(mamdani(k, fired, fs))
            case FuzzyInference.Sugeno        => sugeno(k, fired, fs, xs)
          answer.flatMap(_.orElse(outputs(k).default.map(d => (d, d)))
            .toRight(Type2Failure.Structure(FuzzyFailure.NoRuleFired(outputs(k).variable.name)))).map(done :+ _)
        }
      }
    }

  /** One step: the midpoint of each output's type-reduced interval at `xs`.
   *  @param xs one value per input, in [[inputs]]' order
   *  @return one value per output, in [[outputs]]' order, or why there is none
   */
  def step(xs: Vector[Double]): Either[Type2Failure, Vector[Double]] =
    typeReduced(xs).map(_.map((l, r) => (l + r) / 2))

  private def mamdani(k: Int, fired: Vector[Int], fs: Vector[(Double, Double)]): Option[(Double, Double)] =
    val grid  = grids(k)
    val lower = new Array[Double](grid.length)
    val upper = new Array[Double](grid.length)
    for i <- grid.indices do
      lower(i) = fired.map(r => and(tables(r)._1(i), fs(r)._1)).reduceLeft(or)
      upper(i) = fired.map(r => and(tables(r)._2(i), fs(r)._2)).reduceLeft(or)
    karnikMendel(grid, lower, upper)

  // a conclusion or an interval that is not finite at the inputs is declined, as a non-finite input is (F_0463)
  private def sugeno(k: Int, fired: Vector[Int], fs: Vector[(Double, Double)], xs: Vector[Double])
      : Either[Type2Failure, Option[(Double, Double)]] =
    val zs = fired.map(r => (r, sugenoValueAt(rules(r).consequent, xs)))
    zs.collectFirst { case (r, z) if !z.isFinite => r } match
      case Some(r) => Left(Type2Failure.Structure(FuzzyFailure.NonFinite(s"the conclusion of rule $r at this input")))
      case None =>
        val points  = zs.map((r, z) => (z, fs(r))).sortBy(_._1)
        val reduced = karnikMendel(points.map(_._1).toArray, points.map(_._2._1).toArray, points.map(_._2._2).toArray)
        if reduced.forall((l, h) => l.isFinite && h.isFinite) then Right(reduced)
        else Left(Type2Failure.Structure(FuzzyFailure.NonFinite(s"the answer for ${outputs(k).variable.name}")))


/** Builds a [[Type2Controller]] under `env`'s semantics and budgets (F_0418).
 *
 *  @param inputs    the input variables, in the order a step takes them
 *  @param outputs   the outputs, in the order a step answers them
 *  @param rules     the rule base
 *  @param inference Mamdani (centroid) or Sugeno
 *  @param env       the t-norm family and the budget (`Limit.MaxFuzzyWork`)
 *  @return the controller, or the first thing wrong with the description
 */
def type2Controller(
    inputs:    Vector[Type2Variable],
    outputs:   Vector[Type2Output],
    rules:     Vector[FuzzyRule],
    inference: FuzzyInference,
    env:       Environment
): Either[Type2Failure, Type2Controller] =
  type2Controller(inputs, outputs, rules, inference, env.semantics, env.limits)


/** Builds a [[Type2Controller]] (F_0418).  Everything a type-1 controller over the upper curves would check is
 *  checked by [[fuzzyController]], whose step costs half a type-2 step's, so it is charged twice against
 *  `Limit.MaxFuzzyWork` beside the nesting walk, one unit per output term per grid point (F_0463); then the lower
 *  curves, their heights and, on each Mamdani output's grid, the nesting.
 *  An input's nesting is checked where a step reads it.
 *
 *  @param inputs    the input variables, in the order a step takes them
 *  @param outputs   the outputs, in the order a step answers them
 *  @param rules     the rule base
 *  @param inference Mamdani (centroid) or Sugeno
 *  @param semantics the t-norm family
 *  @param limits    the budgets
 *  @return the controller, or the first thing wrong with the description
 */
def type2Controller(
    inputs:    Vector[Type2Variable],
    outputs:   Vector[Type2Output],
    rules:     Vector[FuzzyRule],
    inference: FuzzyInference,
    semantics: LogicSemantics,
    limits:    Limits
): Either[Type2Failure, Type2Controller] =
  import Type2Failure.*
  def upper(v: Type2Variable) = LinguisticVariable(v.name, v.lo, v.hi, v.terms.map(t => FuzzyTerm(t.name, t.upper)))
  val limit = limits(Limit.MaxFuzzyWork)
  val (mamdani, centroid) = inference match
    case FuzzyInference.Mamdani(m, _) => (true, Option.when(m != DefuzzMethod.Centroid)(NotCentroid(m)))
    case FuzzyInference.Sugeno        => (false, None)

  def lowerProblem(v: Type2Variable): Option[Type2Failure] =
    v.terms.iterator.map { t =>
      if !(t.lowerHeight > 0.0 && t.lowerHeight <= 1.0) then Some(InvalidHeight(v.name, t.name, t.lowerHeight))
      else t.lower.problem.map(InvalidLowerCurve(v.name, t.name, _))
    }.collectFirst { case Some(f) => f }

  def nesting(v: Type2Variable, grid: Vector[Double]): Option[Type2Failure] =
    v.terms.iterator.flatMap(t => grid.iterator.filter { x => val (l, u) = t.degrees(x); l > u }.map(NotNested(v.name, t.name, _)))
      .nextOption()

  // run only once the budget has passed (F_0463): the nesting walks each Mamdani output's whole grid
  def typeTwo: Option[Type2Failure] = centroid
    .orElse(inputs.iterator.map(lowerProblem).collectFirst { case Some(f) => f })
    .orElse(if !mamdani then None else outputs.iterator.map(o => lowerProblem(o.variable)).collectFirst { case Some(f) => f })
    .orElse(inference match
      case FuzzyInference.Mamdani(_, n) =>
        outputs.iterator.map(o => nesting(o.variable, defuzzGrid(o.variable.lo, o.variable.hi, n))).collectFirst { case Some(f) => f }
      case FuzzyInference.Sugeno => None)

  // the nesting check costs one unit per output term per grid point, charged before the type-1 work (F_0463)
  val nestingWork: Long = inference match
    case FuzzyInference.Mamdani(_, n) if n >= 2 => outputs.map(_.variable.terms.size.toLong).sum * n
    case _                                      => 0L

  // the type-1 run gets half of what the nesting check leaves, and at least one unit (withLimit needs one, F_0505):
  // its structural checks then still come first, and its budget refusal reports the true cost (F_0513).  When the
  // nesting check leaves under two units, a type-1 run that costs one may still pass, at most two units over.
  val typeOneBudget = math.max(1L, (limit - math.min(nestingWork, limit)) / 2)
  fuzzyController(inputs.map(upper), outputs.map(o => FuzzyOutput(upper(o.variable), o.default)), rules, inference,
      semantics, limits.withLimit(Limit.MaxFuzzyWork, typeOneBudget))
    .left.map {
      case FuzzyFailure.TooLarge(work, _) => Structure(FuzzyFailure.TooLarge(2 * work + nestingWork, limit))
      case f                              => Structure(f)
    }
    .flatMap(_ => typeTwo.toLeft(()))
    .map { _ =>
      // every name is known now: fuzzyController resolved each one
      val termOf = (for (v, i) <- inputs.zipWithIndex; t <- v.terms yield (v.name, t.name) -> (i, t)).toMap
      def resolve(a: Antecedent): Firing2 = a match
        case Antecedent.Is(v, t)          => val (i, term) = termOf((v, t)); Firing2.Leaf(i, v, term)
        case Antecedent.Negation(x)       => Firing2.Neg(resolve(x))
        case Antecedent.Concentrated(x)   => Firing2.Conc(resolve(x))
        case Antecedent.Dilated(x)        => Firing2.Dil(resolve(x))
        case Antecedent.Conjunction(x, y) => Firing2.Conj(resolve(x), resolve(y))
        case Antecedent.Disjunction(x, y) => Firing2.Disj(resolve(x), resolve(y))
      val outputOf = rules.map(r => outputs.indexWhere(_.variable.name == r.consequent.output))
      val concluded = rules.indices.toVector.map(r => rules(r).consequent match
        case Consequent.Term(_, t) => outputs(outputOf(r)).variable.terms.find(_.name == t)
        case _                     => None)
      new Type2Controller(inputs, outputs, rules, inference, semantics, rules.map(r => resolve(r.antecedent)),
        outputOf, concluded)
    }
