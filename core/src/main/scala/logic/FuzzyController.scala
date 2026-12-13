package it.grypho.scala.leonardo
package logic

import core.*


/** A membership function of a [[FuzzyTerm]] (F_0415): the four curves the prompt's `trimf`, `trapmf`,
 *  `gaussmf` and `sigmf` compute, through the same arithmetic ([[Curves]]).
 */
enum MembershipFunction:
  /** `trimf`: feet `a`, `c`, apex `b`, with `a <= b <= c`. */
  case Triangular(a: Double, b: Double, c: Double)
  /** `trapmf`: feet `a`, `d`, shoulders `b`, `c`, with `a <= b <= c <= d`. */
  case Trapezoidal(a: Double, b: Double, c: Double, d: Double)
  /** `gaussmf`: centre `mean`, positive `sigma`. */
  case Gaussian(mean: Double, sigma: Double)
  /** `sigmf`: `slope` (positive opens to the right) and the inflection point `centre`. */
  case Sigmoid(slope: Double, centre: Double)

  /** The degree of `x`, the prompt's curve exactly.
   *  @param x the crisp input
   *  @return the membership degree, in `[0, 1]`
   */
  def apply(x: Double): Double = this match
    case Triangular(a, b, c)     => Curves.triangle(x, a, b, c)
    case Trapezoidal(a, b, c, d) => Curves.trapezoid(x, a, b, c, d)
    case Gaussian(m, s)          => Curves.gaussian(x, m, s)
    case Sigmoid(a, c)           => Curves.sigmoid(x, a, c)

  /** Why the parameters define no curve, or `None` when they do: each finite, and the curve's own order. */
  private[logic] def problem: Option[String] =
    val (params, ok, rule) = this match
      case Triangular(a, b, c)     => (List(a, b, c), Curves.triangleValid(a, b, c), "a <= b <= c")
      case Trapezoidal(a, b, c, d) => (List(a, b, c, d), Curves.trapezoidValid(a, b, c, d), "a <= b <= c <= d")
      case Gaussian(m, s)          => (List(m, s), Curves.gaussianValid(s), "sigma > 0")
      case Sigmoid(a, c)           => (List(a, c), true, "")
    if !params.forall(_.isFinite) then Some("a parameter is not finite")
    else Option.when(!ok)(s"the parameters must satisfy $rule")


/** A named fuzzy set of a [[LinguisticVariable]]: `"cold"` with its curve.
 *  @param name     the term's name, unique within its variable
 *  @param function its membership function
 */
final case class FuzzyTerm(name: String, function: MembershipFunction)


/** A crisp quantity read through named fuzzy sets.
 *
 *  @param name  the variable's name, unique among the controller's inputs and among its outputs
 *  @param lo    the universe's lower end; for an output of a Mamdani controller, where its grid starts
 *  @param hi    the universe's upper end, `lo < hi`, both finite
 *  @param terms its fuzzy sets
 */
final case class LinguisticVariable(name: String, lo: Double, hi: Double, terms: Vector[FuzzyTerm])


/** An output of a [[FuzzyController]], with the value it answers when none of its rules fires (F_0415
 *  Decision B: a declared default, else the step declines `NoRuleFired`).
 *
 *  @param variable the output's universe and terms (a Sugeno controller reads only the name)
 *  @param default  the answer when no rule for this output fires, or `None` to decline then
 */
final case class FuzzyOutput(variable: LinguisticVariable, default: Option[Double] = None)


/** The condition of a [[FuzzyRule]], over the inputs' terms.  The names are not `And`/`Or`/`Not`, which are
 *  this package's connective nodes.
 */
enum Antecedent:
  /** `variable is term`: the term's degree at the input. */
  case Is(variable: String, term: String)
  /** `not a`: `1 - a`, every semantics' negation. */
  case Negation(a: Antecedent)
  /** `a and b`: the semantics' t-norm. */
  case Conjunction(a: Antecedent, b: Antecedent)
  /** `a or b`: the semantics' t-conorm. */
  case Disjunction(a: Antecedent, b: Antecedent)
  /** The hedge `very a`, `a²`. */
  case Concentrated(a: Antecedent)
  /** The hedge `somewhat a`, `√a`. */
  case Dilated(a: Antecedent)


/** What a [[FuzzyRule]] concludes about one output.  A controller's rules are all Mamdani or all Sugeno
 *  (F_0415 Decision A: Mamdani, and Sugeno of order zero and one).
 */
enum Consequent:
  /** Mamdani: `output is term`, the term clipped (or scaled) by the rule's strength. */
  case Term(output: String, term: String)
  /** Sugeno of order zero: the output is the constant `value`. */
  case Constant(output: String, value: Double)
  /** Sugeno of order one: the output is `Σ coefficients(i)·input(i) + constant`, one coefficient per input. */
  case Linear(output: String, coefficients: Vector[Double], constant: Double)

  /** The output this consequent concludes about. */
  def output: String


/** One rule: `if antecedent then consequent`, its strength scaled by `weight`.
 *  @param antecedent the condition
 *  @param consequent the conclusion
 *  @param weight     the rule's weight, in `(0, 1]`
 */
final case class FuzzyRule(antecedent: Antecedent, consequent: Consequent, weight: Double = 1.0)


/** How a [[FuzzyController]] turns fired rules into a number. */
enum FuzzyInference:
  /** Implication by the t-norm (clipping under `MinMax`, scaling under `Product`), aggregation by the
   *  t-conorm on the output's grid of `samples` points, then the named defuzzifier. */
  case Mamdani(method: DefuzzMethod, samples: Int = DefaultDefuzzSamples)
  /** The firing-weighted average of the rules' crisp conclusions. */
  case Sugeno


/** Why a fuzzy controller was not built or a step not taken (F_0415). */
enum FuzzyFailure:
  /** The controller has no inputs, no outputs or no rules. */
  case Empty(what: String)
  /** Two inputs, two outputs or two terms of one variable share a name. */
  case DuplicateName(name: String)
  /** A universe is not `lo < hi` with both finite. */
  case InvalidUniverse(variable: String, lo: Double, hi: Double)
  /** A term's curve has invalid parameters. */
  case InvalidCurve(variable: String, term: String, reason: String)
  /** A rule names an input or output that does not exist. */
  case UnknownVariable(rule: Int, name: String)
  /** A rule names a term its variable does not have. */
  case UnknownTerm(rule: Int, variable: String, term: String)
  /** A rule's weight is outside `(0, 1]`. */
  case InvalidWeight(rule: Int, weight: Double)
  /** A Mamdani consequent on a Sugeno controller, or the reverse. */
  case WrongConsequent(rule: Int, inference: String)
  /** A Sugeno order-one consequent with another number of coefficients than inputs. */
  case WrongCoefficientCount(rule: Int, expected: Int, actual: Int)
  /** A consequent's or a default's number is not finite. */
  case NonFinite(where: String)
  /** A Mamdani grid with fewer than two samples. */
  case InvalidSamples(samples: Int)
  /** An antecedent nested deeper than `core.MaxExpressionDepth`. */
  case TooDeep(rule: Int)
  /** A step's work is past [[core.Limit.MaxFuzzyWork]]. */
  case TooLarge(work: Long, limit: Long)
  /** A step was given another number of inputs than the controller has. */
  case WrongInputCount(expected: Int, actual: Int)
  /** A step's input is not finite. */
  case NonFiniteInput(index: Int)
  /** No rule for this output fired and it declares no default. */
  case NoRuleFired(output: String)

  /** The reason in words. */
  def message: String = this match
    case Empty(what)                       => s"the controller has no $what"
    case DuplicateName(name)               => s"the name $name is used twice"
    case InvalidUniverse(v, lo, hi)        => s"the universe of $v must be finite with lo < hi, not [$lo, $hi]"
    case InvalidCurve(v, t, reason)        => s"the curve of $v is $t is invalid: $reason"
    case UnknownVariable(r, n)             => s"rule $r names $n, which is no variable of the controller"
    case UnknownTerm(r, v, t)              => s"rule $r names the term $t, which $v does not have"
    case InvalidWeight(r, w)               => s"rule $r has the weight $w, outside (0, 1]"
    case WrongConsequent(r, inference)     => s"rule $r does not conclude as a $inference rule does"
    case WrongCoefficientCount(r, e, a)    => s"rule $r has $a coefficients for $e inputs"
    case NonFinite(where)                  => s"$where is not finite"
    case InvalidSamples(n)                 => s"the output grid needs at least 2 samples, not $n"
    case TooDeep(r)                        => s"rule $r is nested deeper than $MaxExpressionDepth"
    case TooLarge(work, limit)             => s"a step costs $work units, past the budget of $limit"
    case WrongInputCount(e, a)             => s"the controller has $e inputs, not $a"
    case NonFiniteInput(i)                 => s"input $i is not finite"
    case NoRuleFired(output)               => s"no rule for $output fired and it declares no default"


/** A Sugeno conclusion's value at the inputs `xs` (F_0463, shared by both controllers); a Mamdani term, refused at
 *  construction, reads `0`. */
private[logic] def sugenoValueAt(c: Consequent, xs: Vector[Double]): Double = c match
  case Consequent.Constant(_, v)    => v
  case Consequent.Linear(_, cs, c0) => cs.indices.map(i => cs(i) * xs(i)).sum + c0
  case Consequent.Term(_, _)        => 0.0


/** The internal antecedent, its names resolved to an input index and a curve. */
private[logic] enum Firing:
  case Leaf(input: Int, function: MembershipFunction)
  case Neg(a: Firing)
  case Conj(a: Firing, b: Firing)
  case Disj(a: Firing, b: Firing)
  case Conc(a: Firing)
  case Dil(a: Firing)


/** A rule resolved: its firing tree, the output's index, its weight and its conclusion. */
private[logic] final case class Resolved(firing: Firing, output: Int, weight: Double, conclusion: Consequent,
                                  term: Option[MembershipFunction])


/** A degree as the prompt carries it: `core._Truth.of` clamps into `[0, 1]`, and a zero of either sign
 *  reads back as `0`, so the controller and the `defuzz` expression it must agree with see the same number. */
private def carried(d: Double): Double =
  if d <= 0.0 then 0.0 else if d > 1.0 then 1.0 else d


/** A fuzzy controller (F_0415): a rule base mapping numeric inputs to numeric outputs, one [[step]] per
 *  sample, with no expression built.  Library-only; built by [[fuzzyController]], which validates everything
 *  a step reads, so a step can fail only on its inputs or on an output with no fired rule and no default.
 *
 *  **It agrees with the prompt to the bit**: a Mamdani step is the `defuzz` of
 *  `(term₁ and truth(α₁)) or (term₂ and truth(α₂)) …` over the output's universe, and the firing strength
 *  `αᵣ` is the antecedent written with `trimf`, `and`, `or`, `not`, `very`, `somewhat` at the inputs, times
 *  the weight: the same curves ([[Curves]]), the same t-norm kernels, the same grid and the same reduction.
 *
 *  @param inputs    the input variables, in the order a step takes them
 *  @param outputs   the outputs, in the order a step answers them
 *  @param rules     the rule base
 *  @param inference Mamdani or Sugeno
 *  @param semantics the t-norm family
 */
final class FuzzyController private[logic] (
    val inputs:    Vector[LinguisticVariable],
    val outputs:   Vector[FuzzyOutput],
    val rules:     Vector[FuzzyRule],
    val inference: FuzzyInference,
    val semantics: LogicSemantics,
    resolved:      Vector[Resolved]
):
  // The connectives as the prompt's `And`/`Or` evaluate them (F_0326): the zero decides and the unit leaves the
  // other degree, exactly, before the kernel is asked -- under Lukasiewicz `max(0, a + 1 - 1)` is not always `a`.
  // Shared with the interval type-2 controller (F_0418).
  private val connectives = PromptConnectives(semantics)
  import connectives.{and, or}

  /** The output grids of a Mamdani controller, computed once. */
  private val grids: Vector[Vector[Double]] = inference match
    case FuzzyInference.Mamdani(_, n) => outputs.map(o => defuzzGrid(o.variable.lo, o.variable.hi, n))
    case FuzzyInference.Sugeno        => outputs.map(_ => Vector.empty)

  /** Each output's rules, in the rules' order. */
  private val byOutput: Array[Array[Int]] =
    outputs.indices.map(k => resolved.indices.filter(r => resolved(r).output == k).toArray).toArray

  /** Each Mamdani rule's consequent tabulated on its output's grid, once: a step then reads the degrees rather
   *  than evaluating the curve (one table per distinct term, shared by the rules naming it). */
  private val tables: Array[Array[Double]] =
    val shared = resolved.flatMap(r => r.term.map(mf => (r.output, mf))).distinct.map { case key @ (k, mf) =>
      key -> grids(k).map(x => carried(mf(x))).toArray
    }.toMap
    resolved.map(r => r.term.fold(Array.emptyDoubleArray)(mf => shared((r.output, mf)))).toArray

  private def fire(f: Firing, xs: Vector[Double]): Double = f match
    case Firing.Leaf(i, mf) => carried(mf(xs(i)))
    case Firing.Neg(a)      => carried(kleeneNot(fire(a, xs)))
    case Firing.Conj(a, b)  => and(fire(a, xs), fire(b, xs))
    case Firing.Disj(a, b)  => or(fire(a, xs), fire(b, xs))
    case Firing.Conc(a)     => val d = fire(a, xs); carried(d * d)
    case Firing.Dil(a)      => carried(math.sqrt(fire(a, xs)))

  private def checked(xs: Vector[Double]): Option[FuzzyFailure] =
    if xs.size != inputs.size then Some(FuzzyFailure.WrongInputCount(inputs.size, xs.size))
    else xs.indexWhere(!_.isFinite) match
      case -1 => None
      case i  => Some(FuzzyFailure.NonFiniteInput(i))

  /** Each rule's strength at `xs`: its antecedent's degree times its weight.
   *  @param xs one value per input, in [[inputs]]' order
   *  @return the strengths in the rules' order, or why the inputs were refused
   */
  def firingStrengths(xs: Vector[Double]): Either[FuzzyFailure, Vector[Double]] =
    checked(xs).toLeft(resolved.map(r => carried(fire(r.firing, xs) * r.weight)))

  /** One step: the controller's outputs at the inputs `xs`.
   *
   *  An input outside its universe is evaluated as given (every curve is defined everywhere).  An output
   *  none of whose rules fired answers its default, or the step declines `NoRuleFired`, never `NaN`.
   *
   *  @param xs one value per input, in [[inputs]]' order
   *  @return one value per output, in [[outputs]]' order, or why there is none
   */
  def step(xs: Vector[Double]): Either[FuzzyFailure, Vector[Double]] =
    firingStrengths(xs).flatMap { alphas =>
      outputs.indices.foldLeft[Either[FuzzyFailure, Vector[Double]]](Right(Vector.empty)) { (acc, k) =>
        acc.flatMap { done =>
          val mine = byOutput(k)
          val answer: Either[FuzzyFailure, Option[Double]] = inference match
            case FuzzyInference.Mamdani(method, _) => Right(mamdani(k, mine, alphas, method))
            case FuzzyInference.Sugeno             => sugeno(k, mine, alphas, xs)
          answer.flatMap(_.orElse(outputs(k).default)
            .toRight(FuzzyFailure.NoRuleFired(outputs(k).variable.name))).map(done :+ _)
        }
      }
    }

  /** The aggregated, clipped consequents on output `k`'s grid, defuzzified; `None` when nothing fired. */
  private def mamdani(k: Int, mine: Array[Int], alphas: Vector[Double], method: DefuzzMethod)
      : Option[Double] =
    // a rule that did not fire contributes `and(mu, 0) = 0`, and `or` leaves the other degree beside a zero
    // exactly, so leaving it out changes no bit
    val fired = mine.filter(r => alphas(r) > 0.0)
    Option.when(fired.nonEmpty) {
      val grid  = grids(k)
      val alpha = fired.map(alphas)
      val table = fired.map(tables)
      val degrees = new Array[Double](grid.size)
      var i = 0
      while i < degrees.length do
        var acc = and(table(0)(i), alpha(0))
        var j   = 1
        while j < fired.length do
          acc = or(acc, and(table(j)(i), alpha(j)))
          j += 1
        degrees(i) = acc
        i += 1
      val points = Vector.tabulate(degrees.length)(i => (grid(i), degrees(i)))
      method match
        case DefuzzMethod.Centroid     => centroidOf(points)
        case DefuzzMethod.MeanOfMaxima => meanOfMaximaOf(points)
        case DefuzzMethod.Bisector     => bisectorOf(points)
    }.flatten

  /** The firing-weighted average of the rules' conclusions; `None` when nothing fired.  A fired rule's conclusion
   *  that is not finite at the inputs, or an average that is not, is declined as `NonFinite` (F_0463). */
  private def sugeno(k: Int, mine: Array[Int], alphas: Vector[Double], xs: Vector[Double])
      : Either[FuzzyFailure, Option[Double]] =
    val total = mine.map(alphas).sum
    if !(total > 0.0) then Right(None)
    else
      val zs = mine.filter(r => alphas(r) > 0.0).map(r => (r, sugenoValueAt(resolved(r).conclusion, xs)))
      zs.collectFirst { case (r, z) if !z.isFinite => r } match
        case Some(r) => Left(FuzzyFailure.NonFinite(s"the conclusion of rule $r at this input"))
        case None =>
          val y = zs.map((r, z) => alphas(r) * z).sum / total
          if y.isFinite then Right(Some(y)) else Left(FuzzyFailure.NonFinite(s"the answer for ${outputs(k).variable.name}"))


/** Builds a [[FuzzyController]] under `env`'s semantics and budgets (F_0415).
 *
 *  @param inputs    the input variables, in the order a step takes them
 *  @param outputs   the outputs, in the order a step answers them
 *  @param rules     the rule base
 *  @param inference Mamdani (with its defuzzifier and grid) or Sugeno
 *  @param env       the t-norm family (`env.semantics`) and the budget (`Limit.MaxFuzzyWork`)
 *  @return the controller, or the first thing wrong with the description
 */
def fuzzyController(
    inputs:    Vector[LinguisticVariable],
    outputs:   Vector[FuzzyOutput],
    rules:     Vector[FuzzyRule],
    inference: FuzzyInference,
    env:       Environment
): Either[FuzzyFailure, FuzzyController] =
  fuzzyController(inputs, outputs, rules, inference, env.semantics, env.limits)


/** Builds a [[FuzzyController]] under the given semantics and budgets (F_0415): validates every name, curve,
 *  universe, weight and consequent once, so a step cannot fail on structure.
 *
 *  @param inputs    the input variables, in the order a step takes them
 *  @param outputs   the outputs, in the order a step answers them
 *  @param rules     the rule base
 *  @param inference Mamdani (with its defuzzifier and grid) or Sugeno
 *  @param semantics the t-norm family
 *  @param limits    the budgets; `Limit.MaxFuzzyWork` holds a step's work
 *  @return the controller, or the first thing wrong with the description
 */
def fuzzyController(
    inputs:    Vector[LinguisticVariable],
    outputs:   Vector[FuzzyOutput],
    rules:     Vector[FuzzyRule],
    inference: FuzzyInference,
    semantics: LogicSemantics,
    limits:    Limits
): Either[FuzzyFailure, FuzzyController] =
  import FuzzyFailure.*
  val mamdani = inference match
    case FuzzyInference.Mamdani(_, _) => true
    case FuzzyInference.Sugeno        => false

  def firstOf[A](as: Seq[A])(f: A => Option[FuzzyFailure]): Option[FuzzyFailure] =
    as.iterator.map(f).collectFirst { case Some(e) => e }

  def duplicate(names: Seq[String]): Option[FuzzyFailure] =
    names.diff(names.distinct).headOption.map(DuplicateName(_))

  def variableProblem(v: LinguisticVariable, readTerms: Boolean): Option[FuzzyFailure] =
    if !(v.lo.isFinite && v.hi.isFinite && v.lo < v.hi) then Some(InvalidUniverse(v.name, v.lo, v.hi))
    else if !readTerms then None
    else duplicate(v.terms.map(_.name)).orElse(
      firstOf(v.terms)(t => t.function.problem.map(InvalidCurve(v.name, t.name, _))))

  // An antecedent's size, or `None` past `MaxExpressionDepth` levels.  The walk stops once the count passes
  // `cap` (F_0442): an antecedent built by doubling a shared subtree, `a = Conjunction(a, a)` sixty times, is
  // sixty levels deep and 2^60 nodes, and every other walk of it would run for ever before the budget refused
  // it.  It descends at most `MaxExpressionDepth` levels, so the stack cannot outrun the check either.
  def measure(a: Antecedent, cap: Long): Option[Long] =
    var count = 0L
    var deep  = false
    def walk(x: Antecedent, depth: Int): Unit =
      if count <= cap && !deep then
        if depth > MaxExpressionDepth then deep = true
        else
          count += 1
          x match
            case Antecedent.Is(_, _)          => ()
            case Antecedent.Negation(y)       => walk(y, depth + 1)
            case Antecedent.Concentrated(y)   => walk(y, depth + 1)
            case Antecedent.Dilated(y)        => walk(y, depth + 1)
            case Antecedent.Conjunction(y, z) => walk(y, depth + 1); walk(z, depth + 1)
            case Antecedent.Disjunction(y, z) => walk(y, depth + 1); walk(z, depth + 1)
    walk(a, 1)
    Option.unless(deep)(count)

  def term(v: LinguisticVariable, rule: Int, name: String): Either[FuzzyFailure, MembershipFunction] =
    v.terms.find(_.name == name).map(_.function).toRight(UnknownTerm(rule, v.name, name))

  def resolveFiring(a: Antecedent, rule: Int): Either[FuzzyFailure, Firing] = a match
    case Antecedent.Is(name, t) =>
      inputs.indexWhere(_.name == name) match
        case -1 => Left(UnknownVariable(rule, name))
        case i  => term(inputs(i), rule, t).map(Firing.Leaf(i, _))
    case Antecedent.Negation(x)       => resolveFiring(x, rule).map(Firing.Neg(_))
    case Antecedent.Concentrated(x)   => resolveFiring(x, rule).map(Firing.Conc(_))
    case Antecedent.Dilated(x)        => resolveFiring(x, rule).map(Firing.Dil(_))
    case Antecedent.Conjunction(x, y) => resolveFiring(x, rule).flatMap(f => resolveFiring(y, rule).map(Firing.Conj(f, _)))
    case Antecedent.Disjunction(x, y) => resolveFiring(x, rule).flatMap(f => resolveFiring(y, rule).map(Firing.Disj(f, _)))

  def resolveRule(r: FuzzyRule, n: Int): Either[FuzzyFailure, Resolved] =
    val inferenceName = if mamdani then "Mamdani" else "Sugeno"
    if !(r.weight > 0.0 && r.weight <= 1.0) then Left(InvalidWeight(n, r.weight))
    else
      val k = outputs.indexWhere(_.variable.name == r.consequent.output)
      if k < 0 then Left(UnknownVariable(n, r.consequent.output))
      else
        val conclusion: Either[FuzzyFailure, Option[MembershipFunction]] = r.consequent match
          case Consequent.Term(_, t) =>
            if mamdani then term(outputs(k).variable, n, t).map(Some(_)) else Left(WrongConsequent(n, inferenceName))
          case Consequent.Constant(_, c) =>
            if mamdani then Left(WrongConsequent(n, inferenceName))
            else if !c.isFinite then Left(NonFinite(s"the conclusion of rule $n")) else Right(None)
          case Consequent.Linear(_, cs, c0) =>
            if mamdani then Left(WrongConsequent(n, inferenceName))
            else if cs.size != inputs.size then Left(WrongCoefficientCount(n, inputs.size, cs.size))
            else if !(c0 +: cs).forall(_.isFinite) then Left(NonFinite(s"the conclusion of rule $n"))
            else Right(None)
        for
          f  <- resolveFiring(r.antecedent, n)
          mf <- conclusion
        yield Resolved(f, k, r.weight, r.consequent, mf)

  val structural =
    (if inputs.isEmpty then Some(Empty("inputs")) else None)
      .orElse(if outputs.isEmpty then Some(Empty("outputs")) else None)
      .orElse(if rules.isEmpty then Some(Empty("rules")) else None)
      .orElse(inference match
        case FuzzyInference.Mamdani(_, n) if n < 2 => Some(InvalidSamples(n))
        case _                                     => None)
      .orElse(duplicate(inputs.map(_.name)))
      .orElse(duplicate(outputs.map(_.variable.name)))
      .orElse(firstOf(inputs)(variableProblem(_, readTerms = true)))
      .orElse(firstOf(outputs)(o => variableProblem(o.variable, readTerms = mamdani)))
      .orElse(firstOf(outputs)(o => o.default.filterNot(_.isFinite)
        .map(_ => NonFinite(s"the default of ${o.variable.name}"))))

  val samples = inference match
    case FuzzyInference.Mamdani(_, n) => n.toLong
    case FuzzyInference.Sugeno        => inputs.size.toLong
  val limit = limits(Limit.MaxFuzzyWork)

  // the depth and the budget before anything else walks an antecedent (F_0442)
  val budget = rules.indices.foldLeft[Either[FuzzyFailure, Long]](Right(0L)) { (acc, n) =>
    acc.flatMap { work =>
      measure(rules(n).antecedent, limit).toRight(TooDeep(n)).flatMap { size =>
        val next = work + size + samples
        if next > limit then Left(TooLarge(next, limit)) else Right(next)
      }
    }
  }

  structural.toLeft(()).flatMap(_ => budget).flatMap { _ =>
    rules.indices.foldLeft[Either[FuzzyFailure, Vector[Resolved]]](Right(Vector.empty)) { (acc, n) =>
      acc.flatMap(done => resolveRule(rules(n), n).map(done :+ _))
    }
  }.map(resolved => new FuzzyController(inputs, outputs, rules, inference, semantics, resolved))
