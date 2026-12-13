package it.grypho.scala.leonardo
package logic

import core.*


/** A fuzzy set of a `fis(...)` variable as written (F_0417): its name, the curve's word and the curve's
 *  parameters, still expressions.
 *
 *  @param name   the term's name
 *  @param curve  `trimf`, `trapmf`, `gaussmf` or `sigmf`
 *  @param params the curve's parameters, without the crisp input the prompt's curve takes first
 */
final case class FisTerm(name: String, curve: String, params: List[_Expression]):
  override def toString: String = s"$name, $curve(${params.mkString(", ")})"


/** A variable of a `fis(...)` as written (F_0417): one row `[name, lo, hi, term, curve, ...]`.
 *
 *  @param name  the variable's name
 *  @param lo    the universe's lower end
 *  @param hi    the universe's upper end
 *  @param terms its fuzzy sets; none for a Sugeno output
 */
final case class FisVariable(name: String, lo: _Expression, hi: _Expression, terms: List[FisTerm]):
  override def toString: String = (List(name, lo.toString, hi.toString) ++ terms.map(_.toString)).mkString("[", ", ", "]")


/** A fuzzy inference system at the prompt (F_0417, the owner's option 1): F_0415's [[FuzzyController]]
 *  written as `fis(inputs, outputs, rules, inference)`.
 *
 *  The inputs and outputs are tables with one row per variable, `[name, lo, hi, term, curve, ...]`, a
 *  curve being the prompt's `trimf`, `trapmf`, `gaussmf` or `sigmf` without its first argument; the rules
 *  are quoted strings in [[FuzzyRuleText]]'s language; the inference is `mamdani` (optionally followed by
 *  a defuzzification word and the output grid's sample count, F_0463) or `sugeno`.
 *
 *  The printed form reads back as the same system, with two limits reachable only through the API: a line
 *  break inside a rule prints as a space, and a rule holding `"` or a backslash, which is no rule of the
 *  language (its words are names and numbers), prints as text that does not parse; such a system never
 *  evaluates either.
 *
 *  The system is a carrier, not a value: it evaluates to itself with its parameters evaluated, and
 *  [[_EvalFis]] is what reads it.  The bounds and parameters are its children; the names and the rule
 *  strings are not expressions.
 *
 *  @param inputs    the input variables, in the order [[_EvalFis]] reads its crisp inputs
 *  @param outputs   the output variables, in the order of the answer
 *  @param rules     the rules as written
 *  @param inference Mamdani with a defuzzification method, or Sugeno
 */
case class _FuzzySystem(inputs: List[FisVariable], outputs: List[FisVariable], rules: List[String],
                        inference: FuzzyInference) extends _Expression:

  override def toString: String =
    val inferred = inference match
      case FuzzyInference.Mamdani(DefuzzMethod.Centroid, DefaultDefuzzSamples) => "mamdani"
      case FuzzyInference.Mamdani(m, DefaultDefuzzSamples)                     => s"mamdani, ${m.word}"
      case FuzzyInference.Mamdani(m, n)                                        => s"mamdani, ${m.word}, $n"
      case FuzzyInference.Sugeno                            => "sugeno"
    def table(vs: List[FisVariable]) = vs.mkString("[", ", ", "]")
    // a line break inside a rule prints as a space, so the printed form stays on one line (F_0463)
    val quoted = rules.map(r => "\"" + r.replaceAll("[\r\n]+", " ") + "\"")
    s"fis(${table(inputs)}, ${table(outputs)}, ${quoted.mkString("[", ", ", "]")}, $inferred)"

  override def children: List[_Expression] =
    (inputs ++ outputs).flatMap(v => v.lo :: v.hi :: v.terms.flatMap(_.params))

  override def rebuild(cs: List[_Expression]): _Expression =
    var rest = cs
    def take(n: Int): List[_Expression] =
      val (head, tail) = rest.splitAt(n)
      rest = tail
      head
    def again(v: FisVariable): FisVariable =
      val bounds = take(2)
      FisVariable(v.name, bounds.head, bounds(1), v.terms.map(t => t.copy(params = take(t.params.size))))
    val ins = inputs.map(again)
    _FuzzySystem(ins, outputs.map(again), rules, inference)

  override def eval(env: Environment): Either[_Expression, _Value] =
    Left(rebuild(children.map(_.eval(env).toExpression)))

  /** The controller this system describes, or why there is none: a parameter that is not a number, a
   *  rule that does not read, or [[fuzzyController]]'s own refusal.
   *  @param env the bindings and the logic semantics
   *  @return the controller, or the reason in words
   */
  def detailed(env: Environment): Either[String, FuzzyController] =
    def all[A, B](xs: List[A])(f: A => Either[String, B]): Either[String, Vector[B]] =
      xs.foldLeft(Right(Vector.empty): Either[String, Vector[B]])((acc, a) => acc.flatMap(bs => f(a).map(bs :+ _)))
    def number(e: _Expression): Either[String, Double] = e.eval(env) match
      case Right(_Number(d)) => Right(d)
      case _                 => Left(s"'$e' is not a number")
    def curve(t: FisTerm, ps: Vector[Double]): Either[String, MembershipFunction] = (t.curve, ps) match
      case ("trimf", Vector(a, b, c))      => Right(MembershipFunction.Triangular(a, b, c))
      case ("trapmf", Vector(a, b, c, d))  => Right(MembershipFunction.Trapezoidal(a, b, c, d))
      case ("gaussmf", Vector(m, s))       => Right(MembershipFunction.Gaussian(m, s))
      case ("sigmf", Vector(a, c))         => Right(MembershipFunction.Sigmoid(a, c))
      case (w, _)                          => Left(s"$w does not take ${ps.size} parameters")
    def variable(v: FisVariable): Either[String, LinguisticVariable] =
      for
        lo    <- number(v.lo)
        hi    <- number(v.hi)
        terms <- all(v.terms)(t => all(t.params)(number).flatMap(curve(t, _)).map(FuzzyTerm(t.name, _)))
      yield LinguisticVariable(v.name, lo, hi, terms)
    val names = inputs.map(_.name)
    for
      ins   <- all(inputs)(variable)
      outs  <- all(outputs)(variable)
      rs    <- all(rules.zipWithIndex) { case (r, i) => FuzzyRuleText.read(r, names).left.map(w => s"rule ${i + 1}: $w") }
      built <- fuzzyController(ins, outs.map(FuzzyOutput(_)), rs, inference, env).left.map(_.message)
    yield built


/** One step of a fuzzy inference system: `evalfis(system, inputs)` (F_0417).
 *
 *  The inputs are one number for a single-input system, or a row or column of numbers in the order of the
 *  system's inputs.  The answer is a number for a single output, a column for several; a system that
 *  does not build, or a step [[FuzzyController.step]] declines, leaves the node unevaluated, and the
 *  REPL's note says why.
 *
 *  @param system the system, usually a name bound to a `fis(...)`
 *  @param input  the crisp inputs
 */
case class _EvalFis(system: _Expression, input: _Expression) extends _Expression:
  override def toString: String = s"evalfis($system, $input)"
  override def children: List[_Expression] = List(system, input)
  override def rebuild(cs: List[_Expression]): _Expression = _EvalFis(cs.head, cs(1))

  override def eval(env: Environment): Either[_Expression, _Value] = detailed(env) match
    case Right(Vector(y)) => Right(_Number(y))
    case Right(ys)        => Right(_MatrixValue(ys.size, 1, ys.toArray))
    case Left(_)          => Left(this)

  /** The step's outputs, or why there are none.
   *  @param env the bindings and the logic semantics
   *  @return one number per output, or the reason in words
   */
  def detailed(env: Environment): Either[String, Vector[Double]] =
    val crisp: Option[Vector[Double]] = input.eval(env) match
      case Right(m: _MatrixValue) if m.rows == 1 || m.cols == 1 => Some(m.toVector)
      // An exact literal stays a matrix node; `_MatrixShaped` reads it without importing `matrix`.
      case Left(m: _MatrixShaped) if m.rows == 1 || m.cols == 1 =>
        val ds = m.children.map(_.eval(env)).collect { case Right(_Number(d)) => d }
        Option.when(ds.size == m.children.size)(ds.toVector)
      case Right(_Number(d)) => Some(Vector(d))
      case _                 => None
    for
      fis <- system.eval(env) match
               case Left(f: _FuzzySystem) => Right(f)
               case _                     => Left(s"'$system' is not a fis(...)")
      controller <- fis.detailed(env)
      xs         <- crisp.toRight(s"'$input' is not a number or a row or column of numbers")
      ys         <- controller.step(xs).left.map(_.message)
    yield ys
