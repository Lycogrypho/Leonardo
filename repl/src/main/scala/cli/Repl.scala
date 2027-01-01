package it.grypho.scala.leonardo
package cli

import core.*
import scalar.*
import matrix.*
import equation.{_Equation, _Solve, _EqualityCheck, _Comparison, equalOnlyToWorkingPrecision}
import logic.{_Connective, And, Or, Not, Implies, Xor, Iff, asTruth, simplifyLogicFully, truthTable, kleeneTable,
                  MaxTruthTableVars, MaxKleeneTableVars}
import latex.ToLatex
import parser.Parser
import optimize.{_Stationary, _Minimize, MinimizeFailure, MinimizeMethod, StationaryKind,
                 classifyStationary, _QP, QpFailure, QpConstraint,
                 _LsqFit, _CurveFit, LsqFailure, LsqResult, _Nlp, NlpFailure, NlpResult, _LP, LpFailure,
                 _NSolve, RootFailure, RootResult}
import ode.{_ODE, _ODESystem, _OdeStep, _OdeSolve, OdeFailure}

import scala.util.control.NonFatal



/** Interactive command-line session over the Leonardo library.
 *
 *  Session state lives outside the library's `Environment` because the two kinds
 *  of assignment differ: a constant right-hand side becomes a numeric binding (a
 *  `_Value` the `Environment` can hold), while a right-hand side with free
 *  variables becomes a named definition (a symbolic `_Expression`, which the
 *  `Environment` deliberately cannot hold).  Definitions are late-bound: they are
 *  substituted into input at use time, so redefining `f` also changes any `g`
 *  defined in terms of `f`.
 *
 *  Assignment uses `:=` (CAS convention): bare `=` always parses as an
 *  `_Equation`, so `x = 2*x + 1` is a relation to evaluate, never a binding.
 *  Session scripts (`:save`) emit `:=` and old `=`-style scripts are not accepted.
 *
 *  Commands:
 *  {{{
 *  x := 3.001           bind a value (constant right-hand side)
 *  f := sin(x) + x      define a function (right-hand side with free variables)
 *  h := lhs = rhs       bind a named equation (can be passed to solve(h, x))
 *  g := consolidate(e)  freeze the simplified+evaluated result of e into g (not late-bound)
 *  lhs = rhs            equation: true/false when concrete; solvable via solve()
 *  lhs == rhs           equality check: evaluates to bool but not solvable
 *  <expression>         evaluate, e.g.  f + 1  or  derive(f, x)
 *  simplify <expr>      structural simplification, no numeric evaluation
 *  expand <expr>        distribute products over sums
 *  precision <n>        set decimal precision
 *  exact on | off       exact rational arithmetic (default: off); see "help exact"
 *  exact precision <n>  digits an irrational is approximated to (default: 30, max 1000)
 *  pretty on | off      multi-line, column-aligned matrix display (default: off)
 *  latex on | off       also emit each result as LaTeX, for a front end that can
 *                       typeset it (default: off); see [[Session.lastLatex]]
 *  logic symmetric on|off  spell truth values as -1 / 0 / 1 (default: off)
 *  logic minmax|product|lukasiewicz   fuzzy t-norm family (default: minmax)
 *  env                  list precision, bindings, and definitions
 *  unset <name>         remove a binding or definition
 *  :load <file>         run a session script (file IO handled by the read loop)
 *  :save <file>         write current state to a replayable script (read loop)
 *  help                 this summary
 *  quit | exit          leave (handled by the read loop)
 *  }}}
 */
final class Session:
  private val MaxPrecision = 15
  private var precision: Int = Environment.DefaultPrecision
  private var colorSchemeName: String = ColorSchemes.Default
  // Multi-line, column-aligned matrix display. Off by default so the
  // single-line `[[…], […]]` form (which tests and :save scripts rely on) is unchanged;
  // `pretty on` opts in, mirroring the `colors` toggle.
  private var prettyMatrix: Boolean = false
  // LaTeX output. Off by default, and ON CHANGES NO TEXT: the toggle adds a side channel
  // (`lastLatex`) rather than rerouting `execute`'s return value, because a terminal REPL
  // cannot typeset and would be left printing markup instead of an answer. A front end that
  // CAN typeset -- the browser page is the one that does -- reads the channel and renders it
  // in place of the text.
  private var latexMode: Boolean = false
  // The LaTeX of the last expression result, or None. Reset on every `execute`, so it is
  // never stale: a caller that rendered the previous result beside this command's text would
  // be showing two different answers at once.
  private var latexOut: Option[String] = None
  /** The expression behind [[lastResult]]. */
  private var resultOut: Option[_Expression] = None
  // Symmetric ternary display/parse encoding: {-1, 0, 1} instead of
  // {false, unknown, true}. Off by default so the word alphabet is unchanged; an
  // *encoding* toggle only -- the min-max rule table is the same either way.
  private var symmetricLogic: Boolean = false
  // Fuzzy t-norm family. MinMax is the default and the only lattice of the
  // three, so the boolean and three-valued tiers are unaffected by it.
  private var semantics: LogicSemantics = LogicSemantics.MinMax
  // Exact arithmetic. Off by default so the Double path is byte-identical.
  // Held HERE rather than in Environment because it is a *parse-time* decision -- what a
  // literal becomes -- and by eval time exactness is carried by the value's own type.
  // `workingPrecision` is the separate quantity that eval does need, and that one IS an
  // Environment field.
  private var exactMode: Boolean = false
  private var workingPrecision: Int = Environment.DefaultWorkingPrecision
  private var bindings: Map[String, _Value] = Map()
  private var definitions: Map[String, _Expression] = Map()
  // The parameter lists of the definitions declared `f(x, y) := …` (F_0294): `f(e)` is then an
  // application, rewritten in the text before parsing; a definition with no list keeps `f(e)` a product.
  private var parameters: Map[String, List[String]] = Map()
  // Announce every newly-seen free variable (issue F_0030). Off by default, because a free
  // variable is the NORMAL case in a CAS -- `derive(x^2, x)` is supposed to have one -- so
  // narrating them all is chatty. The companion diagnostic, a name used as a function, is
  // unconditional instead: that one has no legitimate reading to be noisy about.
  private var announceNames: Boolean = false
  // Names already announced, so each is mentioned once rather than on every line that uses it.
  private var announced: Set[String] = Set.empty
  // Free variables the CURRENT line introduced, collected by `parsed` and by the assignment
  // handlers, then reported and cleared by `execute`.
  private var introduced: List[String] = Nil
  // Set while `load` replays a script: a `:load` is a transcript, not a conversation, and
  // narrating each of its lines would bury the output the script actually produced. The same
  // reasoning that makes `load` clear the LaTeX channel.
  private var replaying: Boolean = false

  /** Returns the name of the active colour scheme (`"dark"`, `"light"`, or `"none"`). */
  def currentColorScheme: String = colorSchemeName

  /** Builds a fresh `Environment` from the current precision and numeric bindings. */
  private def env: Environment =
    new Environment(precision, bindings, symmetricLogic, semantics, workingPrecision, Limits.Default, exactMode)

  /** The default settings with no bindings, in the session's exact mode (F_0273): an assignment
   *  folds its right-hand side here, and under `exact on` that must build exact constants too. */
  private def emptyEnv: Environment = new Environment().withExactMode(exactMode)

  /** The session's settings with **no variable bindings** (issue F_0034).
   *
   *  Distinct from [[emptyEnv]], which is fixed at the default precision: a functional reduced
   *  under `simplify` should still honour `precision` and `exact precision`, since those
   *  decide what it computes, while the bindings must stay out because `simplify` does not
   *  fold them.
   */
  private def unboundEnv: Environment =
    new Environment(precision, Map.empty, symmetricLogic, semantics, workingPrecision, Limits.Default, exactMode)

  private val assignment      = """([a-zA-Z][a-zA-Z0-9_]*)\s*:=(.+)""".r
  // "f(x, y) := body" -- a definition with a parameter list (F_0294)
  private val functionDefinition =
    """([a-zA-Z][a-zA-Z0-9_]*)\(\s*([a-zA-Z][a-zA-Z0-9_]*(?:\s*,\s*[a-zA-Z][a-zA-Z0-9_]*)*)\s*\)\s*:=(.+)""".r
  private val multiAssignment = """([a-zA-Z][a-zA-Z0-9_]*(?:\s*,\s*[a-zA-Z][a-zA-Z0-9_]*)+)\s*:=(.+)""".r
  // "name := consolidate(expr)" — freeze the simplified + evaluated result into `name`
  // consolidate(...) is NOT a grammar function; it is recognised here on the
  // whole RHS so the inner text is handed to the ordinary expression parser via withParsed.
  private val consolidation   = """([a-zA-Z][a-zA-Z0-9_]*)\s*:=\s*consolidate\((.+)\)""".r
  // The tail tokens of a sweep command, matched one token at a time (F_0182): the regex over the
  // whole line, `^(.+?)\s+…`, backtracked over every run of spaces and took quadratic time —
  // 0.7 s at 40 000 spaces in V8, minutes through a long shared link.
  private val NameToken   = """[a-zA-Z][a-zA-Z0-9_]*""".r
  private val NumberToken = """-?[\d.]+(?:[eE][+-]?\d+)?""".r
  private val CountToken  = """\d+""".r

  /** Splits `<expr> <var> <lo> <hi> [<n>]` from the right: the tail is the last three or four
   *  whitespace-separated tokens, and the expression is everything before them, spacing kept.
   *  With a count the expression is shorter, so that reading is tried first — the shortest
   *  expression, as the regex this replaced chose.
   *
   *  @param text the arguments
   *  @return `(expr, var, lo, hi, n)`, or `None` when the tail does not have that shape
   */
  private def sweepTokens(text: String): Option[(String, String, String, String, Option[String])] =
    val spans = """\S+""".r.findAllMatchIn(text).map(m => (m.start, m.matched)).toVector
    def split(tail: Int): Option[(String, Vector[String])] =
      Option.when(spans.size > tail)((text.substring(0, spans(spans.size - tail)._1).trim,
                                      spans.takeRight(tail).map(_._2)))
    def shaped(t: Vector[String]): Boolean =
      NameToken.matches(t(0)) && NumberToken.matches(t(1)) && NumberToken.matches(t(2))
    split(4).collect { case (e, t) if e.nonEmpty && shaped(t) && CountToken.matches(t(3)) => (e, t(0), t(1), t(2), Some(t(3))) }
      .orElse(split(3).collect { case (e, t) if e.nonEmpty && shaped(t) => (e, t(0), t(1), t(2), None) })

  /** Executes one line of input and returns the display string.
   *
   *  Dispatches to the appropriate command handler or falls through to expression
   *  evaluation.  Returns an empty string for blank input.
   *
   *  @param line the raw input line (not yet trimmed)
   *  @return the result to print, or `""` for silent commands
   */
  def execute(line: String): String =
    // Cleared FIRST, so the channel describes this command or nothing at all. Every arm that
    // produces an expression fills it again through `withLatex`.
    latexOut   = None
    resultOut  = None
    introduced = Nil
    val trimmed = line.trim
    val out     = dispatch(trimmed)
    nameNotes(trimmed) match
      case Nil   => out
      case notes =>
        // The text now carries something the formula does not, so the channel must go (issue
        // F_0020): a consumer shows the formula INSTEAD of the text, and would drop the note
        // that is the entire point of this diagnostic.
        latexOut = None
        (if out.isEmpty then notes else out :: notes).mkString("\n")

  /** The LaTeX of the last expression [[execute]] produced, or `None`.
   *
   *  Always `None` while `latex off`, and always `None` after a command that produced no
   *  expression — a `help` listing, an error, a bare setting. **This is a second channel,
   *  not a second format**: `execute` returns exactly the same text either way, so a front
   *  end that cannot typeset is unaffected and one that can chooses per result.
   */
  def lastLatex: Option[String] = latexOut

  /** The expression the last line [[execute]] ran answered with, or `None` (F_0126).
   *
   *  Filled by the same commands as [[lastLatex]] — bare evaluation, `simplify`, `expand` — through the
   *  same wrapper, so the text, the LaTeX and the value cannot drift; unlike the LaTeX it survives a
   *  note, since the value is still the answer.  The MCP server renders it as Scala source.
   *
   *  @return the result, or `None` after a command that produced no expression
   */
  def lastResult: Option[_Expression] = resultOut

  /** The diagnostics for the line just executed (issue F_0030).
   *
   *  **Two notes with separate rules.**  The call-syntax one is unconditional and is read off
   *  the *input text*, because the parser destroys the evidence: `term`'s implicit and
   *  explicit arms both call `mkMul`, so `sqrt(x)`, `sqrt * x` and `sqrt x` are the identical
   *  AST and no inspection of the result could tell which was written.  The new-name one is
   *  behind the `names` setting and is read off each parsed expression's `freeVars`.
   *
   *  Both are **appended to the answer, never folded into evaluation** - the 3.3 slice F
   *  domain-note discipline, so every existing result stays byte-identical and nothing that
   *  already worked can begin to fail.
   *
   *  @param line the trimmed input
   *  @return zero, one or two note lines
   */
  private def nameNotes(line: String): List[String] =
    if replaying then Nil
    else
      val calls = callSyntaxNames(line)
      val fresh = introduced.distinct.filter(isNewName)
      announced ++= calls ++ fresh
      List(
        Option.when(calls.nonEmpty)(callNote(calls)),
        Option.when(fresh.nonEmpty)(s"  note: new ${nameWord(fresh)}: ${fresh.mkString(", ")}"),
        intervalBesideMatrixNote(line)
      ).flatten

  /** `[a, b]` written beside a name that holds a matrix (F_0535, Leonardo_Training/L_0145).
   *
   *  `[a, b]` is an interval literal, so `T[1, 1]`, `T*[1, 1]` and `[1, 1]*T` multiply `T` by the
   *  interval from 1 to 1 and answer `T` itself: the grammar's reading, and a correct one, but not
   *  what a reader who writes an entry or a row means.  Read off the input text, as the call-syntax
   *  note is, because the product is the same AST whichever way it was written.  Appended, never
   *  folded into the answer.
   *
   *  @param line the trimmed input
   *  @return the note, when an interval literal sits beside a matrix name
   */
  private def intervalBesideMatrixNote(line: String): Option[String] =
    def isMatrix(n: String): Boolean =
      !Parser.ReservedWords.contains(n) &&
        (bindings.get(n).exists(_.isInstanceOf[_MatrixValue]) || definitions.get(n).exists(d => constantMatrix(d).isDefined))
    def row(inner: String): String = s"[[${inner.trim}]]"
    val after = Session.IntervalAfterName.findAllMatchIn(line).collectFirst {
      case m if isMatrix(m.group(2)) =>
        val (n, inner) = (m.group(2), m.group(4))
        val written    = s"[${inner.trim}]"
        if m.group(3) != null then
          s"  note: '$written' is an interval, not a row, so '$n*$written' scales '$n' by it; a row is '${row(inner)}'"
        else
          val entry = inner.split(",").map(_.trim).toList match
            case List(i, j) => s"an entry of '$n' is 'at($n, $i, $j)', "
            case _          => ""
          s"  note: '$written' is an interval, so '$n$written' multiplies '$n' by it; ${entry}a row is '${row(inner)}'"
    }
    after.orElse(Session.IntervalBeforeName.findAllMatchIn(line).collectFirst {
      case m if isMatrix(m.group(3)) =>
        val written = s"[${m.group(1).trim}]"
        s"  note: '$written' is an interval, not a row, so it scales '${m.group(3)}'; a row is '${row(m.group(1))}'"
    })

  /** Singular or plural, so a one-name note does not read as a list. */
  private def nameWord(names: List[String]): String =
    if names.sizeIs == 1 then "name" else "names"

  /** Phrases the call-syntax finding, naming the product the user actually got. */
  private def callNote(names: List[String]): String =
    val subject = names.map(n => s"'$n'").mkString(", ")
    val verb    = if names.sizeIs == 1 then "is not a function" else "are not functions"
    s"  note: $subject $verb here; '${names.head}(...)' parses as a product with '${names.head}'"

  /** Identifiers written immediately before `(` that the grammar does not claim.
   *
   *  **No space is allowed between the name and the bracket**, and that is the precision of
   *  this check: `f(2)` is someone attempting application, while `a (b)` is an ordinary
   *  product a user would be annoyed to be lectured about.
   *
   *  The whitelist is `Parser.ReservedWords` rather than a second list of function names.  It
   *  is a **superset** - it also carries the constants, the logic connectives and the REPL
   *  command words - so this under-warns slightly, which is the safe direction: a reserved
   *  word in call position that is not callable already fails to parse and says so.  A
   *  hand-written list of the "real" functions could drift from the grammar, which is the
   *  failure `ColorSchemeNamesTest` exists to prevent elsewhere.
   *
   *  A name already announced is not repeated, so a session does not nag.
   */
  private def callSyntaxNames(line: String): List[String] =
    Session.CallSyntax.findAllMatchIn(line)
      // The "not part of a longer name" half of the rule, done here rather than as a
      // lookbehind: see `Session.CallSyntax` for why the regex cannot express it.
      .filterNot(m => m.start > 0 && Session.isNameChar(line.charAt(m.start - 1)))
      .map(_.group(1))
      .filterNot(Parser.ReservedWords.contains)
      .filterNot(parameters.contains)          // an application (F_0294), not a mistaken call
      .filterNot(announced.contains)
      .distinct
      .toList

  /** Whether `name` is one this session has not seen bound, defined or announced before. */
  private def isNewName(name: String): Boolean =
    !announced(name) && !bindings.contains(name) && !definitions.contains(name)

  /** Records names the current line introduced, for [[nameNotes]] to report.
   *
   *  Called from [[parsed]] with an expression's free variables - the one funnel every parsed
   *  expression passes through, so no command has to remember to opt in - and from the
   *  assignment handlers with the name being created, which no expression mentions.
   *
   *  Gated on the setting here rather than at the reporting end, so a session with `names off`
   *  does no per-line work at all.
   */
  private def introduce(names: Iterable[String]): Unit =
    if announceNames && !replaying then introduced ++= names.filter(isNewName)

  /** `time <line>`: runs `line` and appends its elapsed wall-clock time as a note (F_0482).
   *
   *  The answer is the one `line` gives alone: the figure is a **note**, never part of `eval`, so it clears the
   *  LaTeX channel as every note does and leaves [[lastResult]] alone.  It differs between runs and between the
   *  JVM and Node, so a page built at release must not print it.
   *
   *  @param line the line to run, trimmed
   *  @return its output, then the note
   */
  private def timed(line: String): String =
    val start   = System.nanoTime()
    val out     = dispatch(line)
    val elapsed = (System.nanoTime() - start) / 1000000L
    latexOut = None
    val figure = if elapsed < 1 then "under 1 ms" else s"$elapsed ms"
    val note   = s"  note: computed in $figure (wall-clock time, varies between runs)"
    if out.isEmpty then note else s"$out\n$note"

  /** `names on | off` - whether a newly-seen free variable is announced. */
  private def setNames(text: String): String =
    toggleArgument("names", text).fold(identity, on => { announceNames = on; s"names = ${onOff(on)}" })

  /** [[execute]] on already-trimmed input. */
  private def dispatch(line: String): String = line match
    case ""                     => ""
    case "help" | "?"           => Session.help
    case s"help $rest" => Session.helpTopic(rest.trim)
    case s"? $rest"    => Session.helpTopic(rest.trim)
    case "env" | "vars"         => state
    // Reserved-name assignments are rejected BEFORE the command patterns: an input
    // like "simplify := 3" would otherwise be captured by the "simplify <expr>"
    // command and fail with a confusing parse error. Constants get their own
    // message ("e" always parses to _Number(math.E), so a binding would be
    // silently unreachable); the rest of the reserved vocabulary (function names,
    // functionals, command words) can never be parsed as a variable either.
    case assignment(name, _) if Session.ReservedConstants.contains(name) =>
      s"cannot assign to '$name': it is a built-in constant"
    case assignment(name, _) if Parser.ReservedWords.contains(name) =>
      s"cannot assign to '$name': it is a reserved word"
    case s"precision $n"        => setPrecision(n.trim)
    case s"unset $name"         => unset(name.trim)
    case "colors"               => s"colors = $colorSchemeName"
    case s"colors $name"        => setColors(name.trim)
    case "exact"                => exactState
    case s"exact precision $n"  => setWorkingPrecision(n.trim)
    case s"exact $mode"         => setExact(mode.trim)
    case "pretty"               => s"pretty = ${onOff(prettyMatrix)}"
    case s"pretty $mode"        => setPretty(mode.trim)
    case "latex"                => s"latex = ${onOff(latexMode)}"
    case s"latex $mode"         => setLatex(mode.trim)
    case "names"                => s"names = ${onOff(announceNames)}"
    case s"names $mode"         => setNames(mode.trim)
    case "logic"                => logicState
    case "logic symmetric"      => s"logic symmetric = ${onOff(symmetricLogic)}"
    case s"logic symmetric $mode" => setSymmetricLogic(mode.trim)
    case s"logic $rest"         => setSemantics(rest.trim)
    // simplify renders through toString (it deliberately ignores session precision);
    // symmetricSpelling only overrides it when the result is itself a truth value.
    case s"simplify $rest"      => withParsed(rest) { e =>
      val r = simplifyPipeline(e)
      withLatex(r)(symmetricSpelling(r).getOrElse(plain(r)))
    }
    case s"expand $rest"        => withParsed(rest) { e =>
      // A product past expand's budgets stays as written (F_0076); the reason is appended as
      // a note, which -- like every note -- withholds the LaTeX channel (F_0020).
      val (r, refusal) = expandReporting(prepared(e))
      refusal.fold(withLatex(r)(plain(r))) { why => resultOut = Some(r); s"${plain(r)}\n  note: $why" }
    }
    case s"eval $rest"          => withParsed(rest)(evaluate)
    case "time"                 => "usage: time <line>  -- runs the line and notes its elapsed time"
    case s"time $rest"          => timed(rest.trim)
    case s"samples $rest"       => doSamples(rest)
    case "truth"                => "usage: truth <expr>"
    case "truth3"               => "usage: truth3 <expr>"
    case s"truth3 $rest"        => withParsed(rest)(doKleeneTable)
    case s"truth $rest"         => withParsed(rest)(doTruthTable)
    case s":$_"                 => ":load and :save are only available at the interactive prompt"
    // Precedes the generic assignment: the reserved-name guards above already matched the
    // broader `assignment` pattern for this input, so `name` is validated by the time we
    // get here. consolidate freezes; plain `:=` (below) stays late-bound.
    case consolidation(name, inner) => withParsed(inner)(consolidate(name, _))
    case functionDefinition(name, params, rhs) => defineFunction(name, params.split(",").map(_.trim).toList, rhs)
    case multiAssignment(namesStr, rhs) =>
      withParsed(rhs)(multiAssign(namesStr.split(",").map(_.trim).toList, _))
    case assignment(name, rhs)  => withParsed(rhs)(assignAtPrompt(name, _))
    case expression             => withParsed(expression)(evaluate)

  /** Serialises a `_Value` for a `:save` script so that it round-trips exactly.
   *
   *  `_Number` uses the raw `Double` (`d.toString`), not the display-rounded value, so
   *  no digits are lost regardless of session precision.  `_Bool` is written as the
   *  `true`/`false` literal and `_Truth.Unknown` as `unknown`, which the grammar parses
   *  back (word-boundary guarded constants, like `pi`/`e`).  A dense matrix, a complex
   *  number and a graded truth value are written cell by cell, part by part and degree by
   *  degree at full precision (F_0088) — **never through `toString`**, which for all three is
   *  the display form rounded at `DefaultPrecision`.
   */
  private def serializeValue(v: _Value): String = v match
    // Before the _Number arm: _Number is a widening extractor and would otherwise write a
    // rounded Double for an exact value. `exact` is the full fraction in lowest terms, so a
    // rational that DISPLAYS as a decimal still round-trips through :save exactly.
    case r: _Rational => r.exact
    // F_0231: a surd in its exact ASCII form, `(a + b * d^(1/2))`, before the widening arm; the
    // display `√13` re-parses too, but `:save` stays ASCII (Decision A).
    case s: _Surd     => s.exact
    // Before the _Number arm for the same reason as _Rational: _Number widens over _Based
    // and would write a bare decimal, losing the base. `toString` is the literal form
    // (0xFF, 0t1TT) or the tobase(...) call, both of which re-parse.
    case b: _Based    => b.toString
    // A distribution serializes as the grammar call that rebuilds it -- toString is that
    // call, at full parameter precision, so a bound distribution survives :save/:load.
    // Every parameter in full, through the same Double writer as everything else (F_0186): the
    // display form rounded to 15 decimal PLACES, so `normal(0, 1e-20)` saved as `normal(0.0, 0.0)`.
    case d: probability._Distribution =>
      s"${probability.DistKind.keyword(d.kind)}(${d.params.map(serializeDouble).mkString(", ")})"
    // F_0534: every parameter as its exact fraction, written under `exact on` (see `script`).
    case d: probability._ExactDistribution => d.toString
    // F_0088: the three value kinds whose `toString` is their DISPLAY form, rounded at
    // DefaultPrecision -- so a saved matrix, complex number or fuzzy degree reloaded with five
    // decimals and a shared link reproduced a session computing different numbers. Each is
    // written in a grammar form whose every Double goes through _Number.render, the shortest
    // text that re-parses to the same Double (and the JVM's form on both platforms, F_0003).
    case m: _MatrixValue =>
      (0 until m.rows).map { i =>
        (0 until m.cols).map(j => serializeDouble(m(i, j))).mkString("[", ", ", "]")
      }.mkString("[", ", ", "]")
    // `* i` written out, the magnitude unsigned: `re - b * i` re-parses through exact
    // multiplications by 0 and 1, so both parts come back bit for bit.
    // F_0502: the exact ASCII form, `(a + b*i)`, re-read under `exact on` as the same value.
    case c: _ExactComplex => c.exact
    case c: _Complex =>
      val sign = if c.im < 0 then "-" else "+"
      s"(${serializeDouble(c.re)} $sign ${serializeDouble(math.abs(c.im))} * i)"
    // The degree itself decides `unknown`, not its rounding: 0.5000001 is not the midpoint.
    case t: _Truth => if t.d == 0.5 then "unknown" else s"truth(${_Number.render(t.d)})"
    // F_0008: the endpoints in full, never the outward-rounded display -- a reload must give
    // back the same bounds, not wider ones. An exact interval is grouped under `exact on`
    // (`_Rational.containsExact` sees inside it), so `[1/3, 1/2]` reloads exact.
    // F_0475: a `Double` end as the exact decimal it is, since a literal end is read outward and the shortest
    // spelling of a `Double` is not that `Double` exactly, so a reload would widen it by an ulp each time.
    case i: _Interval => s"[${intervalEnd(i.lo)}, ${intervalEnd(i.hi)}]"
    // _Number.render, not d.toString: a bare Double renders the JavaScript way under Scala.js
    // ("3" for "3.0"), and this is the `:save` path -- so a session saved in a browser would
    // not be byte-identical to the same session saved on the JVM (issue F_0003).
    case _Number(d) => serializeDouble(d)
    case _Bool(b)   => if b then "true" else "false"
    case other      => other.toString

  /** An interval's end for a `:save` script (F_0475): a finite `Double` as the exact decimal it denotes, which
   *  the parser reads back to the same `Double` without rounding it outward again; anything else as
   *  [[serializeValue]] writes it. */
  private def intervalEnd(v: _Value): String = v match
    case n: _Number if n.d.isFinite => _Rational.exactDecimal(n.d).stripTrailingZeros.toString
    case other                      => serializeValue(other)

  /** A `Double` as text that re-parses to it (F_0186): `_Number.render` for a finite value, and
   *  the grammar's own spellings otherwise — `render` gives `Infinity` and `NaN`, which re-parse
   *  as free variables, so a saved `qp` bound of `-inf` reloaded as the name `Infinity`.  NaN is
   *  written as an expression that evaluates to it. */
  private def serializeDouble(d: Double): String =
    if d == Double.PositiveInfinity then "inf"
    else if d == Double.NegativeInfinity then "-inf"
    else if d.isNaN then "(inf - inf)"
    else _Number.render(d)

  /** Serialises a whole *expression* for a `:save` script, preserving every leaf exactly
   *  (issue F_0046).
   *
   *  **The counterpart of [[substituted]], by the same mechanism and for the same reason.**  Only
   *  the *leaves* of an expression have a printed form that can lose information, so each
   *  [[core._Value]] is replaced by a [[Session.Rendered]] carrying [[serializeValue]]'s text and
   *  the rebuilt tree is printed — every composite's own form (precedence, parentheses, operator
   *  spelling, binder notation) is therefore **reused rather than restated**, across all ~125 node
   *  types.
   *
   *  Before this, a definition was written as a bare `s"$k := $e"`, i.e. `toString`, which is fixed
   *  at `Environment.DefaultPrecision` — so `area := pi * radius^2` saved as
   *  `area := (3.14159 * (radius ^ 2.0))` and answered `28.27431` after a reload where it had
   *  answered `28.27433` before.  Worse, `_Rational.toString` falls back to a **decimal** past
   *  `MaxDisplayDigits`, so a long exact rational in a definition lost its *exactness*, which is
   *  the very thing `serializeValue`'s first arm exists to keep.  `Session.script` is the single
   *  serialiser behind `:save`, the browser's `localStorage` **and** the shareable link, so all
   *  three were affected.
   *
   *  It reuses `serializeValue` rather than restating it: a value binding and the same value
   *  inside a definition cannot disagree about how a number is written, which is precisely the
   *  property whose absence was the defect.
   */
  private def serialized(e: _Expression): _Expression = e match
    case v: _Value => Session.Rendered(parenthesisedIfNeeded(serializeValue(v)))
    // F_0475: an interval literal's `Double` ends exactly, as an interval value's are
    case scalar._IntervalOf(lo, hi) =>
      def end(x: _Expression): _Expression = x match
        case n: _Number if n.d.isFinite => Session.Rendered(parenthesisedIfNeeded(intervalEnd(n)))
        case other                      => serialized(other)
      scalar._IntervalOf(end(lo), end(hi))
    // Total, exactly as `substituted` is: every `rebuild` in the codebase constructs from
    // `List[_Expression]` directly, with no cast and no index beyond the list it is handed.
    case other     => other.rebuild(other.children.map(serialized))

  /** Brackets a serialised leaf unless it can stand as an operand unparenthesised.
   *
   *  A *binding* is written at the top level, where `serializeValue`'s text needs no brackets; a
   *  leaf inside a definition sits in a precedence-sensitive position, where it does.  An exact
   *  rational is the case that forces this — `exact` always emits `n/d`, so an unbracketed
   *  `-3/4` as a power base would re-parse as `-(3/(4^2))` rather than `(-3/4)^2`.  A leading `-`
   *  is the same hazard for a plain negative number.  Bracketing is always safe, since a
   *  parenthesised expression is a valid factor everywhere the grammar takes one.
   */
  private def parenthesisedIfNeeded(text: String): String =
    val atomic = text.nonEmpty && text.forall(c => c.isLetterOrDigit || c == '_' || c == '.')
    if atomic then text else s"($text)"

  /** The binding and definition lines, in name order, each formatted by the caller.
   *
   *  `keep` selects which entries to write: `script` writes the two tiers in separate groups
   *  (F_0090), `state` writes everything. The definition formatter is separate because the two
   *  callers want different things from one: `script` serialises it losslessly (F_0046), `state`
   *  is a human view and keeps display formatting.
   */
  private def entryLines(bindFmt: _Value => String,
                         defFmt: _Expression => String,
                         keep: _Expression => Boolean = _ => true): List[String] =
    bindings.toList.sortBy(_._1).collect { case (k, v) if keep(v) => s"$k := ${bindFmt(v)}" } ++
    definitions.toList.sortBy(_._1).collect { case (k, e) if keep(e) => s"${signature(k)} := ${defFmt(e)}" }

  /** A definition's name with its parameter list, `f(x, y)`, or the bare name (F_0294). */
  private def signature(name: String): String =
    parameters.get(name).fold(name)(ps => s"$name(${ps.mkString(", ")})")

  /** Every session setting as a `(command, argument)` pair, in the order a script must
   *  replay them.
   *
   *  **One definition, read two ways.**  [[script]] joins these into command lines for
   *  `:save`, and [[settings]] hands them out as data to a front end that shows the settings
   *  as controls rather than as text — so a toolbar and a saved script can never disagree
   *  about what the session is set to.  The pairing is what makes such a control generic:
   *  `k -> v` *is* the command that restores it, so writing a new value back is
   *  `execute(s"$k $newValue")` with no per-setting knowledge.
   *
   *  Order is load-bearing: `exact precision` must come before any `exact` line, or a `:load`
   *  parses exact literals at the wrong precision. **`script` does not write the `exact` pair
   *  where this list has it** (F_0090): it writes `exact off` / `exact on` around the values of
   *  each tier and the session's own mode last — see [[script]].
   */
  private def settingPairs: List[(String, String)] =
    List(
      "precision"       -> precision.toString,
      "colors"          -> colorSchemeName,
      "pretty"          -> onOff(prettyMatrix),
      "latex"           -> onOff(latexMode),
      "names"           -> onOff(announceNames),
      "logic"           -> semanticsName(semantics),
      "logic symmetric" -> onOff(symmetricLogic),
      "exact precision" -> workingPrecision.toString,
      "exact"           -> onOff(exactMode))

  /** The session's settings as `(command, argument)` pairs — see [[settingPairs]].
   *
   *  A `List`, not a `Map`: the order is the one a script replays in, and a control panel
   *  that lays the settings out in the session's own order needs no order of its own.
   */
  def settings: List[(String, String)] = settingPairs

  /** Current session state serialized as a replayable script — one command per line,
   *  settings first, then bindings and definitions in name order. Feeding this back
   *  through `load` (or line by line through `execute`) reconstructs the session.
   *  Pure: this is what the REPL writes to a `:save` file.
   *
   *  **Each value is written under the mode it must be parsed in** (F_0090). Exact mode is a
   *  parse-time decision, so one `exact` line before every value re-parsed them all in the
   *  session's current mode: in exact mode a saved `Double` came back an exact rational, and with
   *  it off a saved exact rational came back a `Double`. The entries are therefore written in two
   *  groups — those with no exact value under `exact off`, those with one under `exact on`, an
   *  empty group omitted — and the session's own mode last, when the groups did not end in it.
   *  A session with no exact values writes exactly the script it always did. **The one case left
   *  lossy** is a single definition holding values of both tiers (only `consolidate` in exact
   *  mode over a `Double` binding builds one): it can be parsed in one mode only, and is written
   *  under `exact on`.
   */
  def script: String =
    val headers = settingPairs.collect { case (k, v) if k != "exact" => s"$k $v" }
    val groups  = List(false, true)
      .map(exact => exact -> entryLines(serializeValue, serialized(_).toString,
                                        e => savedExact(e) == exact))
      .filter(_._2.nonEmpty)
    val body    = groups.flatMap((exact, lines) => s"exact ${onOff(exact)}" :: lines)
    val mode    = Option.unless(groups.lastOption.map(_._1).contains(exactMode))(s"exact ${onOff(exactMode)}")
    (headers ++ body ++ mode).mkString("\n")

  /** Whether an entry must be re-read under `exact on`: it holds an exact value, or it is an exact distribution
   *  (F_0534), whose parameters are exact but which `core` cannot see.
   *  @param e the bound value or the definition
   *  @return true for the exact group */
  private def savedExact(e: _Expression): Boolean =
    _Rational.containsExact(e) || e.isInstanceOf[probability._ExactDistribution]

  /** Execute a whole script body (e.g. the contents of a `:load` file), returning the
   *  newline-joined non-empty outputs of its commands. Blank lines and `#` comments are
   *  skipped. IO-free — the caller supplies the text, so this is unit-testable; the REPL
   *  loop is the only place that actually reads the file.
   *
   *  **The LaTeX channel is cleared afterwards** (issue F_0020): every line runs through
   *  `execute`, so the channel would be left holding the *last* line's formula — and a front
   *  end that shows a formula in place of the text would then typeset that one line and drop
   *  everything else the script produced.  A script's output is a transcript, not a result.
   *
   *  @param text the script body (newline-separated commands)
   *  @return the concatenated non-empty output lines
   */
  def load(text: String): String =
    // `replaying` suppresses F_0030's name notes for the same reason the channel is cleared
    // below: a script's output is a transcript, and narrating each of its lines would bury
    // what the script actually produced.  Restored in a `finally` so a throwing line cannot
    // leave the session permanently silent.
    replaying = true
    val out =
      try
        text.linesIterator
          .map(_.trim)
          .filter(l => l.nonEmpty && !l.startsWith("#"))
          .map(execute)
          .filter(_.nonEmpty)
          .mkString("\n")
      finally replaying = false
    latexOut  = None
    resultOut = None
    out

  /** Parses `input`, then calls `f` on the resulting expression inside a `NonFatal` guard.
   *
   *  Parse errors and non-fatal evaluation exceptions are turned into readable messages so
   *  the REPL loop stays alive.  Fatal errors (`OutOfMemoryError`, `StackOverflowError`)
   *  propagate — the dimension caps in the matrix constructors prevent allocation failures
   *  up front, and catching a fatal error would leave the JVM in an unknown state.
   */
  private def withParsed(input: String)(f: _Expression => String): String =
    parsed(input)(e => Right(f(e))).merge

  /** [[withParsed]]'s data-returning form: the same parse and the same guard, but reporting
   *  failure as a `Left` instead of as the returned text.
   *
   *  It exists because a caller that *draws* a result needs the numbers, not a rendering of
   *  them — [[samplePoints]] is the one such caller today, feeding the browser's plotter.
   *  `withParsed` is defined in terms of this rather than beside it, so there is exactly one
   *  definition of how a parse failure reads and of which throwables are caught; two copies
   *  would only be a way for the printed and the drawn paths to disagree about what is an
   *  error.
   *
   *  @tparam A what the caller produces from a successfully parsed expression
   *  @param input the text to parse
   *  @param f     the caller's own step, itself allowed to fail with a message
   *  @return `f`'s result, or the message explaining why there is none
   */
  private def parsed[A](text: String)(f: _Expression => Either[String, A]): Either[String, A] =
    applyFunctions(text).flatMap(input => parsedApplied(input)(f))

  /** Rewrites every application `f(a, …)` of a definition declared with parameters (F_0294) into
   *  its body with the arguments substituted, bracketed, innermost first — in the **text**, since the
   *  grammar reads `f(a)` as the product `f·a` and keeps no trace of the call.  Each argument is parsed
   *  on its own and substituted **simultaneously**, through fresh names, so `g(y, x)` swaps rather than
   *  collapsing; the result is written back losslessly ([[serialized]]).  A wrong argument count is
   *  refused by name; an unbalanced bracket is left for the parser to report.
   *
   *  @param text the input
   *  @return the input with every application expanded, or why one could not be
   */
  private def applyFunctions(text: String): Either[String, String] =
    if parameters.isEmpty then Right(text)
    else
      Session.CallSyntax.findAllMatchIn(text)
        .find(m => parameters.contains(m.group(1)) && !(m.start > 0 && Session.isNameChar(text.charAt(m.start - 1))))
        .flatMap(m => Session.closingBracket(text, m.end).map(close => (m.group(1), m.start, m.end, close))) match
        case None => Right(text)
        case Some((name, start, open, close)) =>
          val params = parameters(name)
          val args   = Session.topLevelArguments(text.substring(open, close))
          if args.sizeIs != params.size then
            val noun = if params.sizeIs == 1 then "argument" else "arguments"
            Left(s"'$name' takes ${params.size} $noun, ${args.size} given")
          else
            core.sequence(args.map(a => applyFunctions(a).flatMap(parseArgument(name, _)).toOption)) match
              case None        => Left(s"parse error in an argument of '$name'")
              case Some(exprs) =>
                operatorsFirst(name, withStoredNames(name, params), params).flatMap { body =>
                  val applied = substituteParameters(body, params, exprs)
                  applyFunctions(text.take(start) + "(" + serialized(applied).toString + ")" + text.drop(close + 1))
                }

  /** A function's body with every stored name it uses expanded, its parameters excepted (F_0432,
   *  Leonardo_Training/L_0101).  The body is kept late-bound, so `Gx(x) := G` stores the name `G`; the
   *  parameter `x` occurs only inside `G`'s own body, and substituting into the bare name found no `x`, so
   *  `Gx(1) - Gx(-1)` was two copies of `G` with `x` still free.  A parameter shadows a definition of the
   *  same name, and the function's own name is not expanded into itself.
   *
   *  @param name   the function
   *  @param params its parameters
   *  @return the body with the definitions it names substituted
   */
  private def withStoredNames(name: String, params: List[String]): _Expression =
    substitute(definitions(name), definitions -- params - name)

  /** A function's body ready for its arguments: as it is, unless an operator in it binds a parameter
   *  (F_0420, Leonardo_Training/L_0091).  Substituting the argument there replaces the operator's own
   *  variable inside its operand, so `df(x) := derive(x^3 - 2*x, x)` answered `df(4)` with the
   *  derivative of the constant `4^3 - 8`, `0`.  Such a body is reduced first, every node evaluated with
   *  the parameters unbound (the `simplify` preparation), and refused by name if an operator still binds
   *  one, since no substitution can then be right.
   *
   *  @param name   the function
   *  @param body   its body
   *  @param params its parameters
   *  @return the body to substitute into, or why the call cannot be answered
   */
  private def operatorsFirst(name: String, body: _Expression, params: List[String]): Either[String, _Expression] =
    if !Session.bindsAny(body, params) then Right(body)
    else
      // the parameters withheld from the expansion (F_0449): a definition of the same name is shadowed, and
      // `prepared` expanded it, so with `x := 2*t` the body of `g(x)` was taken over `2*t`
      val reduced = evaluateBottomUp(resolveMatrixOps(expandDifferentiatingFirst(body, params.toSet)))
      params.find(p => Session.bindsAny(reduced, List(p))) match
        case None    => Right(reduced)
        case Some(p) =>
          Left(s"'$name' cannot be applied: an operator in its body is taken over '$p' and does not compute, " +
               s"so an argument cannot replace '$p' (bind '$p' instead, or apply the operator to the result)")

  /** One argument of an application, parsed in the session's mode. */
  private def parseArgument(name: String, text: String): Either[String, _Expression] =
    scala.util.Try(Parser.parse(text, exactPrecision)).toOption.filter(_.successful).map(_.get)
      .toRight(s"parse error in an argument of '$name'")

  /** `body` with each parameter replaced by its argument at once: renamed to fresh names first, so
   *  an argument naming another parameter (`g(y, x)`) is not substituted again. */
  private def substituteParameters(body: _Expression, params: List[String], args: List[_Expression]): _Expression =
    val taken = body.freeVars ++ args.flatMap(_.freeVars) ++ params
    val fresh = params.foldLeft(List.empty[_Variable])((acc, _) =>
      acc :+ freshVar(taken ++ acc.map(_.variable), "__arg"))
    val renamed = substitute(body, params.zip(fresh).toMap)
    substitute(renamed, fresh.map(_.variable).zip(args).toMap)

  /** [[parsed]] on a line whose applications are already expanded. */
  private def parsedApplied[A](input: String)(f: _Expression => Either[String, A]): Either[String, A] =
    scala.util.Try(Parser.parse(input, exactPrecision)).fold(
      e => Left(s"parse error: ${e.getMessage}"),
      result =>
        if result.successful then
          // The one funnel every parsed expression passes through, so F_0030's new-name note
          // needs no per-command opt-in and cannot miss a path someone adds later.
          introduce(result.get.freeVars)
          // F_0078: the parser refuses a too-deep tree, but definitions compose after parsing --
          // `a := x1 + ... + x150` then `a + y1 + ... + y150` is 300 deep once substituted, and
          // that is the tree the walkers descend. Checked here, the one funnel, so no command
          // can reach a walker with it.
          if core.tooDeep(substitute(result.get, definitions)) then
            Left(s"evaluation error: the expression is deeper than ${core.MaxExpressionDepth} levels " +
                 "once its definitions are substituted")
          else guarded(f(result.get))
        else
          val base = s"parse error: ${result.toString.linesIterator.next()}"
          // "g(x)"-style call syntax on a defined name is a common spelling of
          // derive(g(x), f(x)); the grammar has bare variables only, so hint.
          definitions.keys.find(n => input.matches(s".*\\b$n\\s*\\(.*")) match
            case Some(n) => Left(s"$base\nnote: function-call syntax '$n(...)' is not supported; use the bare name '$n'")
            case None    => Left(base)
    )

  /** Runs `body`, turning a non-fatal exception into the evaluation-error message.
   *
   *  The one definition of which throwables a command survives: [[parsed]] runs its step through
   *  it, and so do the sweep commands (F_0216), whose sampling runs AFTER `parsed` has returned
   *  the arguments and was outside its guard — an exception there ended the read loop or the
   *  page.  Fatal errors propagate, as in [[withParsed]].
   *
   *  @tparam A what the step produces
   *  @param body the step
   *  @return its result, or the message */
  private def guarded[A](body: => Either[String, A]): Either[String, A] =
    try body
    catch case NonFatal(e) => Left(s"evaluation error: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")

  /** Formats an eval result for display, applying session precision. */
  private def formatResult(result: Either[_Expression, _Value]): String =
    formatExpression(result.toExpression, prettyMatrix)

  /** Records `e`'s LaTeX on the side channel and answers `text` unchanged.
   *
   *  Written as a wrapper around the text rather than as a separate statement so the two
   *  cannot drift: wherever a result is *shown*, that same result is what gets rendered.
   *  A renderer failure is swallowed — the LaTeX is a decoration, and losing it must never
   *  cost the answer the user asked for.
   *
   *  @param e    the expression the answer is about
   *  @param text the answer as it is printed
   *  @return `text`
   */
  private def withLatex(e: _Expression)(text: String): String =
    resultOut = Some(e)
    if latexMode then latexOut = scala.util.Try(ToLatex(e)).toOption
    text

  /** The `on` / `off` spelling of a flag — one definition, since every setting reports,
   *  serialises and acknowledges itself in it.
   */
  private def onOff(b: Boolean): String = if b then "on" else "off"

  /** The display cluster over this session's settings as they stand now (F_0356, `Display.scala`): built per
   *  use, so a setting a command just changed is seen by the next line. */
  private def display: Display = Display(precision, symmetricLogic, prettyMatrix, fullFractions)

  /** Whether the line being answered shows its fractions in full (F_0481): set by [[inFull]] only. */
  private var fullFractions = false

  /** `body` shown with every fraction in full when `e`, the line as written, is a `dyadic` call (F_0481, the owner's
   *  decision 1): the value asked for is the fraction, which `MaxDisplayDigits` would print as a decimal.  Any other
   *  line, `dyadic(0.1) + 1` included, keeps the usual rule.
   *  @param e    the line's expression
   *  @param body what renders the answer
   *  @return its text */
  private def inFull[A](e: _Expression)(body: => A): A =
    val before = fullFractions
    fullFractions = e.isInstanceOf[matrix._Dyadic]
    try body finally fullFractions = before

  /** See [[Display.symmetricSpelling]]. */
  private def symmetricSpelling(e: _Expression): Option[String] = display.symmetricSpelling(e)

  /** See [[Display.truthCell]]: a table cell, never stacked. */
  private def truthCell(v: _Value): String = display.truthCell(v)

  /** Renders a value for an **assignment or solve echo** (issue F_0031).
   *
   *  The same path a displayed result takes, so `name := value` and the next line that shows
   *  `value` cannot disagree.  It used to be [[truthCell]], which keeps `toString` for
   *  everything but a number -- so a matrix echo ignored both `pretty` and the session
   *  precision, and `pretty on` appeared to do nothing on the first line a reader tries.
   */
  private def echoCell(v: _Value): String = formatExpression(v, prettyMatrix)

  /** See [[Display.formatExpression]]. */
  private def formatExpression(e: _Expression, pretty: Boolean): String = display.formatExpression(e, pretty)

  /** See [[Display.formatAfter]]. */
  private def formatAfter(prefix: String, e: _Expression, pretty: Boolean): String = display.formatAfter(prefix, e, pretty)

  /** See [[Display.plain]]. */
  private def plain(e: _Expression): String = display.plain(e)

  /** Returns `true` when the expression tree contains a `_Solve` functional node. */
  private def containsSolve(e: _Expression): Boolean = e match
    case _: _Solve => true
    case _         => e.children.exists(containsSolve)

  /** Whether `e` holds a numeric iterative method (F_0338): its decimals are iterates, not readings of an
   *  exact value, so a `rationalize` offer would read the method's rounding as a fraction —
   *  `nsolve([[x^2 = 2]], …)` was offered `665857/470832`, Newton's fourth iterate.  `lp` is not here: it
   *  is exact. */
  private def containsNumericMethod(e: _Expression): Boolean = e match
    case _: _NSolve | _: _Minimize | _: _LsqFit | _: _CurveFit | _: _Nlp | _: _QP
       | _: _ODE | _: _ODESystem | _: _OdeStep | _: _OdeSolve => true
    case _ => e.children.exists(containsNumericMethod)

  /** Returns `true` when the expression tree contains a boolean connective node. */
  private def containsConnective(e: _Expression): Boolean = e match
    case _: _Connective => true
    case _              => e.children.exists(containsConnective)

  /** What `simplify` and `expand` both do to an expression before their own pass runs:
   *  expand the definitions, execute the matrix algebra, and reduce the functionals.
   *
   *  Shared rather than written twice, which is what let `expand` inherit F_0034's defect
   *  from `simplify` in the first place.
   */
  private def prepared(e: _Expression): _Expression =
    evaluateBottomUp(resolveMatrixOps(expandedDefinitions(e)))

  /** Reduces every node bottom-up, keeping whatever came back (issues F_0034, F_0168).
   *
   *  `simplifyFully` is **structural**: it folds constants and identities but never calls
   *  `eval`, and `eval` is where a node computes itself -- so `derive(sin(x), x)`
   *  answered `cos(x)` while `simplify derive(sin(x), x)` answered itself.  The same question
   *  gave two answers depending on whether a command word preceded it.
   *
   *  **Every node, not only the `_Functional` ones** (F_0168, owner's option 1).  F_0034 matched
   *  `_Functional`, and every computing node added since -- `solveSystem`, `rank`, `tfpoles`,
   *  `mean`, `fib` -- extends `_Expression` directly, so `simplify` answered each with itself.  A
   *  marker trait for "computing" nodes was rejected: it is a list that must be kept as nodes are
   *  added, which is how the gap arose.  `simplify` now differs from evaluation in ignoring
   *  bindings only, so it also folds `sin(1)`.
   *
   *  **This is not `simplify` learning to evaluate; it already had.**  `resolveMatrixOps` runs
   *  in the same pipeline and executes matrix operations, precisely so `simplify C` can carry
   *  out a product.  The open question was only why one kind of node reduced and another did
   *  not, and no reason for the split was ever recorded.
   *
   *  **The environment carries the session's precision but NO bindings** ([[unboundEnv]]).
   *  That is what keeps the documented difference between `simplify` and evaluation intact:
   *  `simplify` never folds a binding, and it would be worse than either rule for it to fold
   *  one inside a functional and not outside it.
   *
   *  A node that cannot reduce returns `Left(this)`, so it comes back unchanged and the pass
   *  is idempotent -- the fixpoint convention every `_Functional` already follows.
   */
  private def evaluateBottomUp(e: _Expression): _Expression =
    e.rebuild(e.children.map(evaluateBottomUp)).eval(unboundEnv).toExpression

  /** The `simplify` command pipeline: the shared preparation, then the scalar structural
   *  pass, then -- only when connectives are present -- the logic pass, with
   *  `scalar.simplifyFully` injected as its leaf pass so scalar bodies nested inside
   *  connectives are simplified too.  The connective gate keeps purely scalar input
   *  byte-identical to the scalar-only pipeline.
   */
  private def simplifyPipeline(e: _Expression): _Expression =
    // Like terms, the Pythagorean pair and common factors (F_0292), after the structural pass.
    // prepared once: it evaluates every node, and a declining heavy node would otherwise run twice (F_0441)
    val ready = prepared(e)
    val out   = scalar.simplifyAlgebraic(simplify(ready))
    if containsConnective(out) then simplifyLogicFully(out, simplifyFully, symmetricLogic, semantics)
    else out match
      case _: _Value => out
      // F_0435 (Leonardo_Training/L_0104): a zero, or a number, that only expanding reveals --
      // `r^2*cos(t) + 5*r - (r*cos(t) + 5)*r` answered itself while `expand` of it was `0`.  Only a number is
      // taken: an expanded form is not in general the simpler one, and printed forms stay where they were.
      // F_0452: never across a division by zero, which `expand` distributes over as over any factor.
      case _ if scalar.holdsZeroDivisor(ready) => out
      case _ =>
        scalar.simplifyAlgebraic(simplify(scalar.expand(ready))) match
          case n @ (_: _Rational | _: _Number) => n
          case _                               => out

  /** Handles the `truth <expr>` command: tabulates the expression over its free
   *  variables (definitions substituted first; session numeric bindings are ignored --
   *  every free variable is enumerated as a boolean).  Rows that do not reduce to a
   *  boolean show `?` in the result column -- including rows whose value is the graded
   *  `unknown`, which is what `truth3` is for.
   */
  private def doTruthTable(e: _Expression): String =
    tabulate(e, "truth", MaxTruthTableVars, if symmetricLogic then 2 else 5) { (body, vars) =>
      truthTable(body, vars, env)
        .map((assignment, result) =>
          (assignment.view.mapValues(b => truthCell(_Bool(b))).toMap, result.map(b => truthCell(_Bool(b)))))
    }

  /** Handles the `truth3 <expr>` command: the three-valued (Kleene) counterpart of
   *  `truth`, enumerating each free variable over `false`/`unknown`/`true`.
   */
  private def doKleeneTable(e: _Expression): String =
    tabulate(e, "truth3", MaxKleeneTableVars, if symmetricLogic then 2 else 7) { (body, vars) =>
      kleeneTable(body, vars, env)
        .map((assignment, result) =>
          (assignment.view.mapValues(v => formatExpression(v, pretty = false)).toMap,
           result.map(v => formatExpression(v, pretty = false))))
    }

  /** Shared renderer for the `truth` / `truth3` commands.
   *
   *  Substitutes definitions, enumerates the body's free variables in name order, and
   *  lays the rows out as left-aligned columns with the expression itself as the result
   *  header.  A row whose result is `None` renders as `?`.
   *
   *  **The header is the formula as typed** (F_0327): `truth f xor g` heads its result column
   *  `(f xor g)`, not the two definitions substituted in full, which scrolled sideways; the
   *  columns are still the body's atoms.  **A `?` that comes from a non-proposition says so**: a
   *  relation or an arithmetic node holding a name is not true or false when the name is
   *  enumerated as a boolean, so every row stays `?` and nothing said why; a note names the first
   *  one.  A `?` from a graded constant (`unknown`) is what `truth3` is for and carries no note.
   *
   *  @param e        the parsed expression to tabulate
   *  @param command  the command name, used in the too-many-variables message
   *  @param maxVars  the variable cap for this table's arity
   *  @param minWidth minimum column width (the widest truth literal of this table)
   *  @param rows     builds the already-stringified rows for a body and its variables
   *  @return the rendered table, or an error message when the variable cap is exceeded
   */
  private def tabulate(e: _Expression, command: String, maxVars: Int, minWidth: Int)
                      (rows: (_Expression, List[_Variable]) => Vector[(Map[String, String], Option[String])]): String =
    val body = substitute(e, definitions)
    val vars = body.freeVars.toList.sorted.map(_Variable.apply)
    if vars.sizeIs > maxVars then
      s"$command: too many variables (${vars.size}); the limit is $maxVars"
    else
      val names  = vars.map(_.variable)
      val widths = names.map(n => math.max(n.length, minWidth))
      def row(cells: List[String], result: String): String =
        val vals = cells.zip(widths).map((c, w) => c.padTo(w, ' ')).mkString(" ")
        if vals.isEmpty then s"| $result" else s"$vals | $result"
      val header = row(names, e.toString)
      val data   = rows(body, vars)
      val lines  = data.map { (assignment, result) =>
        row(names.map(assignment), result.getOrElse("?"))
      }
      val note =
        if data.exists(_._2.isEmpty) then
          nonProposition(body).map { atom =>
            val over = if command == "truth" then "booleans" else "false, unknown or true"
            s"\n  note: $command enumerates names as $over; ${Conventional.render(atom, _ => None)} is not a proposition"
          }.getOrElse("")
        else ""
      (header +: lines).mkString("\n") + note

  /** The first operand of a formula, read left to right through the connectives, that is neither a name
   *  nor a truth value and holds a name -- a relation or an arithmetic node, which no assignment of
   *  truth values to its names can reduce (F_0327).  A closed one reduces by itself and is no culprit. */
  private def nonProposition(e: _Expression): Option[_Expression] = e match
    case And(a, b)     => nonProposition(a).orElse(nonProposition(b))
    case Or(a, b)      => nonProposition(a).orElse(nonProposition(b))
    case Xor(a, b)     => nonProposition(a).orElse(nonProposition(b))
    case Implies(a, b) => nonProposition(a).orElse(nonProposition(b))
    case Iff(a, b)     => nonProposition(a).orElse(nonProposition(b))
    case Not(a)        => nonProposition(a)
    case _: _Variable | _: _Value => None
    case other         => Option.when(other.freeVars.nonEmpty)(other)

  /** Auto-binds the solved variable when `solve` produces a result at the REPL top level.
   *
   *  Single solution `v = rhs` -> bind `v`.
   *  Multiple solutions -> bind `v_1`, `v_2`, ... leaving `v` itself unbound.
   *  No solution -> `None` (falls back to `formatResult`).
   */
  private def tryAutoBindSolve(result: Either[_Expression, _Value]): Option[String] =
    result match
      case Left(_Equation(v: _Variable, rhs))
          if !Session.ReservedConstants.contains(v.variable)
          && !Parser.ReservedWords.contains(v.variable) =>
        Some(assign(v.variable, rhs))
      case Left(_Matrix(1, _, elems)) =>
        val equations = elems.collect { case _Equation(v: _Variable, rhs) => (v.variable, rhs) }
        if equations.size == elems.size && equations.map(_._1).distinct.size == 1 then
          val name = equations.head._1
          val lines = equations.zipWithIndex.map { case ((_, rhs), i) => assign(s"${name}_${i + 1}", rhs) }
          Some(lines.mkString("\n"))
        else None
      case _ => None

  /** Evaluates `e` with current definitions and bindings, auto-binding solve results. */
  private def evaluate(e: _Expression): String =
    resolveDerivativeBinders(e) match
      case Left(message) => message
      case Right(resolved) =>
        val expanded = withDefinitions(resolved)
        // ONE environment for the evaluation and its note (F_0212): `env` builds a new one per
        // call, and the heavy nodes remember their answer per environment, so the note reads the
        // solve `eval` ran instead of solving again.
        val here     = env
        val result   = expanded.eval(here)
        val shown    = inFull(e) {
          if containsSolve(e) then tryAutoBindSolve(result).getOrElse(formatResult(result))
          else formatResult(result)
        }
        val note = domainNote(result) + optimizeNote(expanded, result, here) + precisionNote(expanded) +
          rationalizeNote(expanded, result, here)
        // The LaTeX is offered only when the text says nothing the formula does not (issue
        // F_0020). A domain note is exactly such a thing -- it is prose, it is not in the
        // rendering, and it is the whole value of an answer that otherwise echoes itself
        // back -- so a front end substituting the formula for the text would undo 3.3 slice F.
        // The VALUE is still the answer, so it is recorded either way (D_0008): `lastResult`
        // feeds consumers that show it beside the text, which the F_0020 rule does not bind.
        if note.isEmpty then withLatex(result.toExpression)(shown)
        else
          resultOut = Some(result.toExpression)
          shown + note

  /** Explains a symbolic `limit` / definite integral when a domain violation is the reason.
   *
   *  A fallback that says nothing is the complaint this note exists to
   *  answer: `limit(ln(x), x, -1)` echoes itself back with no hint that `-1` is simply
   *  outside `ln`'s domain.
   *
   *  **Appended to the rendering, never folded into `eval`.**  The library's results stay
   *  byte-identical — this only adds a line to what the REPL prints, so nothing that already
   *  worked can start failing.
   */
  private def domainNote(result: Either[_Expression, _Value]): String =
    val note = result.left.toOption.flatMap(findDomainViolation)
    note.fold("")(n => s"\n  note: $n")

  /** Says when a relation between two exact values was decided by the working precision (F_0177).
   *
   *  Two exact values are equal when they agree to the working precision, since every irrational
   *  in the exact tier is carried to it; `(2^(1/2))^2 == 2` is `true` although the two sides differ
   *  by `1.2e-41`.  The note says so, so a reader knows the answer is not an exact identity and
   *  which setting it depends on.  Only a relation that IS the line's answer is annotated, the
   *  `optimizeNote` rule.
   */
  private def precisionNote(e: _Expression): String =
    val sides = e match
      case _Equation(l, r)      => Some((l, r))
      case _EqualityCheck(l, r) => Some((l, r))
      case c: _Comparison       => Some((c.lhs, c.rhs))
      case _                    => None
    sides.filter((l, r) => equalOnlyToWorkingPrecision(l, r, env)).fold("")(_ =>
      s"\n  note: the two sides agree to the working precision ($workingPrecision digits), not exactly")

  /** Offers `rationalize` when an exact input came back as decimals that look exact (F_0170).
   *
   *  In exact mode a demoting operation (`lu`, `eig`, a `Double` binding) answers in `Double`s,
   *  and a reader who knows the answer is rational had no way back.  The note says what
   *  `rationalize` would give, and only when **every** decimal of the answer looks like a small
   *  fraction ([[matrix.looksRational]]): an irrational is never offered as exact.  The owner's
   *  scope, "only if it looks rational".  The digits it converts at are [[matrix.rationalizeDigits]]'s,
   *  which since F_0240 are the bare call's default, so the offer is exactly what
   *  `rationalize(...)` gives.  Not while `load` replays a script, whose output is a
   *  transcript; an appended note also clears the LaTeX channel, as every note does (F_0020).
   */
  private def rationalizeNote(e: _Expression, result: Either[_Expression, _Value], env: Environment): String =
    val answer = result.toExpression
    val offered =
      // A solve's answer is a binding echo, and wrapping the solve in rationalize would bind again.
      if !exactMode || replaying || containsSolve(e) || containsNumericMethod(e) || !_Rational.containsExactIn(e, env) then None
      else for
        ds    <- matrix.decimalLeaves(answer) if ds.nonEmpty
        k     <- matrix.rationalizeDigits(ds)
        exact <- matrix.rationalizeExpr(answer, k).toOption
        // Not when rationalizing gives back the input (F_0293): the answer was the call echoed with
        // decimals the library itself invented, and the offer would only restate the question.
        if exact != e
      yield (k, exact)
    // The bare call's default digits are these since F_0240, so the offer names no digits.
    offered.fold(decimalNote(e, result)) { (_, exact) =>
      s"\n  note: the decimals look exact; if they are, rationalize(...) gives ${formatExpression(exact.eval(env).toExpression, false)}"
    } + longExactNote(e, result)

  /** Says that an exact value is shown as a decimal (F_0407, the owner's Decision 2): a fraction or surd
   *  with a part past `MaxDisplayDigits` prints as a decimal exactly like a `Double`, while it is carried
   *  exactly, or to the working precision when it is a reading of an irrational.  The test is the display's
   *  own fallback, so it needs no record of where the value came from.  Not for the call echoed back, nor
   *  while a script replays. */
  private def longExactNote(e: _Expression, result: Either[_Expression, _Value]): String =
    def parts(x: _Expression): List[(Int, Boolean)] = x match
      case r: _Rational => r.shownAsDecimalDigits.map((_, false)).toList
      case s: _Surd     => s.shownAsDecimalDigits.map((_, true)).toList
      case _: _Value    => Nil
      case other        => other.children.flatMap(parts)
    val answer = result.toExpression
    // F_0481: a dyadic line shows its fractions in full, so none is shown as a decimal.
    val found  = if replaying || answer == e || e.isInstanceOf[matrix._Dyadic] then Nil else parts(answer)
    if found.isEmpty then ""
    else
      val what = if found.exists(_._2) then "an exact value with parts of up to" else "an exact fraction of"
      s"\n  note: shown as a decimal: $what ${found.map(_._1).max} digits, correct at least to the working precision"

  /** Says that an answer under `exact on` is a decimal approximation (F_0273, the owner's decision):
   *  a path with no exact method (`limit`'s numeric tiers, RK4, `pade`, `eig`) answers in `Double`, and
   *  the flag's promise is that this is never silent.  Not for an answer that is the call echoed back,
   *  nor while a script replays; the `rationalize` offer, when it fires, says the same and replaces it. */
  private def decimalNote(e: _Expression, result: Either[_Expression, _Value]): String =
    // A `_Number` here is a Double (the exact values are its siblings, not its subclasses), and a
    // complex value or a dense matrix holds Doubles too.
    def hasDecimal(x: _Expression): Boolean = x match
      // An infinity is the answer itself, not a reading of one (F_0293: `limit(x^2, x, inf)` is `inf`).
      case n: _Number if n.d.isInfinite              => false
      // F_0424 (Leonardo_Training/L_0089): a complex value whose parts look rational prints with no decimal
      // (`eigen([[0, -1], [1, 0]])` is `[[-i, i]]`), and `rationalize`, which reads real decimals only, has no
      // offer to make for it, so the note would contradict the text it follows
      case c: _Complex if _Complex.parts(c).exists((p, q) => matrix.looksRational(p) && matrix.looksRational(q)) => false
      case _: _Number | _: _Complex | _: _MatrixValue => true
      case other                                       => other.children.exists(hasDecimal)
    val answer  = result.toExpression
    val decimal = exactMode && !replaying && !containsSolve(e) && answer != e && hasDecimal(answer)
    if decimal then "\n  note: a decimal approximation — no exact method answers this here" else ""

  /** Classifies the points `stationary` found, or says why `minimize` declined (F_0010) or a
   *  vector ODE integration did (F_0051).
   *
   *  The F_0052 Decision A mechanism, and 3.3 slice F's discipline: the library answers as
   *  it always would, and the REPL appends the reason in prose — so a reader learns *why*
   *  without a status code that would need a legend.  Only a call that IS the line's answer is
   *  annotated: nested inside a larger expression, the note would describe something the
   *  reader is not looking at.  `minimize` is re-run to get its reason, which costs a second
   *  solve on the decline path only.
   */
  private def optimizeNote(e: _Expression, result: Either[_Expression, _Value], env: Environment): String =
    noteText(e, result, env).fold("")(n => s"\n  note: $n")

  /** The text of [[optimizeNote]], without its prefix: what the tuple assignment reports for a
   *  declined right-hand side too (F_0405).
   *  @param e      the expression as written
   *  @param result its evaluation
   *  @param env    the bindings
   *  @return the note's text */
  private def noteText(e: _Expression, result: Either[_Expression, _Value], env: Environment): Option[String] =
    (e, result) match
      case (s: _Stationary, Left(points: _Matrix)) => classification(s, points)
      // F_0282: a periodic equation, or a scan that found more roots than it keeps, says the list is
      // partial.  Only when solve answered: an unsolved equation has no list to qualify.
      case (s: _Solve, Left(r)) if r != s => s.eq match
        case q: _Equation => equation.partialRootsNote(q, s.v, env)
        case _            => None
      // F_0286, the owner's decision: a generic limit says what it assumed.
      case (l: _Limit, r) if r != Left(l) =>
        val conditions = limitConditions(l.e, l.v, l.point, l.dir, env)
        Option.when(conditions.nonEmpty)(s"assuming ${conditions.mkString(", ")}")
      case (m: _Minimize, Left(_)) =>
        m.detailed(env).left.toOption.map(why => s"minimize declined: ${describeFailure(why)}")
      // F_0051: the vector ODE tier explains a decline the same way.
      case (o: _ODESystem, Left(_)) => o.detailed(env).left.toOption.map(odeDeclined("ode"))
      case (o: _ODE, Left(_))       => o.vectorDetail(env).flatMap(_.left.toOption).map(odeDeclined("ode"))
      case (s: _OdeStep, Left(_))   => s.detailed(env).left.toOption.map(odeDeclined("odeStep"))
      case (s: _OdeSolve, Left(_))  => s.detailed(env).left.toOption.map(odeDeclined("odeSolve"))
      // F_0053 Decision C: a declined qp says why, a solved one says which constraints bind --
      // the active set as information, which is what an experimenter at the prompt wants of it.
      // A solved qp under exact data answers a symbolic matrix of exact cells (F_0499), so the outcome is read
      // from the solve, not from the shape of the answer.
      case (q: _QP, _) =>
        Some(q.detailed(env).fold(why => s"qp declined: ${describeQp(why)}", r => activeConstraints(r.active)))
      // F_0417: a fuzzy system that does not build, or a step it declines, says why.
      case (f: logic._EvalFis, Left(_))     => f.detailed(env).left.toOption.map(w => s"evalfis declined: $w")
      case (f: logic._FuzzySystem, Left(_)) => f.detailed(env).left.toOption.map(w => s"fis declined: $w")
      // F_0448: a rounding to decimals of a number that stays unevaluated says why.
      case (r: scalar.RoundTo, Left(_)) => r.declined(env).map(w => s"round declined: $w")
      // F_0011: a linear program says why it declined, or its optimal value and what binds.
      case (l: _LP, Left(_: _LP)) => l.detailed(env).left.toOption.map(w => s"lp declined: ${describeLp(w)}")
      case (l: _LP, _) =>
        l.detailed(env).toOption.map(r => s"lp: optimal value ${formatExpression(r.objective, false)}; ${activeConstraints(r.active)}")
      // F_0066: a nonlinear program says why it declined, or how it got there and what binds.
      case (n: _Nlp, Left(_: _Nlp)) => n.detailed(env).left.toOption.map(w => s"nlp declined: ${describeNlp(w)}")
      case (n: _Nlp, Right(_))      => n.detailed(env).toOption.map(nlpNote(n.vars, _))
      // F_0063: a fit says how it got there -- iterations, residual, what a bound held -- or why
      // it declined; the success note re-runs the solve, as qp's does.
      case (l: _LsqFit, Left(_: _LsqFit)) => l.detailed(env).left.toOption.map(w => s"lsqfit declined: ${describeLsq(w)}")
      case (l: _LsqFit, _)                => l.detailed(env).toOption.map(fitNote(l.params, _))
      case (c: _CurveFit, Left(_: _CurveFit)) => c.detailed(env).left.toOption.map(w => s"lsqfit declined: ${describeLsq(w)}")
      case (c: _CurveFit, _)                  => c.detailed(env).toOption.map(fitNote(c.params, _))
      // F_0322: two formulas that differ name the first row they differ on; one that could not be
      // decided says why.  Agreement carries no note.
      case (q: logic._Equivalent, Right(_Bool(false))) =>
        q.detailed(env).toOption.collect { case d: logic.EquivalenceVerdict.Differ => differNote(d) }
      case (q: logic._Equivalent, Left(_: logic._Equivalent)) =>
        q.detailed(env).left.toOption.map(w => s"equivalent declined: ${describeEquivalence(w)}")
      // F_0325 step 2: a minimal form says how many equally minimal ones there are (Decision B: one is
      // answered, so the reader is told it is one of several); a refusal says why.
      case (m: logic._MinimalForm, Left(_: logic._MinimalForm)) =>
        m.detailed(env).left.toOption.map(w => s"${m.kind.word} declined: ${describeMinimise(w)}")
      case (m: logic._MinimalForm, _) =>
        m.detailed(env).toOption.filter(_.count > 1).map(f =>
          s"${m.kind.word}: ${f.count} minimal forms exist; this is the first in canonical order")
      // F_0319: a root says how it got there -- iterations, residual, what a bound held -- or why it declined.
      case (r: _NSolve, Left(_: _NSolve)) => r.detailed(env).left.toOption.map(w => s"nsolve declined: ${describeRoot(w)}")
      case (r: _NSolve, _)                => r.detailed(env).toOption.map(rootNote(r.vars, _))
      // F_0079: a reduction or tabulation that declined on its range says so, instead of
      // echoing the call back with no hint that a cap or a non-whole bound was the reason.
      case (r: _Reduction, Left(_: _Reduction)) => r.declineReason(env).map(w => s"${r.kind.word} declined: $w")
      case (t: _Tabulate, Left(_: _Tabulate))   => rangeRefusal(t.lo, t.hi, env).map(w => s"tabulate declined: $w")
      // F_0005: a number-theory call says why it stays as written
      case (n: numbertheory._NumberTheory, Left(_: numbertheory._NumberTheory)) =>
        n.declineReason(env).map(w => s"${n.name} declined: $w")
      // F_0473: a readout that declined says why; one of a Double says its digits are the binary value's.
      case (d: _Decimal, Left(_: _Decimal)) => _Decimal.declineReason(d, env).map(w => s"decimal declined: $w")
      case (d: _Decimal, Right(_: _DecimalText)) if _Decimal.readsDouble(d, env) =>
        Some("the digits of a Double, the binary value nearest the number meant; under exact on a decimal is read exactly")
      case (t: _TabulateMatrix, Left(_: _TabulateMatrix)) =>
        _TabulateMatrix.refusal(t, env).map(w => s"tabulate declined: $w")   // F_0471
      // F_0348: a staircase integral that was not split says why -- a non-linear argument, or past
      // MaxStaircasePieces -- as every other budget decline at the prompt does.
      case (d: _DefIntegral, Left(_: _DefIntegral)) =>
        for
          lo <- d.low_limit.eval(env).toOption
          hi <- d.up_limit.eval(env).toOption
          w  <- Staircase.declineReason(d.e, d.v, lo, hi, env)
                  .orElse(gaussianDeclineReason(d.e, d.v, lo, hi))   // F_0536
        yield s"integral declined: $w"
      // F_0077: a series that declined says why -- above all when a derivative outgrew
      // MaxDerivativeNodes, which used to be a hang rather than a refusal.
      case (t: _Taylor, Left(_: _Taylor))   => t.detailed(env).left.toOption.map(w => s"taylor declined: $w")
      case (l: _Laurent, Left(_: _Laurent)) => l.detailed(env).left.toOption.map(w => s"laurent declined: $w")
      case (p: _Pade, Left(_: _Pade))       => p.detailed(env).left.toOption.map(w => s"pade declined: $w")
      // F_0141: a Fourier transform that does not converge on the imaginary axis says where the
      // pole is, rather than echoing the call as though no rule had fired.
      case (f: transform._Fourier, Left(_: transform._Fourier)) => f.declineReason(env).map(w => s"fourier declined: $w")
      // F_0495: a z-transform no rule reads says so, rather than echoing the call with no word.
      case (zt: transform._ZTransform, Left(_: transform._ZTransform)) => zt.declineReason(env).map(w => s"ztrans declined: $w")
      // F_0494: a model in an unknown function says why it was not transformed.
      case (l: transform._LaplaceUnknown, Left(_: transform._LaplaceUnknown)) =>
        l.declineReason(env).map(w => s"laplace declined: $w")
      case (f: transform._FourierCausal, Left(_: transform._FourierCausal)) =>
        f.declineReason(env).map(w => s"fourierCausal declined: $w")
      // F_0144: a dft or conv refused on its budget says which budget, rather than echoing back.
      case (d: transform._Dft, Left(_: transform._Dft)) =>
        d.declineReason(env).map(w => s"${if d.inverse then "idft" else "dft"} declined: $w")
      case (c: transform._Conv, Left(_: transform._Conv)) => c.declineReason(env).map(w => s"conv declined: $w")
      // F_0061: an SVD-based call on a real matrix that was refused -- past the work cap, a
      // non-finite entry, no certified convergence, or a bad rank tolerance -- says which.
      case (s: matrix._Svd, Left(_: matrix._Svd))   => s.declineReason(env).map(w => s"svd declined: $w")
      case (p: matrix._PInv, Left(_: matrix._PInv)) => p.declineReason(env).map(w => s"pinv declined: $w")
      case (r: matrix._Rank, Left(_: matrix._Rank)) => r.declineReason(env).map(w => s"rank declined: $w")
      case (c: matrix._Cond, Left(_: matrix._Cond)) => c.declineReason(env).map(w => s"cond declined: $w")
      // F_0242: a system left unevaluated says why -- inconsistent (naming the equation), not
      // determining every unknown, fewer equations than unknowns, or symbolic and over-determined.
      case (s: equation._SolveSystem, Left(_: equation._SolveSystem)) =>
        s.declineReason(env).map(w => s"solveSystem declined: $w")
      // F_0553: the inverse of a matrix whose singularity was lost in rounding answers, and says what it is.
      case (Inverted(m), Right(_: _MatrixValue)) if matrix.inverseIsNoise(m, env) =>
        Some("the matrix is singular to working precision (its cond is inf), so these entries are rounding noise; " +
          "with the matrix entered under exact on, the answer is decided exactly")
      // F_0232: a qr of dependent columns says so, rather than echoing the call.
      case (q: matrix._QRDecomposition, Left(_: matrix._QRDecomposition)) =>
        q.declineReason(env).map(w => s"qr declined: $w")
      // F_0405: the other decompositions say why too -- not square, a cell that is not a number, the
      // exact budget, a singular dense lu, no convergence, a defective matrix.
      case (l: matrix._LUDecomposition, Left(_: matrix._LUDecomposition)) =>
        l.declineReason(env).map(w => s"lu declined: $w")
      case (d: matrix._EigenDecomposition, Left(_: matrix._EigenDecomposition)) =>
        d.declineReason(env).map(w => s"eigen declined: $w")
      case (d: matrix._EigDecomposition, Left(_: matrix._EigDecomposition)) =>
        d.declineReason(env).map(w => s"eig declined: $w")
      case (d: matrix._JordanDecomposition, Left(_: matrix._JordanDecomposition)) =>
        d.declineReason(env).map(w => s"jordan declined: $w")
      // F_0170: a rationalize that declined names the value with no exact form, or the digits.
      case (r: matrix._Rationalize, Left(_: matrix._Rationalize)) =>
        r.declineReason(env).map(w => s"rationalize declined: $w")
      case (d: matrix._Dyadic, Left(_: matrix._Dyadic)) => d.declineReason(env).map(w => s"dyadic declined: $w")   // F_0481
      case (n: matrix._NullSpace, Left(_: matrix._NullSpace)) =>
        n.declineReason(env).map(w => s"${matrix.Subspace.keyword(n.which)} declined: $w")
      // F_0059: a linearisation refused at its operating point names the entry and the reason.
      case (l: control._Linearize, Left(_: control._Linearize)) =>
        l.detailed(env).left.toOption.map(w => s"linearize declined: ${describeLinearize(w)}")
      // F_0060: an identification or conversion refused says why -- above all when the data does
      // not excite the model, where a fit would have been numbers about rounding, not the plant.
      // F_0093: declineReason, not detailed, for the two nodes that also answer several outputs.
      case (n: control._Arx, Left(_: control._Arx)) =>
        n.declineReason(env).map(w => s"arx declined: ${describeArx(w)}")
      case (n: control._ArxRegressors, Left(_: control._ArxRegressors)) =>
        n.detailed(env).left.toOption.map(w => s"arxRegressors declined: ${describeArx(w)}")
      case (n: control._Arx2Tf, Left(_: control._Arx2Tf)) =>
        n.declineReason(env).map(w => s"arx2tf declined: ${describeArx(w)}")
      case (n: control._Arx2Ss, Left(_: control._Arx2Ss)) =>
        n.detailed(env).left.toOption.map(w => s"arx2ss declined: ${describeArx(w)}")
      // F_0092: the control analysis at the prompt says why it could not answer.
      case (n: control._TfPoles, Left(_: control._TfPoles)) => n.declineReason(env).map(w => s"tfpoles declined: $w")
      case (n: control._TfZeros, Left(_: control._TfZeros)) => n.declineReason(env).map(w => s"tfzeros declined: $w")
      // F_0501: damp at a pole at the origin, and arg(0), say why they stay as written.
      case (n: control._Damp, Left(_: control._Damp)) => n.declineReason(env).map(w => s"damp declined: $w")
      case (a: scalar.Arg, Left(_: scalar.Arg))       => a.declined(env).map(w => s"arg declined: $w")
      // F_0094: the rest of the analysis words say why they stay as written.
      case (n: control._DcGain, Left(_: control._DcGain))     => n.declineReason(env).map(w => s"dcgain declined: $w")
      // F_0491: a declined margin says why, and an answer says what its inf cells mean.
      case (n: control._Margin, Left(_: control._Margin))     => n.declineReason(env).map(w => s"margin declined: $w")
      case (n: control._Margin, answer)                       => answer.left.toOption.flatMap(n.noteFor)
      // F_0490: a declined Routh table says why, and a textbook one names its special rows.
      case (n: control._Routh, Left(_: control._Routh))       => n.declineReason(env).map(w => s"routhTable declined: $w")
      case (n: control._Routh, _)                             => n.note(env)
      // F_0492: the conversions between a model row and a transfer function, and the closed form of expm(A*t).
      case (n: control._Ss2tf, Left(_: control._Ss2tf))       => n.declineReason(env).map(w => s"ss2tf declined: $w")
      case (n: control._Tf2ss, Left(_: control._Tf2ss))       => n.declineReason(env).map(w => s"tf2ss declined: $w")
      case (n: transform._Expm, Left(_: transform._Expm))     => n.declineReason(env).map(w => s"expm declined: $w")
      case (n: control._Bode, Left(_: control._Bode))         => n.declineReason(env).map(w => s"bode declined: $w")
      case (n: control._Nyquist, Left(_: control._Nyquist))   => n.declineReason(env).map(w => s"nyquist declined: $w")
      case (n: control._D2c, Left(_: control._D2c))           => n.declineReason(env).map(w => s"d2c declined: $w")
      case (n: control._C2dModel, Left(_: control._C2dModel)) => n.declineReason(env).map(w => s"c2d declined: $w")
      case (n: control._IsStable, Left(_: control._IsStable)) =>
        n.declineReason(env).map(w => s"${if n.discrete then "isStableDiscrete" else "isStable"} declined: $w")
      case (n: control._C2d, Left(_: control._C2d)) => n.declineReason(env).map(w => s"c2d declined: $w")
      // F_0064: a simulation refused names the shape, the size or the step it overflowed at.
      case (n: control._Dlsim, Left(_: control._Dlsim)) =>
        n.detailed(env).left.toOption.map(w => s"dlsim declined: ${describeSim(w)}")
      // F_0065: a Riccati-family call says why -- above all when no stabilising solution exists.
      case (n: control._Riccati, Left(_: control._Riccati)) =>
        n.detailed(env).left.toOption.map(w => s"${control.RiccatiKind.keyword(n.kind)} declined: ${describeRiccati(w, n.kind)}")
      // F_0067: a draw or a PRBS that could not answer names the argument at fault.
      case (n: probability._Draw, Left(_: probability._Draw)) =>
        n.detailed(env).left.toOption.map(w => s"draw declined: ${describeSampling(w)}")
      case (n: probability._Prbs, Left(_: probability._Prbs)) =>
        n.detailed(env).left.toOption.map(w => s"prbs declined: ${describeSampling(w)}")
      case _ => None

  /** The matrix a line inverts: `inv(m)`, `m` to a negative power, or a division by `m` (F_0553). */
  private object Inverted:
    def unapply(e: _Expression): Option[_Expression] = e match
      case matrix.Inverse(m)                              => Some(m)
      case scalar.Power(m, _Number(k)) if k < 0           => Some(m)
      case scalar.Ratio(_, m)                             => Some(m)
      case _                                              => None

  /** The second-order test at each numeric stationary point, as one line of prose.
   *
   *  An extremum is called **local**, since the test reads only the point (F_0229): `(1, 1)` is a
   *  local minimum of `2x³ − 6xy + 3y²`, a function unbounded below. */
  private def classification(s: _Stationary, points: _Matrix): Option[String] =
    val names = s.vars.map(_.variable).mkString("(", ", ", ")")
    // each numeric row's own values, so the note writes a coordinate as the answer does (F_0366: under
    // `exact on` the answer read `x = 0` and the note `(0.0, 0.0)`)
    val rows = points.elems.grouped(points.cols).toList.take(points.rows).flatMap { row =>
      val coords = row.collect { case equation._Equation(v: _Variable, n @ _Number(_)) => v.variable -> n }
      Option.when(coords.size == row.size)(coords.toMap)
    }
    val parts = rows.map { cells =>
      val p  = cells.map((k, n) => k -> (n match { case _Number(d) => d; case _ => Double.NaN }))
      val at = s.vars.map(v => cells.get(v.variable).fold(v.variable)(formatExpression(_, false))).mkString("(", ", ", ")")
      // the objective the node analysed (F_0321): as written it may hold a `dot` or a `derive` whose
      // Hessian `derive` cannot take, and the second derivative of a rule-less node looped
      val what = classifyStationary(optimize.reduced(s.f, s.vars, env), s.vars, p, env) match
        case Some(StationaryKind.Minimum)    => "a local minimum"
        case Some(StationaryKind.Maximum)    => "a local maximum"
        case Some(StationaryKind.Saddle)     => "a saddle point"
        case Some(StationaryKind.Degenerate) => "not decided by the second-order test (singular Hessian)"
        case None                            => "not classified"
      s"$names = $at is $what"
    }
    Option.when(parts.nonEmpty)(parts.mkString("; "))

  /** A [[MinimizeFailure]] in prose.  Gradient norms are rendered in full, not at the session
   *  precision: at five decimals the norm that failed the certificate could print as `0`. */
  private def describeFailure(why: MinimizeFailure): String = why match
    case MinimizeFailure.InvalidInput(detail)           => detail
    case MinimizeFailure.NotEvaluable                   => "the objective or its gradient is not a real number at an iterate"
    case MinimizeFailure.LineSearchFailed(k)            => s"the line search found no acceptable step at iteration $k"
    case MinimizeFailure.MaxIterations(limit, g)        =>
      s"the iteration limit ($limit) was reached with the gradient norm at ${_Number.render(g)}"
    case MinimizeFailure.HessianNotPositiveDefinite(k)  =>
      s"the Hessian is not positive definite at iteration $k; newton needs a convex neighbourhood, bfgs does not"
    case MinimizeFailure.Unbounded                      => "the objective appears unbounded below"
    case MinimizeFailure.Stalled(g)                     =>
      s"progress stopped with the gradient norm at ${_Number.render(g)}, above the precision's tolerance"
    case MinimizeFailure.MethodTakesNoBounds(m)         =>
      s"${MinimizeMethod.keyword(m)} takes no bounds; use pbfgs or gd"
    case MinimizeFailure.NotAMinimum                    =>
      "the gradient vanishes there, but the point is a maximum or a saddle; start elsewhere"

  /** A successful fit in prose: the iterations, the residual, and why a covariance is absent. */
  private def fitNote(params: Vector[_Variable], r: LsqResult): String =
    val held = r.active.map(params(_).variable)
    val base = s"lsqfit: ${r.iterations} iterations, residual norm ${_Number.render(r.residualNorm)}"
    if held.nonEmpty then s"$base; ${held.mkString(", ")} held at a bound, so no covariance"
    else if r.covariance.isEmpty then s"$base; no covariance: as many residuals as parameters"
    else base

  /** The first row two formulas differ on, in prose (F_0322). */
  private def differNote(d: logic.EquivalenceVerdict.Differ): String =
    val at = d.assignment.toList.sortBy(_._1).map((n, v) => s"$n = $v").mkString(", ")
    val sides = s"the left side is ${d.left}, the right side is ${d.right}"
    if at.isEmpty then s"equivalent: not equivalent ($sides)" else s"equivalent: not equivalent at $at ($sides)"

  /** A [[logic.MinimiseFailure]] in prose (F_0325 step 2). */
  private def describeMinimise(why: logic.MinimiseFailure): String = why match
    case logic.MinimiseFailure.Graded =>
      "a graded truth value has no two-level form (the normal forms are crisp)"
    case logic.MinimiseFailure.TooManyAtoms(n, limit) => s"$n atoms exceed the limit of $limit"
    case logic.MinimiseFailure.OverBudget =>
      "the search passed its work budget (choosing a minimum cover is NP-hard)"

  /** An [[logic.EquivalenceFailure]] in prose (F_0322). */
  private def describeEquivalence(why: logic.EquivalenceFailure): String = why match
    case logic.EquivalenceFailure.TooManyNames(n, limit) => s"$n names exceed the table's limit of $limit"
    case logic.EquivalenceFailure.NotBoolean =>
      "a row does not reduce to true or false (a graded value, or a relation: names are enumerated as booleans)"

  /** A certified root in prose (F_0319): the iterations, the residual, and what a bound held. */
  private def rootNote(vars: Vector[_Variable], r: RootResult): String =
    val held = r.active.map(vars(_).variable)
    val base = s"nsolve: ${r.iterations} iterations, residual norm ${_Number.render(r.residual)}"
    if held.nonEmpty then s"$base; ${held.mkString(", ")} held at a bound" else base

  /** A [[RootFailure]] in prose. */
  private def describeRoot(why: RootFailure): String = why match
    case RootFailure.InvalidInput(detail) => detail
    case RootFailure.NotEvaluable         => "the system or its Jacobian is not a real number at the starting point"
    case RootFailure.SingularJacobian(rank, n) =>
      s"the Jacobian has numerical rank $rank of $n at the point, so the root is not isolated"
    case RootFailure.NotARoot(res) =>
      s"the iteration stopped where the residual is smallest but not a root (residual norm ${_Number.render(res)}); start elsewhere"
    case RootFailure.MaxIterations(limit, res) =>
      s"the iteration limit ($limit) was reached with residual norm ${_Number.render(res)}, above the precision's tolerance"
    case RootFailure.TooLarge(n) => s"$n unknowns exceed the work cap"

  /** An [[LsqFailure]] in prose.  The cosine is rendered in full, like a gradient norm. */
  private def describeLsq(why: LsqFailure): String = why match
    case LsqFailure.InvalidInput(detail) => detail
    case LsqFailure.NotEvaluable         => "the residual or its Jacobian is not a real number at the starting point"
    case LsqFailure.NotIdentifiable(rank, n) =>
      s"the parameters are not identifiable: the Jacobian has numerical rank $rank of $n at the solution, so the minimiser is not unique"
    case LsqFailure.MaxIterations(limit, c) =>
      s"the iteration limit ($limit) was reached with the residual's cosine to the Jacobian at ${_Number.render(c)}, above the precision's tolerance"
    case LsqFailure.Stalled(c) =>
      s"progress stopped with the residual's cosine to the Jacobian at ${_Number.render(c)}, above the precision's tolerance"
    case LsqFailure.TooLarge(m, n) => s"$m residuals in $n parameters exceed the work cap"

  /** A [[control.LinearizeFailure]] in prose. */
  private def describeLinearize(why: control.LinearizeFailure): String = why match
    case control.LinearizeFailure.InvalidInput(detail) => detail
    case control.LinearizeFailure.OutsideDomain(what, v, c) =>
      s"the operating point is outside the domain of $what — ${c.arg} ${describe(c.req)} (in ${v.variable})"
    case control.LinearizeFailure.NotReal(what) =>
      s"$what is not a real number at the operating point"

  /** A [[control.SimFailure]] in prose. */
  private def describeSim(why: control.SimFailure): String = why match
    case control.SimFailure.ShapeMismatch(detail) => detail
    case control.SimFailure.NotNumeric(what)      => what
    case control.SimFailure.TooLarge(detail)      => detail
    case control.SimFailure.Overflow(k)           =>
      s"the simulation left the finite numbers at step $k: the model is unstable over this horizon"

  /** A [[control.RiccatiFailure]] in prose, in the terms of the call that failed (F_0496): `kalmanGain` solves the
   *  regulator's equation for the dual pair `(Aᵀ, Cᵀ)`, so its missing solution is an estimator's.  `dlyap`'s
   *  decline is an unstable `A` or a stability proof that ran out (F_0507: `schurStable` gives up when a power passes
   *  `1e150` or stops being finite, or after 64 squarings), so it never claims an eigenvalue it did not find; a stable
   *  `A` whose solution is past the `Double` range is said so (F_0514). */
  private def describeRiccati(why: control.RiccatiFailure, kind: control.RiccatiKind): String = why match
    case control.RiccatiFailure.ShapeMismatch(detail) => detail
    case control.RiccatiFailure.NotNumeric(what)      => what
    case control.RiccatiFailure.NotSymmetric(what)    => s"$what must be symmetric"
    case control.RiccatiFailure.NotDefinite(what) =>
      if what == "Q" || what == "Qw" then s"$what must be positive semidefinite" else s"$what must be positive definite"
    case control.RiccatiFailure.NoStabilisingSolution => kind match
      case control.RiccatiKind.KalmanGain | control.RiccatiKind.KalmanStep =>
        "no stabilising solution exists: (A, C) is not detectable, or (A, Qw^1/2) has an uncontrollable mode on the unit circle"
      case control.RiccatiKind.Dlyap => "A is not stable, or its stability could not be proved"
      case control.RiccatiKind.Dare | control.RiccatiKind.Dlqr =>
        "no stabilising solution exists: (A, B) is not stabilisable, or (A, Q^1/2) has an unobservable mode on the unit circle"
    case control.RiccatiFailure.Uncertified(r) =>
      s"the solution failed its residual certificate (relative residual ${_Number.render(r)})"
    case control.RiccatiFailure.TooLarge(n) => s"the state dimension $n is past the cap of ${control.MaxRiccatiOrder}"
    case control.RiccatiFailure.Overflow =>
      "A is stable, but the solution left the finite numbers: it is past the Double range"

  /** A [[probability.SamplingFailure]] in prose. */
  private def describeSampling(why: probability.SamplingFailure): String = why match
    case probability.SamplingFailure.NotADistribution => "the first argument is not a distribution with numeric parameters"
    case probability.SamplingFailure.InvalidInteger(what) =>
      s"$what must be a whole number of at most 2^53 in size${if what == "the offset" then ", and not negative" else ""}"
    case probability.SamplingFailure.InvalidCount(n, cap) =>
      s"the count must be a whole number from 1 to $cap${notThis(n)}"
    case probability.SamplingFailure.InvalidOrder(o) =>
      s"the order must be a whole number from ${probability.MinPrbsOrder} to ${probability.MaxPrbsOrder}${notThis(o)}"
    case probability.SamplingFailure.Undefined(i) => s"the inverse cdf has no value for draw $i"

  /** `", not v"` for a number that was given, nothing for one that was not a number at all. */
  private def notThis(v: Double): String = if v.isNaN then "" else s", not ${_Number.render(v)}"

  /** A [[control.ArxFailure]] in prose. */
  private def describeArx(why: control.ArxFailure): String = why match
    case control.ArxFailure.InvalidOrders(detail) => detail
    case control.ArxFailure.ShapeMismatch(detail) => detail
    case control.ArxFailure.NotNumeric(what)      => what
    case control.ArxFailure.TooShort(n, rows, cols) =>
      s"the series is too short: $n samples give $rows equations for $cols coefficients"
    case control.ArxFailure.NotExcited(rank, cols) =>
      s"the data does not excite the model: the regressor matrix has numerical rank $rank of $cols"
    case control.ArxFailure.TooLarge(rows, cols) =>
      s"the regressor matrix would be ${rows}x$cols, past the size the library decomposes"
    case control.ArxFailure.NoState =>
      "a static gain (na = 0, nk = 0, nb = 1) has no state to realise"

  /** A [[QpFailure]] in prose.  The residual is rendered in full, as gradient norms are. */
  private def describeQp(why: QpFailure): String = why match
    case QpFailure.InvalidInput(detail) => detail
    case QpFailure.NotConvex            => "H has a negative eigenvalue, so the problem is not convex"
    case QpFailure.NotStrictlyConvex    =>
      "H is positive semidefinite but not definite: some direction costs nothing, and qp needs H positive definite"
    case QpFailure.Infeasible           => "the constraints admit no point"
    case QpFailure.Unbounded            =>
      "the objective falls without bound along a direction H gives no curvature and no constraint blocks"
    case QpFailure.MaxIterations(limit) => s"no optimum within $limit iterations"
    case QpFailure.Uncertified(r)       =>
      s"the final point failed the KKT check (relative residual ${_Number.render(r)})"
    case QpFailure.FeasibleStart(lp)    =>
      s"a semidefinite H needed an exact linear program to find or prove a feasible point, and it declined: ${describeLp(lp)}"

  /** An [[LpFailure]] in prose: the two verdicts the exact arithmetic proves, said as proofs. */
  private def describeLp(why: LpFailure): String = why match
    case LpFailure.InvalidInput(detail) => detail
    case LpFailure.Infeasible           => "no point satisfies the constraints (proved: the arithmetic is exact)"
    case LpFailure.Unbounded            => "the objective decreases without bound on the feasible set (proved)"
    case LpFailure.MaxIterations(limit) => s"no optimum within $limit pivots"
    case LpFailure.TooLarge(bits)       =>
      s"an exact coefficient grew to $bits bits, past the cap: exact arithmetic does not round, it grows"
    case LpFailure.MaxWork(budget)      =>
      s"no optimum within the work cap of $budget units: exact arithmetic on this problem costs more than the cap allows"

  /** An [[NlpFailure]] in prose.  Residuals are rendered in full, as gradient norms are. */
  private def describeNlp(why: NlpFailure): String = why match
    case NlpFailure.InvalidInput(detail) => detail
    case NlpFailure.NotEvaluable         => "the objective, a constraint or a derivative is not a real number at an iterate"
    case NlpFailure.Infeasible(k)        =>
      s"no feasible point was found (iteration $k); a local method cannot prove there is none, but gives no answer"
    case NlpFailure.Subproblem(k, w)     => s"the quadratic subproblem at iteration $k declined: ${describeQp(w)}"
    case NlpFailure.LineSearchFailed(k)  => s"the line search found no acceptable step at iteration $k"
    case NlpFailure.MaxIterations(limit, r) =>
      s"the iteration limit ($limit) was reached with the KKT residual at ${_Number.render(r)}"
    case NlpFailure.Stalled(r)           =>
      s"progress stopped with the KKT residual at ${_Number.render(r)}, above the precision's tolerance"

  /** A solved nonlinear program in prose: the iterations, the binding inequalities (one-based)
   *  with their multipliers, and the variables a bound holds. */
  private def nlpNote(vars: Vector[_Variable], r: NlpResult): String =
    val base = s"nlp: a KKT point after ${r.iterations} iterations"
    val ineq =
      if r.active.isEmpty then "no inequality is active"
      else "active: inequality " + r.active.map(j =>
        s"${j + 1} (multiplier ${formatExpression(_Number(r.inequalityMultipliers(j)), false)})").mkString(", ")
    val held = Option.when(r.bounded.nonEmpty)(s"; ${r.bounded.map(vars(_).variable).mkString(", ")} held at a bound")
    s"$base; $ineq${held.getOrElse("")}"

  /** The active constraints in words, one-based: `active: rows 1 and 2 of A; z2 at its lower bound`. */
  private def activeConstraints(active: Vector[QpConstraint]): String =
    def list(xs: Seq[String]): String =
      if xs.size <= 1 then xs.mkString else xs.init.mkString(", ") + " and " + xs.last
    val rowsActive = active.collect { case QpConstraint.Row(k) => k }.sorted.map(k => (k + 1).toString)
    val bounds = active.collect {
      case QpConstraint.Lower(i) => (i, s"z${i + 1} at its lower bound")
      case QpConstraint.Upper(i) => (i, s"z${i + 1} at its upper bound")
    }.sortBy(_._1).map(_._2)
    val parts = Option.when(rowsActive.nonEmpty)(
                  (if rowsActive.size == 1 then "row " else "rows ") + list(rowsActive) + " of A").toList ++ bounds
    if parts.isEmpty then "no constraint is active" else "active: " + parts.mkString("; ")

  /** An [[OdeFailure]] in prose, prefixed by the call that declined.  Times and differences are
   *  rendered in full, as `describeFailure` renders gradient norms. */
  private def odeDeclined(call: String)(why: OdeFailure): String =
    val text = why match
      case OdeFailure.InvalidInput(detail)    => detail
      case OdeFailure.NotEvaluable(t)         => s"the right-hand side is not numeric at t = ${_Number.render(t)}"
      case OdeFailure.ShapeMismatch(r, c, n)  => s"the right-hand side is ${r}x$c, but the state is ${n}x1"
      case OdeFailure.NonFinite(t)            =>
        s"the state left the finite numbers at t = ${_Number.render(t)} (a stiff system needs an implicit method)"
      case OdeFailure.StepSizeUnderflow(t)    =>
        s"the adaptive step vanished at t = ${_Number.render(t)} (a stiff system or a singularity)"
      case OdeFailure.MaxSteps(limit)         => s"the step limit ($limit) was reached"
      case OdeFailure.NotCertified(d)         =>
        s"n and 2n steps disagree by ${_Number.render(d)}, above the precision's tolerance"
      case OdeFailure.TooManyRows(rows)       => s"the trajectory would have $rows rows; use a larger h"
    s"$call declined: $text"

  /** The first unevaluated limit or definite integral whose point leaves its own domain. */
  private def findDomainViolation(e: _Expression): Option[String] =
    def check(f: _Expression, v: _Variable, points: List[_Expression], what: String): Option[String] =
      points.flatMap(p => p.eval(env) match
                            case Right(_Number(d)) if !d.isNaN && !d.isInfinite =>
                              violatedAt(f, v, d, env).map(c => (d, c))
                            case _ => None)
            .headOption
            // "outside its real domain", not "undefined" (F_0297): a fractional power or a logarithm of a
            // negative number has a principal complex value; the requirement is the real domain's.
            .map { (d, c) => s"$f is outside its real domain at ${v.variable} = $d — ${c.arg} ${describe(c.req)} ($what)" }

    e match
      case l: _Limit       => check(l.e, l.v, List(l.point), "limit point")
      case d: _DefIntegral => check(d.e, d.v, List(d.low_limit, d.up_limit), "integration limit")
      case _               => e.children.flatMap(findDomainViolation).headOption

  /** The definitions substituted into `e`, operators re-dispatched as the parser would have
   *  (F_0089).
   *
   *  Substitution can put a matrix literal where a name was — an exact matrix is stored as a
   *  definition — and the scalar node the name was parsed into cannot multiply it.
   *  `Parser.redispatch` rebuilds it as the node the substituted text would have parsed to,
   *  evaluating nothing. The one step every path that substitutes and then evaluates shares;
   *  `simplify`/`expand` reach the same answers through [[resolveMatrixOps]].
   */
  private def withDefinitions(e: _Expression): _Expression =
    Parser.redispatch(expandedDefinitions(e))

  /** `e` with the definitions substituted, and then every derivative or integral binder that
   *  names a definition resolved by the chain rule (F_0185).  Resolving only the line as typed
   *  missed a binder inside a STORED definition: `q := derive(g, f)` kept `f` as the binder, the
   *  substitution removed `f` from the body, and `q`, `simplify` and `samples` answered 0.  A binder
   *  that cannot be resolved is left as it was — the line as typed already reported why. */
  private def expandedDefinitions(e: _Expression): _Expression =
    val s = expandDifferentiatingFirst(e, Set.empty)
    resolveDerivativeBinders(s).getOrElse(s)

  /** The definitions substituted into `e`, except that a derivative or vector operator whose variable
   *  names a definition is **taken first** (F_0280, the owner's decision): its body is expanded with
   *  those variables withheld, and when one of them still appears the operator is computed there and
   *  only then are the variables substituted.  With `x := cos(t)`, `y := sin(t)`, `derive(x^2 + y^2, x)`
   *  is `2x` = `2cos(t)` — substituting first made it the derivative of `cos²t + sin²t` in a variable it
   *  no longer held, a silent `0`, and `grad` the zero vector.  A body in which the variable does not
   *  appear (`derive(g, f)`, `g := sin(x)^2`, `f := sin(x)`) is left for the chain rule
   *  ([[resolveDerivativeBinders]], F_0185), which differentiating first would turn into `0`.
   *  Otherwise exactly `substitute`: a name already being expanded is not expanded again.
   *
   *  @param e        the expression
   *  @param withheld definitions not to substitute (the variables of an enclosing operator)
   *  @return the expanded expression
   */
  private def expandDifferentiatingFirst(e: _Expression, withheld: Set[String]): _Expression =
    def loop(e: _Expression, held: Set[String], seen: Set[String]): _Expression = e match
      case _Variable(n) if definitions.contains(n) && !held(n) && !seen(n) =>
        loop(definitions(n), held, seen + n)
      case d: _Derivative if definitions.contains(d.v.variable) && !held(d.v.variable) =>
        val body = loop(d.e, held + d.v.variable, seen)
        if dependsOn(body, d.v) then loop(derive(body, d.v), held, seen) else _Derivative(body, d.v)
      case op: vector._VectorOperator if op.coords.exists(c => definitions.contains(c.variable) && !held(c.variable)) =>
        val vars = op.coords.collect { case c if definitions.contains(c.variable) => c.variable }.toSet
        val body = loop(op.e, held ++ vars, seen)
        if vars.exists(n => dependsOn(body, _Variable(n))) then
          loop(op.rebuild(List(body)).eval(emptyEnv).toExpression, held, seen)
        else op.rebuild(List(body))
      case other => other.rebuild(other.children.map(loop(_, held, seen)))
    loop(e, withheld, Set.empty)

  /** Whether `v` still appears in `body` once every other definition is expanded: the case
   *  [[expandDifferentiatingFirst]] takes, which the chain rule must leave alone. */
  private def appearsWhenHeld(body: _Expression, v: _Variable): Boolean =
    dependsOn(expandDifferentiatingFirst(body, Set(v.variable)), v)

  /** Carry out matrix algebra before simplify/expand: scalar Sum/Product/Ratio nodes
   *  whose operands are matrix-shaped — a matrix literal, a matrix operation node, or
   *  a variable bound to a matrix value — are re-typed to the matrix operations and
   *  reduced, so `C = A * B` then `simplify C` executes the multiplication and hands
   *  simplify a `_Matrix` whose elements it simplifies one by one (`_ElementWise`).
   *  Purely scalar sub-expressions are untouched: `simplify x + 0` keeps ignoring
   *  numeric bindings. Matrix operands, by contrast, must be resolved through the
   *  session bindings — executing `A * B` is impossible without knowing `A` and `B`.
   */
  private def resolveMatrixOps(e: _Expression): _Expression =
    val localEnv = env
    def isMatrixish(x: _Expression): Boolean = x match
      case _: _Matrix | _: _MatrixOperation | _: _MatrixValue => true
      case v: _Variable => localEnv.get(v.variable).exists(_.isInstanceOf[_MatrixValue])
      case _            => false

    val rec = e.rebuild(e.children.map(resolveMatrixOps))
    rec match
      case Sum(a, b) if isMatrixish(a) || isMatrixish(b)     => MatSum(a, b).eval(localEnv).toExpression
      case Product(a, b) if isMatrixish(a) && isMatrixish(b) => MatProduct(a, b).eval(localEnv).toExpression
      case Product(a, b) if isMatrixish(b)                   => MatScale(a, b).eval(localEnv).toExpression
      case Product(a, b) if isMatrixish(a)                   => MatScale(b, a).eval(localEnv).toExpression
      case Ratio(a, b) if isMatrixish(a) && !isMatrixish(b)  => MatScale(Ratio(_Number(1), b), a).eval(localEnv).toExpression
      case Ratio(a, b) if isMatrixish(a) && isMatrixish(b)   => MatProduct(a, Inverse(b)).eval(localEnv).toExpression
      case Ratio(a, b) if isMatrixish(b)                     => MatScale(a, Inverse(b)).eval(localEnv).toExpression
      // The scalar results of a matrix operand, `det` and F_0039/F_0160/F_0162/F_0173's four, read
      // the session's matrices exactly as `det` always has.
      case d @ (_: Determinant | _: _Dot | _: _Trace | _: _Norm | _: _SizeAlong) => d.eval(localEnv).toExpression
      case m: _MatrixOperation                               => m.eval(localEnv).toExpression
      case other                                             => other

  /** Rewrites derivative/integral binders that name a *definition* via the chain rule.
   *
   *  `d/df` where `f` names a definition: the binder is never substituted, so left
   *  alone the derivative would be taken with respect to a variable that no longer
   *  occurs in the substituted body — a silent 0.  Rewrites via the chain rule:
   *  `dg/df = (dg/dx) / (df/dx)` over the definition's single free variable `x`.
   *  Definitions with zero or several free variables are rejected with a message
   *  (`Left`).  The same logic applies to `_Integral` binders (change-of-variable),
   *  while `_DefIntegral` with a definition binder is rejected outright.
   *
   *  @param e the expression to rewrite
   *  @return `Right(rewritten)` on success; `Left(message)` when a binder cannot be resolved
   */
  private def resolveDerivativeBinders(e: _Expression): Either[String, _Expression] = e match
    // A body in which the binder appears is differentiated first (F_0280): leave it as written.
    case _Derivative(body, v) if definitions.contains(v.variable) && appearsWhenHeld(body, v) =>
      resolveDerivativeBinders(body).map(b => _Derivative(b, v))
    case _Derivative(body, v) if definitions.contains(v.variable) =>
      resolveDerivativeBinders(body).flatMap { b =>
        val fbody = substitute(definitions(v.variable), definitions)
        fbody.freeVars.toList.sorted match
          case x :: Nil => Right(Ratio(_Derivative(b, _Variable(x)), _Derivative(fbody, _Variable(x))))
          case Nil      => Left(s"cannot derive with respect to '${v.variable}': its definition has no free variables")
          case vars     => Left(s"cannot derive with respect to '${v.variable}': its definition has several free variables ${vars.mkString("(", ", ", ")")}")
      }
    // Change-of-variable: integral g df = integral g * (df/dx) dx over f's single free variable x.
    // The derivative df/dx is evaluated eagerly so constant slopes fold immediately
    // (e.g. f := 2*x -> df/dx = 2, and simplify(g * 2) folds away the trivial product).
    // _DefIntegral with a definition binder is rejected because its bounds are stated
    // in terms of f and would need to be back-solved via the definition, which is out of scope.
    case _Integral(body, v) if definitions.contains(v.variable) =>
      resolveDerivativeBinders(body).flatMap { b =>
        val fbody = substitute(definitions(v.variable), definitions)
        fbody.freeVars.toList.sorted match
          case x :: Nil =>
            val deriv = _Derivative(fbody, _Variable(x)).eval(emptyEnv).toExpression
            Right(_Integral(simplify(Product(b, deriv)), _Variable(x)))
          case Nil  => Left(s"cannot integrate with respect to '${v.variable}': its definition has no free variables")
          case vars => Left(s"cannot integrate with respect to '${v.variable}': its definition has several free variables ${vars.mkString("(", ", ", ")")}")
      }
    case _DefIntegral(_, v, _, _) if definitions.contains(v.variable) =>
      Left(s"cannot compute a definite integral with respect to '${v.variable}': it is a definition; use the underlying variable directly")
    case other =>
      other.children.map(resolveDerivativeBinders).partitionMap(identity) match
        case (message :: _, _) => Left(message)
        case (Nil, children)   => Right(other.rebuild(children))

  /** Binds `name` to `rhs`, choosing between a numeric binding and a late-bound definition.
   *
   *  Resolves derivative binders and substitutes definitions before folding, so
   *  `q := derive(p, x)` (where `p` is a definition) differentiates the substituted
   *  body rather than treating `p` as an unknown constant.  The raw `rhs` is stored
   *  for a definition, keeping it late-bound.
   *
   *  @param name the variable name to bind
   *  @param rhs  the right-hand side expression (raw, not yet substituted)
   *  @return the display string `"name := value"` or an error message
   */
  /** `name(p₁, …) := body` (F_0294, the owner's decision): a definition whose `name(e, …)` is an
   *  application.  The body is stored as an ordinary definition, so bare `name` keeps meaning the
   *  body, late-bound; the parameter list goes beside it.  The names are checked as an assignment's
   *  are, and a parameter may not repeat or be the function's own name.
   *
   *  @param name   the function's name
   *  @param params its parameters, in order
   *  @param rhs    the body's text
   *  @return the echo, or why the definition is refused
   */
  private def defineFunction(name: String, params: List[String], rhs: String): String =
    val reserved = (n: String) => Session.ReservedConstants.contains(n) || Parser.ReservedWords.contains(n)
    if reserved(name) then s"cannot assign to '$name': it is a reserved word"
    else params.find(reserved) match
      case Some(p)                                   => s"cannot use '$p' as a parameter: it is a reserved word"
      case None if params.distinct.sizeIs != params.size => s"a parameter of '$name' is named twice"
      case None if params.contains(name)             => s"'$name' cannot be its own parameter"
      case None => withParsed(rhs) { body =>
        introduce(List(name))
        definitions = definitions + (name -> body)
        bindings    = bindings - name
        parameters  = parameters + (name -> params)
        s"${signature(name)} := ${plain(body)}"
      }

  /** A single assignment typed at the prompt: [[assign]], then the exact-mode notes its
   *  right-hand side would get as a line of its own (F_0406).
   *
   *  `M := inv(A)` under `exact on` echoed the matrix with no `rationalize` offer, which `inv(A)`
   *  alone carries: the note that says the decimals are an approximation vanished exactly where a
   *  result is kept.  The right-hand side is evaluated before the binding lands, so a formula
   *  naming its own target reads the old value, as the prompt would; outside exact mode, and
   *  while a script replays, nothing more is evaluated.  Only the exact-mode notes: a decline
   *  reason would describe a late-bound definition's formula NOW, which a later binding may change.
   *  @param name the name assigned
   *  @param rhs  the right-hand side
   *  @return the echo, then the note when there is one */
  private def assignAtPrompt(name: String, rhs: _Expression): String =
    val note = resolveDerivativeBinders(rhs).toOption.fold("")(resolved => exactNotes(withDefinitions(resolved)))
    assign(name, rhs) + note

  /** The exact-mode notes of an evaluated right-hand side, `""` outside exact mode or during a
   *  replay, where the evaluation is skipped (F_0406).
   *  @param expanded the right-hand side with the definitions substituted
   *  @return the note line, or `""` */
  private def exactNotes(expanded: _Expression): String =
    if !exactMode || replaying then ""
    else
      val here = env
      rationalizeNote(expanded, expanded.eval(here), here)

  private def assign(name: String, rhs: _Expression): String =
    // Before the binding lands, or `isNewName` would already see it (issue F_0030). The name
    // an assignment creates appears in no expression, so `parsed` cannot have collected it.
    introduce(List(name))
    inFull(rhs) { resolveDerivativeBinders(rhs) match
      case Left(message) => message
      case Right(resolved) =>
        withDefinitions(resolved).eval(emptyEnv) match
          case Right(value) =>
            bindings = bindings + (name -> value)
            definitions = definitions - name
            s"$name := ${echoCell(value)}"
          case Left(_) =>
            definitions = definitions + (name -> rhs)
            bindings = bindings - name
            constantMatrix(resolved) match
              case Some(m) => s"$name := ${formatExpression(m, prettyMatrix)}"
              case None    => s"$name := ${plain(rhs)}${valueNote(resolved)}"
    }

  /** The matrix of values a definition's formula computes when the formula names nothing, else
   *  `None` (F_0243).
   *
   *  An exact matrix is the symbolic `_Matrix` carrier and never a `_Value`, so `A := [[1, 2],
   *  [3, 4]]` in exact mode is a *definition*, and its echo was the formula's text: one line under
   *  `pretty on`, and `H := transpose(...)` showed the call.  Such a definition echoes the matrix
   *  instead, exactly as a value binding's echo does; it is still stored, and saved, as the
   *  formula.  Evaluated with the session's settings, so an irrational cell is shown at the
   *  session's working precision; a formula with a name in it keeps its echo and note.
   */
  private def constantMatrix(resolved: _Expression): Option[_Expression] =
    if resolved.freeVars.nonEmpty then None
    else withDefinitions(resolved).eval(env) match
      case Left(m: _Matrix) if isComputed(m) => Some(m)
      case _                                 => None

  /** The value a definition's formula has NOW, as a note line, or `""` (F_0223).
   *
   *  `L := chol(G)` is a definition because its formula names `G`, and so is `M := chol(B)` for a
   *  `B` that `chol` refuses: both echo the formula, and only this line tells the reader which
   *  computed.  Evaluated with the current bindings, so it is what the name would answer if typed
   *  next; the definition itself stays late-bound.  The domain-note discipline: appended, never
   *  folded into the binding, and suppressed while `load` replays a script, whose output is a
   *  transcript.  An assignment fills no LaTeX channel, so there is none to clear.
   */
  private def valueNote(resolved: _Expression): String =
    // A formula naming nothing is a definition only because an exact matrix is the symbolic
    // carrier (`G := [[4, 2], [2, 3]]` in exact mode); `assign` echoes the matrix it computes
    // in place of the formula (F_0243), so a note would repeat it.
    if replaying || resolved.freeVars.isEmpty then ""
    else withDefinitions(resolved).eval(env) match
      case Right(value)               => "\n" + formatAfter("  = ", value, prettyMatrix)
      case Left(m) if isComputed(m)   => "\n" + formatAfter("  = ", m, prettyMatrix)
      case Left(_)                    => ""

  /** Whether an unevaluated result is nevertheless a computed value: a matrix whose every cell
   *  is one.  An exact matrix is the symbolic `_Matrix` carrier and never a `_Value`, so without
   *  this the exact `chol(G)` F_0223 was filed for would read as refused; a row of factors
   *  (`lu`'s `[[L, U, P]]`) qualifies through its cells. */
  private def isComputed(e: _Expression): Boolean = e match
    case _: _Value    => true
    case m: _Matrix   => m.elems.forall(isComputed)
    case _            => false

  /** Freezes the simplified+evaluated result of `rhs` into `name` (the `consolidate` command).
   *
   *  Unlike `assign`, which stores the raw body for late-binding, `consolidate`
   *  snapshots the simplified expression with the current bindings applied.  A fully
   *  numeric result becomes a value binding; a residual symbolic result is stored as a
   *  frozen definition — the simplified expression as it stands now, not the raw body.
   *  Because the stored body is already fully substituted, a later redefinition of a
   *  dependency cannot change it, and a `:save`/`:load` round-trip reproduces the
   *  identical definition entry.
   *
   *  @param name  the variable name to freeze into
   *  @param rhs   the right-hand side expression (inner of `consolidate(...)`)
   *  @return the display string `"name := value"` or an error message
   */
  private def consolidate(name: String, rhs: _Expression): String =
    introduce(List(name))   // before the binding lands -- see `assign` (issue F_0030)
    resolveDerivativeBinders(rhs) match
      case Left(message) => message
      case Right(resolved) =>
        val prepared = simplify(resolveMatrixOps(expandedDefinitions(resolved)))
        prepared.eval(env) match
          case Right(value) =>
            bindings = bindings + (name -> value)
            definitions = definitions - name
            s"$name := ${echoCell(value)}"
          case Left(expr) =>
            val frozen = simplify(expr)
            definitions = definitions + (name -> frozen)
            bindings = bindings - name
            s"$name := ${plain(frozen)}"

  /** Handles tuple assignment `L, U, P := lu(A)`: binds multiple names to a 1*n row result.
   *
   *  The row may be a symbolic `_Matrix` (the decompositions' row of factors) or a dense one
   *  (`r, c := size(A)`, F_0173), whose cells bind as numbers.
   *
   *  @param names the list of variable names (left-hand side of the tuple)
   *  @param rhs   the right-hand side expression (must evaluate to a 1*n row)
   *  @return newline-joined display strings for each binding, or an error message
   */
  private def multiAssign(names: List[String], rhs: _Expression): String =
    names.find(Session.ReservedConstants.contains) match
      case Some(bad) => s"cannot assign to '$bad': it is a built-in constant"
      case None =>
        names.find(Parser.ReservedWords.contains) match
          case Some(bad) => s"cannot assign to '$bad': it is a reserved word"
          case None =>
            resolveDerivativeBinders(rhs) match
              case Left(message) => message
              case Right(resolved) =>
                val expanded = withDefinitions(resolved)
                val here     = env
                val result   = expanded.eval(here)
                val row = result match
                  case Left(_Matrix(1, _, elems))                => Some(elems)
                  case Right(v: _MatrixValue) if v.rows == 1    => Some(_Matrix.fromValue(v).elems)
                  case _                                         => None
                row match
                  case Some(elems) if elems.size == names.size =>
                    // The note once, after the last name, from the row the prompt would show (F_0406).
                    val note = if !exactMode || replaying then "" else rationalizeNote(expanded, result, here)
                    names.zip(elems).map((name, elem) => assign(name, elem)).mkString("\n") + note
                  case Some(elems) =>
                    s"tuple assignment: ${names.size} names on the left but ${elems.size} elements on the right"
                  case None =>
                    // F_0405: a call that declined says why, rather than advising the call it is.  Only
                    // a refusal -- the node echoed back -- so no success note stands in for the error.
                    val declined = result match
                      case Left(echo) if echo.getClass == expanded.getClass => noteText(expanded, result, here)
                      case _                                               => None
                    declined.fold(
                      s"tuple assignment: right-hand side must evaluate to a 1xn row (use lu, qr, eig, jordan, eigen)")(
                      w => s"tuple assignment: $w")

  /** Samples an expression over a range, returning the POINTS rather than a rendering of them.
   *
   *  This is the `samples` command's argument syntax — `<expr> <var> <lo> <hi> [<n>]`, exactly
   *  the text that follows the keyword — resolved to data.  [[doSamples]] renders it as the
   *  tab-separated table the terminal REPL prints, and the browser front end (F_0003 phase 3)
   *  hands the same vector to a plotting library.
   *
   *  **The split is what keeps the two honest.**  A plotter cannot re-read the printed table:
   *  that text is rounded to the session's *display* precision, so parsing it back would plot
   *  a deliberately lossy copy of a full-precision computation.  Having one method own the
   *  argument parsing, the bounds validation and the sampling — with printing and drawing as
   *  two renderings of its result — is the same arrangement `logic.simplifyLogic` uses for its
   *  injected leaf pass, and it means a plot and a printed table can never disagree about what
   *  was sampled.
   *
   *  @param rest the command's arguments: `<expr> <var> <lo> <hi> [<n>]`
   *  @return the sampling, or the message explaining why nothing could be sampled
   */
  def samplePoints(rest: String): Either[String, Session.Samples] =
    sweepArgs(rest, "samples").flatMap { a => guarded {
      val v      = _Variable(a.variable)
      val points = sample(a.resolved, v, a.lo, a.hi, a.n, env)
      if points.sizeIs < a.n && wholeIndexedIn(a.resolved, v) then Left(wholeGridAdvice(a))
      else Right(Session.Samples(a.expr, a.variable, points))
    }}

  /** Refuses a continuous grid over an expression that has values only at whole numbers,
   *  naming the grid that would work (issue F_0044 step 2).
   *
   *  **Refusing beats drawing the few points the grid happened to hit.**  Those points are a
   *  true picture of nothing anyone asked for — their spacing is an artefact of where the step
   *  landed rather than of the function — and this project would rather decline than answer a
   *  different question confidently.  Re-gridding silently was the other candidate and was
   *  rejected for the same reason: it is the one option that can be wrong without saying so.
   *
   *  **The trigger is the STRUCTURE together with real loss**, never loss alone: `wholeIndexedIn`
   *  says the expression is whole-indexed, and `points < n` says this particular grid actually
   *  missed.  So a pole is never reported as a grid problem, and a grid that already lands on
   *  the integers — the very recipe below — is not refused, which is what keeps the advice
   *  honest rather than an obstacle.
   *
   *  @param a the parsed sweep arguments
   *  @return the message, carrying the whole-numbered bounds and count when one exists
   */
  private def wholeGridAdvice(a: Session.SweepArgs): String =
    val lo    = Math.ceil(a.lo).toLong
    val hi    = Math.floor(a.hi).toLong
    val count = hi - lo + 1
    val head  = s"samples: sum, product and tabulate need whole bounds, so ${a.expr} has a value " +
                s"only where ${a.variable} is a whole number"
    if count >= 2 && count <= Session.MaxSampleCount then
      s"$head\nnote: one point per integer plots it — try: ${a.expr} ${a.variable} $lo $hi $count"
    else s"$head, and no whole-numbered grid fits between ${a.lo} and ${a.hi}"

  /** The frequency sweep behind the browser's `bode` command (issue F_0004).
   *
   *  The same arguments as `samples`, read as a **frequency band** rather than a range: the
   *  grid is geometric and the phase is unwrapped, neither of which `sample` does.  A Bode
   *  diagram cannot be drawn from a linear grid — it would put almost every point in the last
   *  decade — nor from a wrapped phase, which jumps a full turn at the arctangent's branch cut.
   *
   *  @param rest the command's arguments: `<expr> <var> <wMin> <wMax> [<n>]`
   *  @return `(omega, dB, degrees)` triples, or the message explaining why there are none
   */
  def bodePoints(rest: String): Either[String, Session.Sweep] =
    sweepArgs(rest, "bode").flatMap { a => guarded(Right(
      Session.Sweep(a.expr, a.variable,
                    control.frequencyResponse(a.resolved, _Variable(a.variable),
                                              a.lo, a.hi, a.n, env))))
    }

  /** The Nyquist sweep — [[bodePoints]]'s grid, in rectangular coordinates (issue F_0004).
   *
   *  Returns `Session.Samples` rather than a type of its own because a Nyquist diagram *is*
   *  a set of plane coordinates, which is exactly what the `points` plot already draws — and
   *  draws with the axes locked to the same scale, without which the picture is wrong.
   *
   *  @param rest the command's arguments: `<expr> <var> <wMin> <wMax> [<n>]`
   *  @return `(real, imaginary)` pairs, or the message explaining why there are none
   */
  def nyquistPoints(rest: String): Either[String, Session.Samples] =
    sweepArgs(rest, "nyquist").flatMap { a => guarded(Right(
      Session.Samples(a.expr, a.variable,
                      control.nyquistSweep(a.resolved, _Variable(a.variable),
                                           a.lo, a.hi, a.n, env))))
    }

  /** The root locus behind the browser's `rlocus` command (F_0140): `samples`' argument syntax
   *  through the shared `sweepArgs`, read as a band of gains — geometric when it starts above
   *  zero — answering continuous branches with the open-loop poles and zeros for markers.
   *
   *  @param rest the command's arguments: `<G> <var> <kMin> <kMax> [<n>]`
   *  @return the locus, or the message explaining why there is none
   */
  def rootLocusPoints(rest: String): Either[String, Session.Locus] =
    sweepArgs(rest, "rlocus").flatMap { a =>
      // A locus needs two gains (F_0150): every refusal used to be reported as an improper plant.
      if a.n < 2 then Left(s"rlocus: <n> must be at least 2, got: ${a.n}")
      else guarded:
        control.rootLocusSweep(a.resolved, _Variable(a.variable), a.lo, a.hi, a.n, env)
          .map((bs, ps, zs) => Session.Locus(a.expr, a.variable, bs, ps, zs))
          .toRight(s"rlocus: ${a.expr} is not a proper rational function of ${a.variable} with numeric coefficients, or no gain in the band gave a full set of closed-loop poles")
    }

  /** The binned sample behind the browser's `hist` command (F_0135): `<expr> [<k>]`, the sample
   *  binned over its own range in `k` equal bins, Sturges' `⌈log₂ n⌉ + 1` when `k` is not given.
   *
   *  **The trailing count is read before the expression**, since `x 10` would otherwise parse as
   *  the product `x·10` — **but only when what precedes it is a sample** (F_0143): `y * 2` split
   *  into the sample `y *` and failed with a parse error that never said the `2` had been taken,
   *  so when the text before the integer is not a sample the whole text is read, with Sturges'
   *  bins.  A count that cannot be read is refused, never replaced by Sturges' rule, and a cell
   *  that is not a real number refuses the sample rather than being dropped from it.  A constant
   *  sample is given the unit range around its value, the one
   *  bin it fills.  The counts come from `statistics.binCounts`, so the figure and
   *  `bincounts(x, lo, hi, k)` at the prompt cannot disagree; the data is returned rather than
   *  printed, the [[samplePoints]] split, so a plotter never re-reads rounded text.
   *
   *  @param rest the command's arguments: `<expr> [<k>]`
   *  @return the bin edges and counts, or the message explaining why there are none
   */
  def histogramBins(rest: String): Either[String, Session.Histogram] =
    // The LAST whitespace-separated token, when it is a whole number: an `s"$e $k"` pattern
    // splits at the first space, which reads `[[2, 2, 2]] 1` as `[[2,` and `2, 2]] 1`.
    val trailingCount = """^(.*\S)\s+(\d+)$""".r

    // The sample's values, every cell a finite real number, or why not.
    def sample(exprStr: String): Either[String, Vector[Double]] =
      parsed(exprStr) { e =>
        val cells  = statistics.sampleOf(withDefinitions(e).eval(env))
        val values = cells.map(_.collect { case _Number(d) if !d.isNaN && !d.isInfinite => d })
        (cells, values) match
          case (Some(cs), Some(xs)) if xs.nonEmpty && xs.size == cs.size => Right(xs)
          case _ => Left(s"hist: $exprStr is not a sample of real numbers (a row, a column or a matrix)")
      }

    def binned(exprStr: String, xs: Vector[Double], kStr: Option[String]): Either[String, Session.Histogram] =
      val sturges = math.ceil(math.log(xs.size.toDouble) / math.log(2.0)).toInt + 1
      kStr.fold(Option(sturges))(_.toIntOption).filter(k => k >= 1 && k <= Session.MaxSampleCount) match
        case None => Left(s"hist: <bins> must be between 1 and ${Session.MaxSampleCount}, got: ${kStr.getOrElse(sturges)}")
        case Some(k) =>
          val (lo, hi) = if xs.min < xs.max then (xs.min, xs.max) else (xs.min - 0.5, xs.max + 0.5)
          // In halves, as `binCounts` (F_0150, F_0266): `hi − lo` overflows for a sample spanning the
          // `Double` range, which gave a NaN edge and a figure with nothing in it.  A bin wider than
          // the largest `Double` cannot be drawn at all, and is refused with the reason.
          val halfWidth = (hi / 2 - lo / 2) / k
          if !(2 * halfWidth).isFinite then
            Left(s"hist: a bin over this range would be wider than the largest number; give more than $k bins")
          else
            statistics.binCounts(xs, lo, hi, k)
              .map(cs => Session.Histogram(exprStr, Vector.tabulate(k + 1)(i => if i == k then hi else (lo / 2 + i * halfWidth) * 2), cs))
              .toRight("hist: the sample could not be binned")

    rest.trim match
      case "" => Left("usage: hist <sample> [<bins>]")
      case whole @ trailingCount(e, k) =>
        sample(e.trim) match
          case Right(xs) => binned(e.trim, xs, Some(k))
          // Not a sample before the integer: the integer belongs to the expression.
          case Left(why) => sample(whole).fold(_ => Left(why), xs => binned(whole, xs, None))
      case whole => sample(whole).flatMap(binned(whole, _, None))

  /** A figure of `lines` as an SVG image, for a page rendered ahead of time (F_0238).
   *
   *  Each line is a drawing command in the command language: `plot`, `points`, `curve`,
   *  `arrows`, `polygon`, `hist`, `bode`, `nyquist` or `rlocus`, and a line may hold several
   *  separated by `;`.  **Every command in the call is one layer on shared axes**, the axes locked
   *  to one scale when any layer is geometry in the plane; a Bode diagram has two panels and is
   *  drawn alone.  The data is this session's, read exactly as the browser's figures read it, so a
   *  figure cannot disagree with a transcript, and the same text typed in the browser REPL draws
   *  the same figure there.
   *
   *  The three primitives only a figure needs: `arrows M` draws an arrow from the origin to each
   *  column of the `2×n` matrix `M`; `polygon M` fills the polygon whose vertices are its columns;
   *  `curve E t lo hi [n]` traces the `2×1` column `E` as `t` runs over `[lo, hi]`, so
   *  `curve A*[[cos(t)], [sin(t)]] t 0 6.2832 ; arrows A` is the unit circle's image under `A`
   *  with `A`'s columns.  The image uses the reference palette on a light surface, carries a
   *  legend for two or more layers, and embeds no font.
   *
   *  @param lines the drawing commands
   *  @return the `<svg>` document, or the message explaining why nothing could be drawn
   */
  def figure(lines: String*): Either[String, String] = figurePlot(lines).map(Svg.render)

  /** The layers of `lines` (F_0238): what [[figure]] renders and what the browser draws for a line
   *  of drawing commands, so the two cannot read one line differently.
   *
   *  @param lines the drawing commands, `;` separating layers within a line
   *  @return the figure, or why nothing can be drawn
   */
  private[leonardo] def figurePlot(lines: Seq[String]): Either[String, Figure.Plot] =
    val commands = lines.flatMap(_.split(';')).map(_.trim).filter(_.nonEmpty).toVector
    val read = commands.foldLeft[Either[String, Vector[(Figure.Layer, String, String)]]](Right(Vector.empty)) {
      (acc, c) => acc.flatMap(ls => figureLayer(c).map(ls :+ _))
    }
    read.flatMap { parts =>
      val layers = parts.map(_._1)
      def title(ts: Vector[String]): String = ts.distinct match
        case Vector(t) => t
        case _         => ""
      if layers.isEmpty then Left("figure: nothing to draw")
      else if layers.sizeIs > 1 && layers.exists(_.isInstanceOf[Figure.Layer.Bode]) then
        Left("figure: a Bode diagram has two panels of its own and is drawn alone")
      else Right(Figure.Plot(layers, title(parts.map(_._2)), title(parts.map(_._3))))
    }

  /** One drawing command as a layer, with the axis titles it would have alone. */
  private def figureLayer(command: String): Either[String, (Figure.Layer, String, String)] =
    // The sampler's messages name `samples`; re-point them at the word actually written.
    def named(word: String)(why: String): String = why.replace("samples:", s"$word:").replace("usage: samples", s"usage: $word")
    def nonEmpty[A](word: String, pts: Vector[A]): Either[String, Vector[A]] =
      if pts.isEmpty then Left(s"$word: no finite values in range") else Right(pts)
    command match
      case s"plot $rest" =>
        samplePoints(rest).left.map(named("plot")).flatMap(r =>
          nonEmpty("plot", Figure.finite(r.points)).map(p => (Figure.Layer.Line(r.expr, p, inPlane = false), r.variable, r.expr)))
      case s"points $rest" =>
        samplePoints(rest).left.map(named("points")).flatMap(r =>
          nonEmpty("points", Figure.finite(r.points)).map(p => (Figure.Layer.Markers(r.expr, p), "Re", "Im")))
      case s"curve $rest" =>
        curvePoints(rest).flatMap(r => nonEmpty("curve", r.points).map(p => (Figure.Layer.Line(r.expr, p, inPlane = true), "", "")))
      case s"arrows $rest" =>
        columnsOf(rest, "arrows", 1).map(p => (Figure.Layer.Arrows(rest.trim, p), "", ""))
      case s"polygon $rest" =>
        columnsOf(rest, "polygon", 3).map(p => (Figure.Layer.Polygon(rest.trim, p), "", ""))
      case s"hist $rest" =>
        histogramBins(rest).map(h => (Figure.Layer.Bars(h.expr, h.edges, h.counts), h.expr, "count"))
      case s"bode $rest" =>
        bodePoints(rest).flatMap(r => nonEmpty("bode", r.points).map(p => (Figure.Layer.Bode(s"${r.expr}   (${r.variable} → iω)", p), "", "")))
      case s"nyquist $rest" =>
        nyquistPoints(rest).flatMap(r =>
          nonEmpty("nyquist", Figure.finite(r.points)).map(p => (Figure.Layer.Markers(s"${r.expr}   (${r.variable} → iω)", p), "Re", "Im")))
      case s"rlocus $rest" =>
        rootLocusPoints(rest).map(l =>
          (Figure.Layer.Locus(l.expr, l.branches.map(Figure.finite), Figure.finite(l.poles), Figure.finite(l.zeros)), "Re", "Im"))
      case other =>
        val word = other.takeWhile(!_.isWhitespace)
        if Figure.Words.contains(word) then Left(s"usage: $word ${Figure.Usage(word)}")
        else Left(s"figure: '$word' is not a drawing command (${Figure.Words.mkString(", ")})")

  /** The trace behind `curve E t lo hi [n]` (F_0238): `E`, a `2×1` column, at each of `n` evenly
   *  spaced values of `t`.  `samples`' argument syntax through the shared `sweepArgs`; a value of
   *  `t` where `E` is not a column of two finite numbers is dropped, the `sample` rule, and a curve
   *  with none at all is refused naming the shape it needs.
   *
   *  @param rest the command's arguments: `<expr> <var> <lo> <hi> [<n>]`
   *  @return the points, or the message explaining why there are none
   */
  private[leonardo] def curvePoints(rest: String): Either[String, Session.Samples] =
    sweepArgs(rest, "curve").flatMap { a => guarded {
      val grid = if a.n == 1 then Vector(a.lo) else Vector.tabulate(a.n)(i => a.lo + i * (a.hi - a.lo) / (a.n - 1))
      val points = grid.flatMap { t =>
        _MatrixValue.ofEvaluated(a.resolved.eval(env.withBinding(a.variable, _Number(t))))
          .filter(m => m.rows == 2 && m.cols == 1).map(m => (m(0, 0), m(1, 0)))
      }
      val drawn = Figure.finite(points)
      if drawn.isEmpty then Left(s"curve: ${a.expr} must be a 2×1 column of numbers for each ${a.variable}")
      else Right(Session.Samples(a.expr, a.variable, drawn))
    }}

  /** The columns of the `2×n` matrix `rest` evaluates to, as points, for `arrows` and `polygon`. */
  private def columnsOf(rest: String, word: String, minColumns: Int): Either[String, Vector[Figure.Point]] =
    if rest.trim.isEmpty then Left(s"usage: $word <2×n matrix>")
    else parsed(rest.trim) { e =>
      _MatrixValue.ofEvaluated(withDefinitions(e).eval(env)) match
        case Some(m) if m.rows == 2 && m.cols >= minColumns =>
          val pts = Figure.finite((0 until m.cols).map(j => (m(0, j), m(1, j))))
          if pts.sizeIs >= minColumns then Right(pts) else Left(s"$word: a column of ${rest.trim} is not finite")
        case _ =>
          val what = if minColumns > 1 then s"at least $minColumns columns, one per vertex" else "one column per vector"
          Left(s"$word: ${rest.trim} must be a 2×n matrix of numbers, $what")
    }

  /** How many samples the sweeping commands will attempt for `rest` (issue F_0044).
   *
   *  **Additive rather than a field on `Session.Samples`**, which is what it looks like it
   *  should be: that record is public API of a published module, so widening it would break
   *  binary compatibility and cost a `mimaBinaryIssueFilters` entry — against a list whose
   *  emptiness is worth keeping, and for a message.  Reading the count back through the same
   *  `sweepArgs` parser costs one cheap re-parse and leaves the argument syntax with a single
   *  definition, which is the property that matters.
   *
   *  @param rest the command's arguments, exactly as passed to [[samplePoints]]
   *  @return the requested count, or `None` when the arguments do not parse
   */
  def requestedSampleCount(rest: String): Option[Int] =
    sweepArgs(rest, "samples").toOption.map(_.n)

  /** The note a sweep appends when the grid yielded fewer values than it asked for.
   *
   *  **Reported only when something was lost, and with no threshold**: the test is
   *  `plotted < requested`, so there is no arbitrary fraction to argue about and the ordinary
   *  path stays silent.  A sweep drops a sample whenever the expression has no finite value
   *  there — a pole, an argument outside the domain, or a `sum` whose bound is not whole — and
   *  before F_0044 it dropped them without a word, so `(plotted 1 points)` read as success
   *  where 199 of 200 samples had in fact been discarded.
   *
   *  The domain-note discipline (3.3 slice F): appended to the answer, never folded into it,
   *  so every existing result is unchanged byte for byte.
   *
   *  @param kept      how many samples produced a finite value
   *  @param requested how many were attempted, when that is known
   *  @return the note, or the empty string when nothing was lost
   */
  private def sampleNote(kept: Int, requested: Option[Int]): String =
    requested.filter(_ > kept).fold("")(n => s"\nnote: only $kept of $n samples had a finite value")

  /** Reads the `<expr> <var> <lo> <hi> [<n>]` argument shape the sweeping commands share.
   *
   *  One definition of that syntax, so `samples`, `bode` and `nyquist` cannot drift in what
   *  they accept or in how they refuse it; `command` only names the caller in the messages.
   *
   *  @param rest    the text following the command word
   *  @param command the command's name, for the usage and error lines
   *  @return the parsed arguments, or the message explaining why they could not be read
   */
  private def sweepArgs(rest: String, command: String): Either[String, Session.SweepArgs] =
    sweepTokens(rest.trim) match
      case Some((exprStr, varStr, loStr, hiStr, nOpt)) =>
        // The regex admits malformed literals like "1..2" (its [\d.]+ class allows several
        // dots), so the bounds are read with toDoubleOption rather than toDouble, which would
        // throw a NumberFormatException and — this path runs outside withParsed — crash the
        // REPL loop.
        (loStr.toDoubleOption, hiStr.toDoubleOption) match
          // `1e400` reads as Infinity, and a grid with an infinite end has no finite point (F_0216).
          case (Some(lo), Some(hi)) if !lo.isFinite || !hi.isFinite =>
            Left(s"$command: <lo> and <hi> must be finite numbers")
          case (Some(lo), Some(hi)) if lo >= hi =>
            Left(s"$command: lo must be strictly less than hi")
          case (Some(lo), Some(hi)) =>
            val n = nOpt.flatMap(_.toIntOption).getOrElse(Session.DefaultSampleCount)
            // The grid is materialised before anything is drawn, so an absurd count is an
            // OutOfMemoryError -- which the REPL deliberately does not catch, so a typo would
            // kill the read loop or the browser tab instead of reporting. Refusing here is the
            // `MaxTabulateTerms` rule: computable in principle is not should be attempted.
            // A count below one samples nothing, and saying so beats "(no finite values)" --
            // a true statement about the wrong thing.
            if n < 1 || n > Session.MaxSampleCount then
              Left(s"$command: <n> must be between 1 and ${Session.MaxSampleCount}, got: $n")
            else parsed(exprStr.trim) { e =>
              Right(Session.SweepArgs(withDefinitions(e), exprStr.trim, varStr, lo, hi, n))
            }
          case _ => Left(s"$command: <lo> and <hi> must be numbers")
      case _ => Left(s"usage: $command <expr> <var> <lo> <hi> [<n>]")

  /** Handles the `samples <expr> <var> <lo> <hi> [<n>]` command — [[samplePoints]], printed. */
  private def doSamples(rest: String): String = samplePoints(rest) match
    case Left(message)                     => message
    case Right(s) if s.points.isEmpty      => "(no finite values in range)"
    case Right(s) =>
      s.points.map((x, y) =>
        s"${_Number(x).display(precision)}\t${_Number(y).display(precision)}"
      ).mkString("\n") + sampleNote(s.points.size, requestedSampleCount(rest))

  /** Sets the display precision, rejecting out-of-range values. */
  private def setPrecision(text: String): String =
    text.toIntOption match
      case Some(n) if n >= 0 && n <= MaxPrecision => precision = n; s"precision = $n"
      case Some(n) if n > MaxPrecision =>
        s"precision expects a value between 0 and $MaxPrecision, got: $n"
      case _ => s"precision expects a non-negative integer, got: $text"

  /** Sets the active colour scheme by name, rejecting unknown names. */
  private def setColors(name: String): String =
    if ColorSchemes.isValid(name) then
      colorSchemeName = name
      s"colors = $name"
    else
      s"unknown color scheme '$name'; available: ${ColorSchemes.listed}"

  /** Both logic settings in one listing, for the bare `logic` command. */
  private def logicState: String =
    s"logic ${semanticsName(semantics)}\nlogic symmetric = ${onOff(symmetricLogic)}"

  /** The REPL spelling of a semantics: the enum case name in lower case. */
  private def semanticsName(s: LogicSemantics): String = s.toString.toLowerCase

  /** Selects the t-norm family by name (case-insensitive), rejecting unknown names. */
  private def setSemantics(text: String): String =
    LogicSemantics.values.find(_.toString.equalsIgnoreCase(text)) match
      case Some(s) => semantics = s; s"logic ${semanticsName(s)}"
      case None =>
        val available = LogicSemantics.values.map(semanticsName).mkString(", ")
        s"unknown logic setting '$text'; try: $available, or symmetric on | off"

  /** Sets the symmetric-ternary encoding flag from `"on"`/`"off"` (case-insensitive). */
  private def setSymmetricLogic(text: String): String =
    toggleArgument("logic symmetric", text).fold(identity, on =>
      { symmetricLogic = on; s"logic symmetric = ${onOff(on)}" })

  /** The working precision handed to the parser, or `None` when exact mode is off.
   *
   *  `Option[Int]` rather than a flag beside a number, matching `Parser.parse`: the mode
   *  and the precision are one fact, and "off but at 30 digits" should not be sayable.
   */
  private def exactPrecision: Option[Int] =
    if exactMode then Some(workingPrecision) else None

  /** Both exact-arithmetic settings, for the bare `exact` command. */
  private def exactState: String =
    s"exact = ${onOff(exactMode)}, working precision = $workingPrecision"

  /** Sets the exact-arithmetic flag from `"on"`/`"off"` (case-insensitive).
   *
   *  Echoes the flag alone, as every other setter echoes what it set (F_0127): it used to echo
   *  [[exactState]], both settings, and a loaded session — which writes `exact precision` and
   *  `exact` as two lines — printed the same line twice. */
  private def setExact(text: String): String =
    toggleArgument("exact", text)
      .left.map(_ => s"exact expects 'on', 'off' or 'precision <n>', got: $text")
      .fold(identity, on => { exactMode = on; s"exact = ${onOff(on)}" })

  /** Sets the working precision — the digits an irrational is approximated to.
   *
   *  Floored at 1 and capped at [[Session.MaxWorkingPrecision]].  The ceiling is **not** the
   *  one display `precision` has: that stops at `MaxPrecision` because past it a `Double` has
   *  no more digits to show, whereas raising *this* is the entire remedy the exact tier
   *  offers — so the cap sits far above any working value rather than at the useful limit.
   *
   *  It is capped rather than open because the setting buys **time**, without bound: the
   *  irrational kernels compute to whatever is asked, so `exact precision 5000000` and then any
   *  irrational spends the session inside spire with no way back — Ctrl-C at a terminal, and
   *  nothing at all in the browser, where a shared link carries this setting and the page
   *  replays one on load (F_0041).  The `MaxSampleCount` rule: a mistyped digit must be
   *  reported, not attempted.  Echoes the precision it set, spelled as the command (F_0127).
   */
  private def setWorkingPrecision(text: String): String =
    text.toIntOption match
      case Some(n) if n >= 1 && n <= Session.MaxWorkingPrecision =>
        workingPrecision = n; s"exact precision = $n"
      case Some(n) if n > Session.MaxWorkingPrecision =>
        s"working precision must be at most ${Session.MaxWorkingPrecision}, got: $n"
      case Some(n) => s"working precision must be at least 1, got: $n"
      case None    => s"working precision expects an integer, got: $text"

  /** Reads the `"on"`/`"off"` argument every toggle takes, or reports what was wrong.
   *
   *  One definition, so no two settings can come to disagree about their own spelling —
   *  which is what [[onOff]] already does for the answer.  Every toggle reads it since F_0213:
   *  `names`, `logic symmetric` and `exact` had copies, and `names true` was refused while
   *  `pretty true` worked.
   */
  private def toggleArgument(name: String, text: String): Either[String, Boolean] =
    text.toLowerCase match
      case "on"  | "true"  => Right(true)
      case "off" | "false" => Right(false)
      case _               => Left(s"$name expects 'on' or 'off', got: $text")

  /** Sets the pretty-matrix flag from `"on"`/`"off"` (case-insensitive).
   *
   *  Turning it on turns `latex` off — see [[setLatex]] for the reasoning, which is one rule
   *  read from either end.
   */
  private def setPretty(text: String): String =
    toggleArgument("pretty", text).fold(identity, on =>
      prettyMatrix = on
      val displaced = Option.when(on && latexMode) { latexMode = false; "latex off" }
      exclusive(s"pretty = ${onOff(on)}", displaced))

  /** Sets the LaTeX flag from `"on"`/`"off"` (case-insensitive).
   *
   *  **Turning it on turns `pretty` off** (F_0031).  A consumer that can typeset shows the
   *  formula *beside* the text, and a `pmatrix` already lays a matrix out — so a stacked text
   *  beside it is the same layout twice, which is why the two settings are mutually
   *  exclusive rather than merely unrelated.
   *
   *  **The exclusion is performed here rather than in the page**, and that is the whole point:
   *  `settings` and `script` read these fields, so a hidden override would leave the browser's
   *  control reporting `pretty = on` while nothing stacked — a setting that appears to do
   *  nothing, which is the defect F_0031 was filed for.  It only ever *clears* the other flag;
   *  turning this one off again does not restore it, since that would be guessing at a state
   *  the user never asked for.
   */
  private def setLatex(text: String): String =
    toggleArgument("latex", text).fold(identity, on =>
      latexMode = on
      val displaced = Option.when(on && prettyMatrix) { prettyMatrix = false; "pretty off" }
      exclusive(s"latex = ${onOff(on)}", displaced))

  /** Appends the note naming the setting a toggle displaced, when it displaced one. */
  private def exclusive(answer: String, displaced: Option[String]): String =
    displaced.fold(answer)(other => s"$answer ($other: the two show the same layout twice)")

  /** Removes a binding or definition by name, reporting whether it existed. */
  private def unset(name: String): String =
    if bindings.contains(name) || definitions.contains(name) then
      bindings = bindings - name
      definitions = definitions - name
      parameters = parameters - name
      s"$name unset"
    else s"$name is not set"

  /** Returns the current session state in human-readable form. */
  // Display formatting on both sides: this is the human-readable view, not the replayable one.
  private def state: String =
    (s"precision = $precision" :: entryLines(_.toString, _.toString)).mkString("\n")

/** Companion object: constants and IO helpers shared across the REPL entry point. */
object Session:
  /** Names the parser always resolves as constants; assignment to them is rejected. */
  val ReservedConstants: Set[String] = Set("pi", "e", "eulergamma", "goldenratio")

  /** The words a line opens with to give a command rather than an expression (F_0213): what the
   *  highlighter colours as a command, kept beside the `dispatch` that reads them.  Every one is
   *  in `Parser.ReservedWords`, so no binding can take one. */
  val CommandWords: Set[String] = Set(
    "simplify", "expand", "eval", "env", "vars", "precision", "unset", "samples", "colors",
    "pretty", "latex", "names", "exact", "truth", "truth3", "logic", "help", "quit", "exit", "time")

  /** A display-only stand-in whose printed form is the text it carries (issue F_0035).
   *
   *  This is what lets `formatExpression` apply the session precision and `pretty` to a
   *  **composite** without re-implementing how that composite prints.  The tree is rebuilt
   *  with each state-dependent leaf replaced by one of these, and `toString` on the result
   *  then reuses every existing printed form rather than defining any of them twice — the
   *  drift `ColorSchemeNamesTest` exists to prevent, avoided here by construction.
   *
   *  **It costs no published surface**: `_Expression` is not sealed (nodes live in twelve
   *  packages), so this is `private` to `cli` and adds nothing to the library's API. It never
   *  escapes the formatter — built, printed, dropped — so `eval` is the identity a symbolic
   *  node returns and is there only to satisfy the trait.
   */
  private[cli] case class Rendered(text: String) extends _Expression:
    def eval(env: Environment): Either[_Expression, _Value] = Left(this)
    def children: List[_Expression]                        = Nil
    def rebuild(newChildren: List[_Expression]): _Expression = this
    override def toString: String                          = text

  /** Markers bracketing a stacked matrix until its column is known (issue F_0035).
   *
   *  **Control characters on purpose**: the grammar admits no identifier, number, operator or
   *  string literal that can contain one, so a marker can never collide with real output, and
   *  a test asserts none survives into an answer.
   */
  //  Written as `n.toChar`, NOT as a character literal: a literal would put the control byte
  //  itself into this file, which `CheckCharset` scans and which no editor renders honestly.
  private[cli] val BlockOpen:  Char = 1.toChar   // private[cli] since F_0356: `Display` reads them
  private[cli] val BlockClose: Char = 2.toChar

  /** An identifier written immediately before `(` (issue F_0030).
   *
   *  The identifier shape is the grammar's own (`[a-zA-Z][a-zA-Z0-9]*`).  **No whitespace is
   *  permitted before the bracket**: that is what separates an attempted function call from an
   *  ordinary parenthesised product, which the grammar spells the same way and which a user
   *  should not be lectured about.
   *
   *  **There is deliberately NO lookbehind here**, although `(?<![a-zA-Z0-9])` expresses the
   *  "not part of a longer name" rule directly and was how this was first written.  Scala.js's
   *  `java.util.regex` emulation refuses a lookbehind at the ES version this project targets —
   *  `PatternCompiler.parseErrorRequireESVersion` — and the failure is at *runtime*, when the
   *  pattern is first compiled, so it takes out every browser test that touches `Session`
   *  rather than failing to compile.  Consuming the preceding character instead would be
   *  portable but wrong: `findAllMatchIn` resumes after the previous match, so the `(` of
   *  `sqrt(foo(x))` would be eaten and the inner `foo(` missed.  The caller checks the
   *  character before `start` itself, which is exact on both platforms.
   */
  val CallSyntax: scala.util.matching.Regex = """([a-zA-Z][a-zA-Z0-9_]*)\(""".r

  /** A name followed by an interval literal, `T[1, 1]`, `T [1, 1]` or `T*[1, 1]` (F_0535): group 2 the name,
   *  group 3 the `*` when one was written, group 4 the interval's text.  `[[` is a matrix literal and does not
   *  match.  No lookbehind (see [[CallSyntax]]): the character before the name is consumed instead, which
   *  is harmless here, since only the first match is read. */
  private[cli] val IntervalAfterName: scala.util.matching.Regex =
    """(^|[^A-Za-z0-9_.])([A-Za-z][A-Za-z0-9_]*)\s*(\*\s*)?\[(?!\s*\[)([^\[\]]*)\]""".r

  /** An interval literal followed by a name, `[1, 1]*T` (F_0535): group 1 the interval's text, group 3 the
   *  name.  A row of a matrix literal is followed by `,` or `]`, never by a name, so it does not match. */
  private[cli] val IntervalBeforeName: scala.util.matching.Regex =
    """\[([^\[\]]*)\]\s*(\*\s*)?([A-Za-z][A-Za-z0-9_]*)""".r

  /** The index of the `)` closing the bracket opened just before `from`, or `None` when it never
   *  closes (F_0294); square brackets nest inside, so a matrix argument is one argument. */
  private[cli] def closingBracket(text: String, from: Int): Option[Int] =
    @annotation.tailrec
    def go(i: Int, depth: Int): Option[Int] =
      if i >= text.length then None
      else text.charAt(i) match
        case '(' | '['                => go(i + 1, depth + 1)
        case ')' | ']' if depth == 0  => Option.when(text.charAt(i) == ')')(i)
        case ')' | ']'                => go(i + 1, depth - 1)
        case _                        => go(i + 1, depth)
    go(from, 0)

  /** The comma-separated arguments of a call's inside, split at depth zero only (F_0294). */
  private[cli] def topLevelArguments(inside: String): List[String] =
    if inside.trim.isEmpty then Nil
    else
      val (parts, last, _) = inside.foldLeft((List.empty[String], new StringBuilder, 0)) {
        case ((acc, cur, d), c) => c match
          case '(' | '['     => (acc, cur.append(c), d + 1)
          case ')' | ']'     => (acc, cur.append(c), d - 1)
          case ',' if d == 0 => (acc :+ cur.toString.trim, new StringBuilder, d)
          case _             => (acc, cur.append(c), d)
      }
      parts :+ last.toString.trim

  /** Whether `ch` can appear inside an identifier — the grammar's own shape, underscore
   *  included.
   *
   *  Written out because `isLetterOrDigit` alone is **not** that test: `my_func(2)` was
   *  reported as `'func'`, since the regex stopped at the underscore and the guard then saw a
   *  non-alphanumeric before `f` and let it through.
   */
  def isNameChar(ch: Char): Boolean = ch.isLetterOrDigit || ch == '_'

  /** Whether some operator in `e` binds one of `names` (F_0420): `derive`, `integral`, `taylor`, a
   *  transform, a reduction or any node whose variable `substitute` leaves alone.  No node says which
   *  variable it binds, but its printed form shows it: a name is bound exactly when replacing it in the
   *  tree (which skips binders) and replacing every whole-word occurrence in the text disagree.  A name
   *  that also spells a slot word (`full`, `cov`) reads as bound, which only makes the caller reduce
   *  first.  The word scan is by hand: a lookbehind does not compile on Scala.js.
   *
   *  @param e     the expression
   *  @param names the names to look for
   *  @return whether one of them is a binder in `e`
   */
  private[cli] def bindsAny(e: _Expression, names: List[String]): Boolean =
    val text = e.toString
    names.exists { p =>
      val q = freshVar(e.freeVars ++ names, "__bound")
      substitute(e, Map(p -> q)).toString != replaceWord(text, p, q.variable)
    }

  /** `text` with every whole-word occurrence of `word` (no name character on either side) replaced. */
  private def replaceWord(text: String, word: String, by: String): String =
    val out = new StringBuilder
    var i = 0
    while i < text.length do
      val hit = text.startsWith(word, i) &&
        (i == 0 || !isNameChar(text.charAt(i - 1))) &&
        (i + word.length == text.length || !isNameChar(text.charAt(i + word.length)))
      if hit then { out ++= by; i += word.length }
      else { out += text.charAt(i); i += 1 }
    out.toString

  /** Points taken by `samples` / `Session.samplePoints` when the count is omitted.
   *
   *  Named rather than inlined because it is now read by two renderings of one sampling — the
   *  printed table and the browser's plot — and a plot drawn at a different default density
   *  from the table beside it would be quietly confusing.
   */
  val DefaultSampleCount: Int = 200

  /** The most points any of the sweeping commands will sample.
   *
   *  **Generous for a figure and far below what hurts**: no screen resolves 100 000 points,
   *  while the grid is materialised in full before anything is drawn — so an uncapped count
   *  is an `OutOfMemoryError`, and that is one of the two throwables the REPL deliberately
   *  lets propagate.  A mistyped digit would therefore end the session rather than be
   *  reported (issue F_0022).  The `MaxTabulateTerms` precedent: computable in principle is
   *  not should be attempted.
   */
  val MaxSampleCount: Int = 100000

  /** The most digits `exact precision <n>` will approximate an irrational to.
   *
   *  **The same rule as [[MaxSampleCount]], costing time rather than memory.**  The irrational
   *  kernels compute to whatever precision they are asked for, so an uncapped setting is an
   *  unbounded computation the session cannot be talked out of: at a terminal only Ctrl-C ends
   *  it, and in the browser nothing does — and there it is reachable by a **third party**,
   *  since `exact precision` is part of `Session.settings`, `script` writes it, and the page
   *  replays a shared link's script on load (issue F_0041).
   *
   *  **1000 is measured, not chosen for roundness.**  One `pi*e` on the JVM costs, by digits:
   *  100 → 0.1 s, 250 → 0.2 s, 500 → 0.5 s, 1000 → 2 s, 2000 → 11 s, 4000 → 60 s — worse than
   *  quadratic, near `n^2.4`, so 10 000 is upwards of ten minutes and would have been a
   *  ceiling that bounds nothing.  1000 holds a single evaluation to about two seconds while
   *  sitting 33× above the default of 30 and far beyond the largest precision any example in
   *  this project uses; Scala.js is slower still, which argues the same way.
   *
   *  It is deliberately NOT `MaxExactFactorial`'s 10 000: sharing a number across caps whose
   *  cost curves differ would make the figure look considered when it is only consistent.
   */
  val MaxWorkingPrecision: Int = 1000

  /** A completed sampling: the points, and the text they came from.
   *
   *  The two strings are carried because **a plot has to say what it is showing** — they title
   *  the axes — and the alternative was for the caller to split the command a second time to
   *  recover them.  A second parse of the same text is exactly the sort of duplicate this
   *  codebase removes on sight: the two could disagree, and then a figure would be labelled
   *  with something other than what it plots.
   *
   *  @param expr     the expression as the user typed it
   *  @param variable the name sampled over
   *  @param points   the `(x, y)` pairs, with non-finite results already dropped
   */
  final case class Samples(expr: String, variable: String, points: Vector[(Double, Double)])

  /** A completed frequency sweep: `(omega, magnitude-in-dB, unwrapped-phase-in-degrees)`.
   *
   *  Distinct from [[Samples]] because a Bode diagram is **two** curves over one shared
   *  frequency axis, not one curve; flattening it to pairs would lose the pairing that makes
   *  the two panels line up.
   *
   *  @param expr     the plant as the user typed it
   *  @param variable the frequency variable
   *  @param points   the swept response, ascending in omega
   */
  final case class Sweep(expr: String, variable: String,
                         points: Vector[(Double, Double, Double)])

  /** A root locus — see `Session.rootLocusPoints` (F_0140).
   *
   *  @param expr     the plant as the user typed it
   *  @param variable the frequency variable
   *  @param branches one sequence of `(re, im)` closed-loop poles per branch, in gain order
   *  @param poles    the open-loop poles
   *  @param zeros    the open-loop zeros
   */
  final case class Locus(expr: String, variable: String, branches: Vector[Vector[(Double, Double)]],
                         poles: Vector[(Double, Double)], zeros: Vector[(Double, Double)])

  /** A binned sample — see `Session.histogramBins` (F_0135).
   *
   *  @param expr   the sample as the user typed it, for labelling the figure
   *  @param edges  the `k + 1` bin edges, ascending
   *  @param counts the `k` counts
   */
  final case class Histogram(expr: String, edges: Vector[Double], counts: Vector[Int])

  /** The parsed arguments the sweeping commands share — see `Session.sweepArgs`.
   *
   *  @param resolved the expression with the session's definitions already substituted
   *  @param expr     the same expression as the user typed it, for labelling a figure
   *  @param variable the name swept over
   *  @param lo       the lower bound
   *  @param hi       the upper bound, strictly greater than `lo`
   *  @param n        how many samples
   */
  private[cli] final case class SweepArgs(resolved: _Expression, expr: String, variable: String,
                                          lo: Double, hi: Double, n: Int)

  /** Per-command help text, keyed by the command token (`:=`, `simplify`, ...).
   *  Returned by `help <topic>`; bare `help` still shows the full help listing.
   */
  val helpTopics: Map[String, String] = Map(
    ":=" ->
      """|Bind a name or define a function.
         |Constant RHS -> numeric value; RHS with free variables -> late-bound definition.
         |  x := 3.001          bind a numeric value
         |  f := sin(x) + x     define a function (late-bound: redefining f updates g := f^2)
         |  p(t) := t^3 - 2*t   a function with a parameter list: p(2), p(x + h), p(t^2)
         |  q(u, v) := u - v    several parameters, substituted at once: q(v, u) swaps them
         |  h := x^2 = 4        bind a named equation (pass to solve(h, x))
         |  L, U, P := lu(A)    bind multiple names to elements of a 1xn result (any decomposition)""".stripMargin,
    "=" ->
      """|Equation relation: true/false when both sides are concrete, symbolic otherwise.
         |Solvable via solve().  Use ":=" for assignment -- "=" is never a binding.
         |  10*x = 2*x + 1      evaluates to false when x = 3
         |  solve(10*x = 2*x + 1, x)   -> x = 0.125""".stripMargin,
    "==" ->
      """|Equality check: same semantics as "=" but not accepted by solve().
         |Useful when you want a boolean result without accidentally creating a solvable equation.
         |  i == 0 - i*i*i      evaluates true""".stripMargin,
    "simplify" ->
      """|Structural simplification: remove identities, fold constants, cancel inverses.
         |Matrix algebra is carried out first, then each element simplified.  Every node is
         |evaluated bottom-up first, so simplify derive(sin(x), x) answers cos(x) and a solve
         |inside it answers too (without binding).
         |Numeric bindings are NOT applied (use bare evaluation for that) -- the one way it
         |differs from evaluation.
         |  simplify x + 0      -> x
         |  simplify C          (C := A * B) executes the multiplication, simplifies each cell""".stripMargin,
    "expand" ->
      """|Distribute products over sums; expand integer powers via the binomial theorem.
         |Like terms are collected as it goes; an expansion deeper than 200 levels (a sum is as
         |deep as it has terms) is left as written.
         |Matrix algebra is carried out first.
         |  expand x * (y + z)  -> ((x * y) + (x * z))
         |  expand (x + 1)^2    -> (((x ^ 2.0) + (2.0 * x)) + 1.0)""".stripMargin,
    "eval" ->
      """|Evaluate an expression substituting current bindings and returning a numeric result.
         |  eval sin(pi/2)      -> 1.0""".stripMargin,
    "consolidate" ->
      """|Freeze the simplified + evaluated result of an expression into a new variable.
         |Unlike ":=", which keeps a definition late-bound, consolidate snapshots the value
         |NOW using the current bindings -- redefining a dependency later does not change it.
         |A fully numeric result becomes a value binding; a residual symbolic result is stored
         |as a frozen (already-simplified) definition.
         |  x := 2
         |  f := x + 1
         |  g := consolidate(f + f)   -> g := 6.0   (stays 6.0 even after x := 100)
         |  a := 3
         |  h := consolidate(a * y)   -> h := (3.0 * y)   (a folded in and frozen; h ignores later a := 9)""".stripMargin,
    "precision" ->
      """|Set the decimal precision for display and numeric comparisons.
         |  precision 8         8 significant decimal digits
         |  precision 5         restore default""".stripMargin,
    "colors" ->
      """|Switch the syntax-highlighting colour scheme for the interactive prompt.
         |The scheme takes effect immediately and is persisted by :save / :load.
         |  colors dark         bold yellow commands, cyan functions, magenta constants, green numbers (default)
         |  colors light        bold blue commands, green functions, magenta constants, red numbers
         |  colors none         disable highlighting
         |  colors              show the active scheme""".stripMargin,
    "exact" ->
      """|Exact rational arithmetic.  Off by default; both settings are persisted by :save.
         |  exact on            numeric literals become exact rationals
         |  exact off           literals are Doubles (default)
         |  exact precision <n> digits an irrational is approximated to (default: 30, 1..1000)
         |  exact               show both settings
         |With it on, 0.1 + 0.2 is exactly 3/10 and 1/3 * 3 is exactly 1 -- neither of which
         |a Double can represent.  The mode is decided at PARSE time because it has to be:
         |once 0.1 has been read as a Double the tenth that was meant is already gone.
         |WHAT STAYS EXACT: +, -, *, /, integer powers, and square roots, kept as the surd
         |they are (sqrt(13) shows as √13 and types back with √).  Everything else -- every
         |transcendental function, any other fractional power -- is irrational, so it is
         |computed to the working precision (arbitrary precision, not a Double) and then
         |carried on exactly.  i is exact too: (1 + 2i)*(3 - i) is exactly (5 + 5i), and
         |tfpoles, tfzeros and damp give exact roots when every one has an exact form.
         |Very large exact numbers are held to measured budgets: an operation past them
         |stays unevaluated rather than running for minutes.
         |DISPLAY: a short fraction shows as n/d, a long one as a decimal at the display
         |precision -- but :save always writes the exact fraction, so nothing is lost.
         |decimal(x, n) writes x to n decimals (up to 1000), digits(x) is the size of an
         |exact answer, and dyadic(x) is the exact binary value a Double is stored as.
         |MIXING: an exact value combined with an inexact one gives an inexact result.
         |That is deliberate -- absorbing the Double would be lossless but would dress up
         |representation error as an exact answer.""".stripMargin,
    "pretty" ->
      """|Toggle multi-line, column-aligned display of matrices with 2+ rows.
         |Off by default; the setting is persisted by :save / :load.
         |  pretty on           stack rows on separate lines, right-align columns
         |  pretty off          single-line [[...], [...]] form (default)
         |  pretty              show the current setting""".stripMargin,
    "latex" ->
      """|Also render each result as LaTeX source.  Off by default; persisted by :save.
         |  latex on            emit LaTeX beside every expression result
         |  latex off           do not (default)
         |  latex               show the current setting
         |THE PRINTED ANSWER DOES NOT CHANGE.  The LaTeX is a SECOND channel, not a second
         |format, because a terminal cannot typeset and would be left showing markup where
         |an answer should be.  A front end that CAN typeset -- the browser REPL at
         |/app is the one that does -- reads that channel and shows the formula beside the
         |text answer, which stays the canonical spelling.
         |WHAT IT EMITS: math-mode source with no surrounding delimiters, so the caller
         |chooses between $...$, \\[...\\] and a renderer's own API.  Fractions, radicals,
         |integrals, derivatives, limits, the transforms, matrices, Greek names and the
         |operator macros (\\sin, not \\mathrm{sin}) all have rules; anything without one
         |degrades to \\mathrm{...} of its ordinary spelling, which is plain but correct.""".stripMargin,
    "truth" ->
      """|Print the truth table of a boolean expression over its free variables.
         |Variables are enumerated as true/false (the first variable varies slowest);
         |rows that do not reduce to a boolean show "?".  Limit: 16 variables.
         |Connective precedence (tightest to loosest): not, and, xor, or, implies, iff.
         |  truth a and (b or not a)
         |  truth (a or b) and not (a and b)     equivalent to a xor b
         |The header is the formula as typed, so named formulas stay short:
         |  f := a and b      g := a or b      truth f xor g
         |A "?" that comes from a relation (x > 0 is not true or false) is explained in a note.
         |To ask whether two formulas agree on every row, use equivalent(f, g).
         |Use truth3 for the three-valued (Kleene) table.""".stripMargin,
    "truth3" ->
      """|Print the three-valued (Kleene) truth table over the free variables.
         |Each variable is enumerated as false / unknown / true (3^n rows, max 10 vars).
         |Semantics: and = min, or = max, not = 1 - a, so "unknown" is the fixpoint of
         |negation and the classical laws that fail there (a and not a) do not fold.
         |  truth3 a and not a          -> unknown at a = unknown, false otherwise
         |  truth3 a implies b""".stripMargin,
    "time" ->
      """|Run a line and note how long it took, in milliseconds of wall-clock time.
         |The answer is the one the line gives alone; the time is a note after it.
         |  time integral(sin(x)^2, x, 0, pi)
         |  time y := fact(20)               assignments and commands are timed too
         |The figure varies from run to run, and the browser is slower than the JVM.
         |To see what an exact answer costs in size rather than time, use digits(x).""".stripMargin,
    "unknown" ->
      """|The third Kleene truth value: neither true nor false.
         |A first-class value like true/false -- bindable, printable, saved by :save.
         |  not unknown                 -> unknown   (unknown is the negation fixpoint)
         |  false and unknown           -> false     (0 annihilates min)
         |  true or unknown             -> true      (1 annihilates max)
         |  unknown and unknown         -> unknown
         |  u := unknown                bind it like any other value""".stripMargin,
    "defuzz" ->
      """|Defuzzify a membership curve over [lo, hi] to a single crisp value.
         |Uses the centre of gravity (centroid) over a 201-point grid; a fifth argument picks
         |the method: centroid, mom (mean of maxima) or bisector (equal-area split).
         |  defuzz(trimf(x, 0, 5, 10), x, 0, 10)      -> 5.0   (apex of a symmetric triangle)
         |  defuzz(trapmf(x, 0, 2, 4, 10), x, 0, 10, mom)   -> 3.0   (middle of the plateau)
         |  defuzz(gaussmf(x, 3, 1), x, 0, 6)         -> 3.0
         |Membership curves: trimf(x,a,b,c), trapmf(x,a,b,c,d), gaussmf(x,mean,sigma),
         |sigmf(x,a,c).  Hedges: very(d) = d^2, somewhat(d) = sqrt(d).
         |truth(x) turns a scalar degree in [0,1] into a truth value (and is how a
         |graded degree prints, so it round-trips through :save).""".stripMargin,
    "logic" ->
      """|Switch the truth-value alphabet between the default and symmetric ternary.
         |Symmetric ternary spells the SAME three truth values with the digits -1, 0, 1
         |(false, unknown, true), related by the affine map t = (s + 1) / 2.  It is an
         |encoding, not a semantics: the min-max rule table is identical either way.
         |With the toggle on, -1 / 0 / 1 are also READ as truth values in connective
         |positions, so "1 and 0" is "true and unknown"; with it off a bare 0 stays a
         |plain number, so ordinary arithmetic is never reinterpreted.
         |The setting is persisted by :save / :load; :save always writes the word
         |spelling, so scripts stay portable across the toggle.
         |  logic symmetric on        -1 / 0 / 1
         |  logic symmetric off       false / unknown / true (default)
         |  logic symmetric           show the current setting
         |The t-norm family selects how graded degrees combine; all three agree with
         |classical logic on true/false, so the boolean and ternary tiers are unaffected.
         |  logic minmax              and = min, or = max (default; the only lattice)
         |  logic product             and = a*b, or = a+b-a*b
         |  logic lukasiewicz         and = max(0,a+b-1), or = min(1,a+b)
         |  logic                     show both settings""".stripMargin,
    "pade" ->
      """|The Pade [m/n] approximant about 0: the rational P/Q, deg P <= m, deg Q <= n,
         |Q(0) = 1, whose series matches the function through order m + n.
         |Often far more accurate than the Taylor polynomial of the same total degree,
         |because a rational function can model a nearby pole that no polynomial can.
         |  pade(exp(x), x, 1, 1)       -> (2 + x)/(2 - x)
         |  pade(exp(x), x, 2, 2)       beats maclaurin(exp(x), x, 4) away from 0
         |  pade(1/(1+x), x, 0, 1)      a rational function reproduces itself exactly
         |  pade(f, x, m, 0)            with no denominator, this IS the Taylor polynomial
         |Coefficients are numeric, so m + n is capped at 20 and every Maclaurin
         |coefficient must reduce.  A singular coefficient system (no [m/n] approximant in
         |normal form) leaves the node symbolic rather than dividing by zero.""".stripMargin,
    "fourierSeries" ->
      """|Expand a function as a truncated Fourier series over one period, centred on 0.
         |Coefficients are computed NUMERICALLY (Simpson), so the period must be a concrete
         |positive number and the integrand must evaluate over [-period/2, period/2].
         |  fourierSeries(x, x, 2*pi, 4)        sawtooth: 2sin(x) - sin(2x) + ...
         |  fourierSeries(x^2, x, 2*pi, 4)      even: cosine terms only, a0/2 = pi^2/3
         |  fourierSeries(sin(pi*x), x, 2, 3)   period 2, so omega = pi
         |Coefficients are not chopped: a term that vanishes analytically comes back at the
         |integrator noise floor rather than exactly zero.  Order is capped at 20.
         |NOT the same as fourier(e, t, w), which is the Fourier TRANSFORM.""".stripMargin,
    "taylor" ->
      """|Expand an expression as a truncated Taylor polynomial about a point.
         |maclaurin(e, v, n) is sugar for taylor(e, v, 0, n).  Order is capped at 20.
         |  maclaurin(exp(x), x, 4)     -> 1 + x + x^2/2 + x^3/6 + x^4/24
         |  maclaurin(sin(x), x, 7)     odd powers only
         |  taylor(exp(x), x, 1, 4)     expanded about x = 1
         |  taylor(x^2, x, a, 2)        a symbolic centre is fine; the result is
         |                              a polynomial in (x - a)
         |The expansion variable stays FREE in the result, so binding it evaluates the
         |polynomial.  Stays unevaluated, with a note saying why, when the order is not an
         |integer in 0..20 or a coefficient cannot be computed -- taylor(digamma(x), x, 1, 2)
         |needs trigamma, which does not exist -- rather than returning a bogus series.""".stripMargin,
    "greek" ->
      """|Greek aliases for the special functions, and how to type them.
         |  Γ(z)   same as Gamma(z)     ALT-\ g   or   ALT-G
         |  β(x, y)   same as Beta(x, y)   ALT-\ b
         |ALT-\ is a PREFIX: press it, then the letter.  A prefix was chosen over one chord
         |per symbol because ALT-B is already backward-word in emacs-style line editing
         |(and ALT-B redirects to it), and because a prefix extends to further symbols
         |without re-checking for collisions.
         |Capital Greek Beta is deliberately NOT accepted: U+0392 is a homoglyph of Latin B,
         |so it would be invisible which of the two you had typed.  Lowercase beta is used
         |instead, and is visually distinct from every Latin letter.
         |Both spellings parse to the same node, and toString always emits the ASCII form,
         |so :save scripts stay portable to terminals that cannot render or type these.""".stripMargin,
    "fact" ->
      """|Factorial and the gamma family.
         |  fact(5)             -> 120.0      exact for integers up to 170!
         |  fact(0.5)           -> 0.88623    analytic continuation: Gamma(1.5)
         |  dfact(7)            -> 105.0      double factorial 7!! = 7*5*3*1
         |  mfact(10, 3)        -> 280.0      multifactorial, step 3: 10*7*4*1
         |  Gamma(5)            -> 24.0       Gamma(n) = (n-1)!
         |  lgamma(1e5)                       ln|Gamma| -- finite where Gamma overflows
         |  Beta(1, 4)          -> 0.25       Beta(a,b) = Gamma(a)Gamma(b)/Gamma(a+b)
         |Gamma and Beta are capitalised so that lowercase "gamma" and "beta" stay
         |available as ordinary variable names.  Poles (0, -1, -2, ...) and 171! and beyond
         |stay unevaluated rather than returning infinities (exact mode computes n! exactly
         |up to 10000); Gamma also takes a complex argument.  derive(Gamma(x), x) is
         |Gamma(x)*digamma(x).""".stripMargin,
    "env" ->
      """|List current precision, numeric bindings, and symbolic definitions.
         |  env""".stripMargin,
    "unset" ->
      """|Remove a binding or definition by name.
         |  unset x""".stripMargin,
    ":load" ->
      """|Replay a session script from a file (interactive prompt only; not available via execute).
         |  :load session.txt""".stripMargin,
    ":save" ->
      """|Write the current session state to a replayable script (interactive prompt only).
         |  :save session.txt""".stripMargin,
    "help" ->
      """|Print the command summary, or topic-specific detail for one command.
         |  help               full listing
         |  help simplify      details for the simplify command
         |  ? :=               same as "help :=" """.stripMargin,
    "quit" ->
      """|Exit the REPL (interactive prompt only; "exit" is accepted too).
         |  quit""".stripMargin,
    "solve" ->
      """|Solve an equation for a variable.
         |Linear and quadratic forms are solved exactly; other forms use numeric bisection.
         |A matrix equation is solved for a scalar unknown cell-by-cell (intersection),
         |or for a matrix unknown via the inverse / Kronecker vectorization (bind the
         |known matrices first; symbolic coefficients give a symbolic solution).
         |  solve(10*x = 2*x + 1, x)   -> x = 0.125
         |  solve(x^2 = 4, x)          -> [[x = -2.0, x = 2.0]]
         |  solve([[x, 2*x]] = [[3, 6]], x)   -> x = 3.0
         |  solve(A * X = B, X)        -> X = A-inverse * B     (X * A = B -> X = B * A-inverse)
         |  solve(A * X + C = B, X)    affine term: -> A*X = B - C
         |  solve(A * X * D = B, X)    two-sided: -> X = A-inverse * B * D-inverse
         |  solve(A * X + X * B = C, X)   Sylvester/Lyapunov, via vec/Kronecker
         |  solve(h, x)                h is a named equation""".stripMargin,
    "derive" ->
      """|Differentiate an expression with respect to a variable or a defined function.
         |A variable bound to a formula is differentiated first, then substituted:
         |with x := cos(t), derive(x^2, x) is 2*cos(t).  When it does not appear in the
         |expression, the chain rule applies over the definition's one free variable.
         |  derive(sin(x), x)           -> cos(x)
         |  derive(g, f)                chain rule when f := sin(x), g := sin(x)^2""".stripMargin,
    "integral" ->
      """|Indefinite symbolic integration via a rule table.
         |  integral(x^2, x)            -> ((1.0 / 3.0) * (x ^ 3.0))""".stripMargin,
    "samples" ->
      """|Sample a function over a uniform grid, returning tab-separated (x, f(x)) pairs.
         |Non-finite values (div-by-zero, domain errors) are skipped, and a note says how many:
         |"note: only N of M samples had a finite value".  An expression defined only at whole
         |numbers (a sum with the variable in a bound) is refused, naming the grid that fits.
         |n defaults to 200; x values are in ascending order.
         |  samples sin(x) x -10 10
         |  samples f x 0 5 100    (f must be a defined function)""".stripMargin,
    "limit" ->
      """|Compute lim_{v -> point} e. Optional direction: "+" (from right) or "-" (from left).
         |Uses L'Hopital's rule for 0/0 and inf/inf forms; "inf" / "-inf" as limit points.
         |  limit(sin(x)/x, x, 0)       -> 1.0 (L'Hopital)
         |  limit(1/x, x, 0, +)         -> inf
         |  limit(1/x, x, 0, -)         -> -inf
         |  limit(atan(x), x, inf)       -> 1.5708 (pi/2)
         |  limit(1/x, x, inf)           -> 0.0""".stripMargin,
    "laplace" ->
      """|Compute the Laplace transform L{e(t)} with output variable s.
         |Linearity, powers, exponentials, sin/cos, and the first-shift theorem e^{at}*g(t).
         |  laplace(1, t, s)             -> (1.0 / s)
         |  laplace(t^2, t, s)           -> (2.0 / (s ^ 3.0))
         |  laplace(sin(3*t), t, s)      -> 3/(s^2+9)
         |  laplace(exp(2*t)*cos(t), t, s) -> (s-2)/((s-2)^2+1) via first-shift
         |Stays symbolic when no rule applies.
         |A model in an unknown function y of t, its derivatives written y' and y'' (inside
         |this call only), becomes an equation in Y that solve reads:
         |  laplace(y'' + 3*y' + 2*y = 0, y, t, s)           initial values y0, dy0 as symbols
         |  laplace(y'' + y = 0, y, t, s, [[1, 0]])           given as [[y(0), y'(0)]]
         |  laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0) -> k*Y + c*s*Y + m*s^2*Y = U
         |  solve(laplace(...), Y)                            -> Y := U/(k + c*s + m*s^2)
         |The model must be linear with constant coefficients; otherwise a note says why.""".stripMargin,
    "fourier" ->
      """|Compute the two-sided Fourier transform F{e(t)} = integral of e(t)*exp(-i*w*t) over
         |the whole line, as L{e(t)}(i*w) + L{e(-t)}(-i*w).  fourierCausal(e, t, w) is the
         |transform of e(t)*u(t), L{e(t)}(i*w).
         |  fourier(exp(-abs(t)), t, w)          -> 2/(1 + w^2)
         |  fourier(step(t + 1) - step(t - 1), t, w)   the pulse: 2*sin(w)/w
         |  fourierCausal(exp(-2*t), t, w)       -> 1/(2 + i*w)
         |Stays unevaluated, with a note, when a Laplace transform has a pole on or right of
         |the imaginary axis: fourier(1), fourier(cos(t)) and fourier(exp(-t)) do not converge
         |(their transforms need Dirac deltas, or do not exist).""".stripMargin,
    "invlaplace" ->
      """|Compute the inverse Laplace transform L-1{f(s)} with output variable t.
         |Rational f(s) = N(s)/D(s) by partial fractions: simple, repeated and complex poles of
         |any degree, plus linearity.
         |  invlaplace(1/s^2, s, t)          -> t
         |  invlaplace(1/(s-3), s, t)        -> exp(3*t)
         |  invlaplace(2/(s^2+4), s, t)      -> sin(2*t)
         |  invlaplace(3/((s-2)^2+9), s, t)  -> exp(2*t)*sin(3*t) via completing the square
         |  invlaplace(1/s^3, s, t)          -> t^2/2 (a repeated pole)
         |Stays unevaluated for a repeated irreducible quadratic beyond the square, symbolic
         |coefficients, or non-rational input.""".stripMargin,
    "eigen" ->
      """|Compute the eigenvalues of a square matrix.
         |Returns a 1xn row [[l1, ..., ln]]; real eigenvalues are _Number, complex pairs are _Complex.
         |Balancing, Hessenberg reduction and the Francis double-shift QR iteration; listed by
         |real part, then imaginary part.  An exact operand is read as dense.
         |  eigen([[4, 1], [1, 3]])          -> [[4.61803, 2.38197]]
         |  eigen([[0, -1], [1, 0]])         -> [[(0.0 + 1.0i), (0.0 - 1.0i)]]
         |Access element k (1-based): at(eigen(A), 1, k)""".stripMargin,
    "solveSystem" ->
      """|Solve m linear equations in n unknowns, m >= n: more equations than unknowns are
         |solved when they are consistent, exactly in exact mode (also over a surd's radical)
         |or by least squares checked against each equation; nearly dependent numeric columns,
         |an inconsistent system and an under-determined one are declined with a note.
         |  solveSystem([[2*x + y = 3, x - y = 0]], x, y)   -> [[x = 1.0, y = 1.0]]
         |  solveSystem([[u = 1], [v = 2], [u + v = 3]], u, v)   the equations as a column
         |  Named equation matrices work: solveSystem(S, x, y)""".stripMargin,
  )

  /** Returns the help text for a specific `topic`, or the full help listing when not found.
   *
   *  @param topic the command token to look up (e.g. `"simplify"`, `":="`)
   *  @return topic-specific text, or `help` when the topic is unknown
   */
  def helpTopic(topic: String): String =
    if topic.isEmpty then help else helpTopics.getOrElse(topic, help)

  /** The full command-summary listing printed by `help` with no argument. */
  val help: String =
    """x := 3.001           bind a value (constant right-hand side)
      |f := sin(x) + x      define a function (right-hand side with free variables)
      |h := lhs = rhs       bind a named equation (use with solve(h, x))
      |g := consolidate(e)  freeze the simplified+evaluated result of e into g (not late-bound)
      |L, U, P := lu(A)     bind multiple names to a decomposition result (1xn row)
      |lhs = rhs            equation: true/false once both sides are concrete; stays
      |                     symbolic with free variables; solvable via solve()
      |lhs == rhs           equality check: same as "=" but not accepted by solve()
      |<expression>         evaluate, e.g.  f + 1  or  limit(sin(x)/x, x, 0)
      |simplify <expr>      structural simplification (matrix algebra is carried out,
      |                     then each element is simplified; scalars ignore bindings)
      |expand <expr>        distribute products over sums (matrix algebra as above)
      |a and b, not a, ...  logic connectives (loosest first): iff, implies, or, xor, and,
      |                     not; literals true/false/unknown (three-valued Kleene)
      |truth <expr>         print the truth table over the expression's free variables
      |truth3 <expr>        three-valued table: false / unknown / true per variable
      |time <line>          run the line and note its elapsed time; see "help time"
      |fact(n), Gamma(z)    factorial and gamma family; see "help fact"
      |Γ(z), β(x,y)   Greek aliases; ALT-\ g / ALT-\ b; see "help greek"
      |taylor(e,v,pt,n)     Taylor/Maclaurin expansion; see "help taylor"
      |fourierSeries(...)   Fourier series over one period; see "help fourierSeries"
      |pade(e,v,m,n)        Pade [m/n] rational approximant; see "help pade"
      |precision <n>        set decimal precision
      |colors <scheme>      syntax highlighting: dark | light | none  (default: dark)
      |exact on | off       exact rational arithmetic; see "help exact" (default: off)
      |exact precision <n>  digits an irrational is approximated to (default: 30, max 1000)
      |pretty on | off      multi-line, column-aligned matrix display (default: off)
      |latex on | off       also emit each result as LaTeX (default: off); the text
      |                     answer is unchanged, so only a front end that typesets
      |                     is affected -- see "help latex"
      |logic symmetric on|off  spell truth values as -1 / 0 / 1 instead of
      |                     false / unknown / true (symmetric ternary; default: off)
      |logic <semantics>    fuzzy t-norm: minmax | product | lukasiewicz (default: minmax)
      |defuzz(e, v, lo, hi[, method])  defuzzify a curve: centroid (default) | mom | bisector
      |cnf(e), dnf(e)       conjunctive / disjunctive normal form
      |mindnf(e), mincnf(e) a minimal sum of products / product of sums (fewest terms,
      |                     then fewest literals); a note says when several exist
      |equivalent(f, g)     true when two formulas agree on every row of the truth table
      |number theory        gcd( lcm( modinv( crt( isprime( factorint( totient( primepi(
      |                     cfrac( farey( bernoulli( stirling1( stirling2( bell( partitions(
      |floor( ceil( round( mod(   integer parts and the remainder with the divisor's sign;
      |                     round sends a tie away from zero
      |re( im( arg( conj(   the parts of a complex number, element-wise on a matrix
      |matrices             det( inv( lu( qr( eig( jordan( chol( svd( pinv( rank( norm(
      |                     dot( cross( trace( size( expm( hcat( vcat( kron( submatrix(
      |statistics           mean( variance( median( sort( quantile( regress( ttest( proptest(
      |                     chisqtest( vartest( anova( bincounts( bayes( posterior( draw(
      |control              tfpoles( tfzeros( isStable( c2d( stateSpace( dlsim( routhTable(
      |                     damp( margin( dcgain( bode( nyquist( d2c( acker( controllable( ctrb(
      |                     linearize( arx( dlqr( kalmanStep( ss2tf( tf2ss(
      |optimization         stationary( convex( lagrange( kkt( minimize( qp( lsqfit( nlp( lp(
      |                     nsolve(
      |transforms           laplace( fourier( fourierCausal( invlaplace( ztrans( dft( conv(
      |exact values         rationalize(x) makes a decimal exact; √13 types an exact root
      |                     decimal(x, n) writes x to n decimals; digits(x) is its size
      |                     dyadic(x) is a Double's exact binary value
      |                     every function, with its arguments, is in the cheat sheet:
      |                     https://lycogrypho.github.io/Leonardo/cheatsheet.html
      |env                  list precision, bindings, and definitions
      |unset <name>         remove a binding or definition
      |:load <file>         run a session script (bindings/definitions/commands)
      |:save <file>         write the current session state to a replayable script
      |help                 this summary
      |quit | exit          leave""".stripMargin

  /** Reads a saved session and replays it.  Backs `:load`.
   *
   *  **The storage medium is platform-specific; this dispatch is not** (issue F_0003 phase 2).
   *  `SessionIO` is a file path on the JVM and a `localStorage` key in the browser, so
   *  `:load work` means the same thing in both and only the medium differs.  What made that
   *  cheap is that `Session.load` was already pure string-in: the file system was the only
   *  JVM-bound part of the command, and it was never inside `Session`.
   *
   *  @param session the session to replay the script into
   *  @param path    the session name — a file path on the JVM, a storage key in a browser
   *  @return the script's own output, or a message explaining why it could not be read
   */
  def loadFile(session: Session, path: String): String =
    SessionIO.read(path) match
      case Right(text) => session.load(text)
      case Left(why)   => s"could not read $path: $why"

  /** Writes the session's replayable script.  Backs `:save`; see [[loadFile]] on storage.
   *
   *  @param session the session to serialise
   *  @param path    the session name — a file path on the JVM, a storage key in a browser
   *  @return a confirmation, or a message explaining why it could not be written
   */
  def saveFile(session: Session, path: String): String =
    // Overwriting stays the behaviour (owner, F_0151) -- a session saved repeatedly under one
    // name is the normal case -- but the answer says so, since it is the one data loss here.
    val replacing = SessionIO.exists(path)
    SessionIO.write(path, session.script) match
      case Right(_)  => if replacing then s"saved to $path (replacing the session saved there before)" else s"saved to $path"
      case Left(why) => s"could not write $path: $why"

  /** Interprets one line read by the REPL loop, resolving the commands `execute` cannot:
   *  the file-IO `:load`/`:save` and the `quit`/`exit` sentinels.  A `None` line stands
   *  for end-of-input (Ctrl-D).  Returns `None` to stop the loop, or `Some(output)` to
   *  continue — `output` is the (possibly empty) text to print.  This keeps the loop's
   *  dispatch logic unit-testable; only the JLine plumbing in `repl()` is interactive-only.
   *
   *  @param session the active `Session` that accumulates state
   *  @param line    the input line, or `None` for end-of-input
   *  @return `None` to terminate the loop; `Some(output)` to continue
   */
  def step(session: Session, line: Option[String]): Option[String] =
    line match
      case None | Some("quit") | Some("exit") => None
      case Some(s":load $path")               => Some(loadFile(session, path.trim))
      case Some(s":save $path")               => Some(saveFile(session, path.trim))
      case Some(other)                        => Some(session.execute(other))
