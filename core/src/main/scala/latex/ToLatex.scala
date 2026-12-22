package it.grypho.scala.leonardo
package latex

import core.*
import scalar.*
import transform.*
import matrix.{_Norm, NormOrder, _Dot, _Cross, _Trace, _Size, _SizeAlong, _Rationalize, _Dyadic,
               MatSum, MatProduct, MatScale, Transpose, Inverse, Determinant}
import equation.{_Equation, _EqualityCheck, _Comparison, CompareOp}
import logic.{And, Or, Not, Implies, Xor, Iff}

/** Renders an expression as LaTeX source (issue F_0016).
 *
 *  **A second renderer, not a replacement.**  `toString` emits the *input grammar* and must
 *  keep doing so — it is what `:save` writes and what the round-trip invariant re-parses.
 *  LaTeX is display only, and the arrow runs one way: nothing ever reads this back.
 *
 *  **Why the package sits here.**  A renderer that must match on `scalar.Sin` and
 *  `matrix._Matrix` cannot live in `core`, which depends on no domain; it sits *above* every
 *  package, exactly as `parser` does.  `toString` is no counterexample — it is an override on
 *  each node, not a function anywhere.
 *
 *  **Coverage is a curated set plus a fallback** (F_0016 Decision 2): a node without a rule
 *  renders through [[ToLatex.fallback]] as `\mathrm{…}` of its `toString` — *correct and
 *  plain* rather than wrong — which is what lets the emitter improve node by node without
 *  ever being half-broken.  Step 1 covers the scalar operator core; matrices, binders and the
 *  named-function macros are steps 2–4.
 */
object ToLatex:

  // ── precedence ──────────────────────────────────────────────────────────────────
  //
  // The whole point of the pass.  `toString` parenthesises defensively because it must
  // re-parse; LaTeX's \frac and ^{...} carry their own grouping, so transcribing those
  // parentheses would be correct and unreadable.  Every node reports the precedence it
  // renders AT; every context asks for the minimum that needs no brackets.

  /** A slot LaTeX already delimits — a `\frac` argument, a braced exponent, a function
   *  argument list.  Nothing is ever bracketed here, and that is what makes `(a+b)/(c+d)`
   *  come out as `\frac{a + b}{c + d}` with **both** pairs of parentheses gone.
   */
  private val Grouped   = 0
  // D_0008: the connectives and the relations sit BELOW a sum, loosest first, the grammar's own order
  // (`iff` < `implies` < `or` < `xor` < `and` < `not` < a relation), so `x + 1 < 2` needs no bracket and
  // `(a or b) and c` keeps its one.  `Grouped` stays the lowest, so a relation in a delimited slot is
  // never bracketed.
  private val AtIff      = 1
  private val AtImplies  = 2
  private val AtOr       = 3
  private val AtXor      = 4
  private val AtAnd      = 5
  private val AtNot      = 6
  private val AtRelation = 7
  private val AtSum     = 8
  private val AtProduct = 9
  private val AtPower   = 10
  private val Atomic    = 11

  /** Renders `e` for a slot needing at least `min`, bracketing only when it falls short. */
  private def at(e: _Expression, min: Int): String =
    val (text, prec) = render(e)
    if prec < min then s"\\left($text\\right)" else text

  /** Whether `text` would be read as *part of* a numeral set immediately before it.
   *
   *  Juxtaposition is what makes `2 x` rather than `2 \cdot x`, and it is safe only while
   *  nothing on the right can join the coefficient.  **Two shapes can, and both fail
   *  silently**: a leading digit, where the inter-word space vanishes in math mode and `2`
   *  before `3 k` sets as `23k`; and a **numeric** fraction, where `2` before `\frac{1}{3}`
   *  is the mixed number 2⅓ to every reader schooled on them.
   *
   *  The second test looks *inside* the brace rather than refusing every fraction, because
   *  only a numeral fuses: `2\frac{x}{y}` is the product it appears to be, and spelling that
   *  one out would be a worse rendering bought for nothing.
   *
   *  @param text an already-rendered right-hand operand
   *  @return whether a coefficient must be separated from it by an explicit `\cdot`
   */
  private def fusesWithNumeral(text: String): Boolean =
    val Frac = "\\frac{"
    def digitAt(i: Int) = text.length > i && text.charAt(i).isDigit
    digitAt(0) || (text.startsWith(Frac) && digitAt(Frac.length))

  /** Renders an expression as LaTeX.
   *
   *  @param e the expression
   *  @return LaTeX source with no surrounding math delimiters — the caller chooses between
   *          `$…$`, `\[…\]` or a renderer's own API
   */
  def apply(e: _Expression): String = render(e)._1

  /** The traversal: each node returns its LaTeX and the precedence it rendered at. */
  private def render(e: _Expression): (String, Int) = e match

    // A division is a \frac whose two slots are GROUPED -- the case the pass exists for.  It
    // reports AtProduct rather than Atomic so a power still brackets it: \frac{a}{b}^2 reads
    // as b carrying the exponent, and \left(\frac{a}{b}\right)^2 is the honest form.
    case Ratio(a, b) => (s"\\frac{${at(a, Grouped)}}{${at(b, Grouped)}}", AtProduct)

    // Subtraction has no node: `a - b` parses to Sum(a, (-1)*b), and `a - 3k` folds the sign
    // into the coefficient as Sum(a, (-3)*k).  Recognising both here is not cosmetic --
    // every subtraction anyone types arrives in one of these shapes, and rendering them
    // naively gives `a + -1 \cdot b`.  The subtrahend slot asks for AtProduct, so a compound
    // one is bracketed: `a - \left(b + c\right)`.
    case Sum(a, Negated(b)) => (s"${at(a, AtSum)} - ${at(b, AtProduct)}", AtSum)
    case Sum(a, b)          => (s"${at(a, AtSum)} + ${at(b, AtSum)}", AtSum)

    case Negated(b) => (s"-${at(b, AtProduct)}", AtSum)

    // A numeric coefficient juxtaposes (`2 x`); everything else takes an explicit \cdot.
    // Bare juxtaposition of two variables is rejected on purpose: in THIS grammar `xy` is a
    // single identifier, so `x y` in output would suggest an input that means something else.
    // The coefficient also gives up its juxtaposition when the right side would FUSE with it
    // into one numeral -- see `fusesWithNumeral`.
    case Product(n: _Number, b) =>
      val right = at(b, AtProduct)
      val sep   = if fusesWithNumeral(right) then " \\cdot " else " "
      (s"${at(n, Atomic)}$sep$right", AtProduct)
    case Product(a, b)          => (s"${at(a, AtProduct)} \\cdot ${at(b, AtProduct)}", AtProduct)

    // A root is a power written the other way round.  The radicand is Grouped because \sqrt
    // delimits for itself -- the same argument \frac makes -- so `(a+b)^0.5` comes out as
    // `\sqrt{a + b}` rather than `\sqrt{\left(a + b\right)}`.
    case Power(a, Root(2))      => (s"\\sqrt{${at(a, Grouped)}}", Atomic)
    // An odd root only of a base that cannot be negative (F_0297): `\sqrt[3]{x}` reads as the real
    // cube root, while `x^(1/3)` at a negative `x` is the principal complex value here, so a base of
    // unknown sign keeps its exponent.  An even root has no real value there either way.
    case Power(a, Root(degree)) if degree % 2 == 0 || scalar.isNonNegative(a, new Environment()) =>
      (s"\\sqrt[$degree]{${at(a, Grouped)}}", Atomic)

    // The exponent is braced, hence Grouped and never parenthesised; the base must be Atomic,
    // which brackets `(a+b)^2`, `(2x)^2` and `(a/b)^2` while leaving `x^2` alone.  A power
    // reports BELOW Atomic on purpose: as the base of another power it must be re-bracketed,
    // because `x^{2}^{3}` is not a smaller rendering but a LaTeX double-superscript ERROR.
    case Power(a, b) => (s"${at(a, Atomic)}^{${at(b, Grouped)}}", AtPower)

    // ── the binders ──────────────────────────────────────────────────────────
    //
    // The nine nodes `NamedFunction` excludes.  Each prints a variable its `children` omit,
    // which is exactly why a shared `name(children)` rendering cannot serve them: it would
    // emit the integrand and lose the `dx`.  Each also has notation no generic rule reaches.

    // The measure terminates the integrand, but only against a product -- `\int a + b \,dx`
    // genuinely reads as `(\int a) + b\,dx`, so a sum must be bracketed and nothing else need be.
    // Every binder rule prints its variable's NAME rather than rendering a `_Variable` node,
    // so each has to reach the Greek table itself (F_0021) -- without which `theta` is a
    // letter everywhere except under the operator that binds it.
    case _Integral(e, v) => (s"\\int ${at(e, AtProduct)} \\,d${greek(v.variable)}", AtSum)
    case _DefIntegral(e, v, lo, hi) =>
      (s"\\int_{${at(lo, Grouped)}}^{${at(hi, Grouped)}} ${at(e, AtProduct)} \\,d${greek(v.variable)}",
       AtSum)

    // A reduction carries its index and BOTH limits on the operator (F_0037).  The index
    // goes through `greek` by hand like every other binder rule -- without it `theta` would
    // be a letter everywhere except under the operator that binds it (F_0021).  The term is
    // bracketed at sum level for the reason the integrand is: `\sum a + b` reads as
    // `(\sum a) + b`.
    case _Reduction(kind, e, v, lo, hi) =>
      val op = kind match
        case ReduceKind.Sum     => "\\sum"
        case ReduceKind.Product => "\\prod"
      (s"${op}_{${greek(v.variable)} = ${at(lo, Grouped)}}^{${at(hi, Grouped)}} ${at(e, AtProduct)}",
       AtSum)

    // The operator form `\frac{d}{dx}(…)` rather than `\frac{de}{dx}`: the operand is an
    // arbitrary expression, and brackets around it are conventional and never ambiguous.
    case _Derivative(e, v) =>
      (s"\\frac{d}{d${greek(v.variable)}}\\left(${at(e, Grouped)}\\right)", Atomic)

    // The direction rides the POINT, not the operator: `x \to 0^{+}` is where a reader looks
    // for it, and it is the only place it can go without inventing notation.
    case _Limit(e, v, point, dir) =>
      val approach = dir match
        case LimitDir.Both      => at(point, Grouped)
        case LimitDir.FromRight => s"${at(point, Atomic)}^{+}"
        case LimitDir.FromLeft  => s"${at(point, Atomic)}^{-}"
      (s"\\lim_{${greek(v.variable)} \\to $approach} ${at(e, AtProduct)}", AtSum)

    case Transformed(t) => (t.latex, Atomic)

    // ── the named functions with notation of their own ──────────────────────────────
    //
    // These three are not `name(args)` at all, so they precede the generic NamedFunction arm.
    // The operand is Atomic because `a + b!` would otherwise claim only the b.
    case Factorial(e)  => (s"${at(e, Atomic)}!", Atomic)
    case Binom(n, k)   => (s"\\binom{${at(n, Grouped)}}{${at(k, Grouped)}}", Atomic)

    // The base is a SUBSCRIPT, not a second argument: `\log\left(x, 2\right)` would be the
    // grammar's spelling transcribed rather than the notation rendered.  Base 10 is what a
    // bare \log means here, and it is also `log(x)`'s own desugaring -- matched through the
    // widening extractor, so exact mode's _Rational(10) lands on the same arm.
    case LogBase(e, _Number(10.0)) => (s"\\log\\left(${at(e, Grouped)}\\right)", Atomic)
    case LogBase(e, b) =>
      (s"\\log_{${at(b, Grouped)}}\\left(${at(e, Grouped)}\\right)", Atomic)

    case v: _Variable => (greek(v.variable), Atomic)

    // F_0289: the constants are symbols now, so `\pi` is producible from a parsed expression.
    case c: _Constant =>
      val symbol = c.kind match
        case ConstantKind.Pi          => "\\pi"
        case ConstantKind.E           => "e"
        case ConstantKind.EulerGamma  => "\\gamma"
        case ConstantKind.GoldenRatio => "\\varphi"
      (symbol, Atomic)

    // An exact rational stays a FRACTION.  Showing 1/3 as 0.33333 would discard precisely
    // what the exact tier exists to preserve, and `display` is allowed to fall back to a
    // decimal for a long one -- acceptable in a terminal, not in typeset mathematics.
    // Reduced first, because the Lazy gcd policy permits an unreduced pair to reach here.
    case r: _Rational =>
      val g       = r.num.gcd(r.den)
      val (n, d)  = (r.num / g, r.den / g)
      // The sign belongs outside the fraction: -\frac{1}{2}, never \frac{-1}{2}.  That makes
      // the text sum-level, so a product slot brackets it rather than emitting `2 \cdot -...`.
      val body    = if d == 1 then n.abs.toString else s"\\frac{${n.abs}}{$d}"
      if n.signum < 0 then (s"-$body", AtSum) else (body, if d == 1 then Atomic else AtProduct)

    // F_0231: an exact surd as a reader writes it, `a + \frac{p\sqrt{d}}{q}`, the rational part
    // through the rational rule above so its fraction and sign follow the same convention.
    case s: _Surd =>
      val (p, q) = { val g = s.b.num.gcd(s.b.den); (s.b.num / g, s.b.den / g) }
      val root   = if p.abs == BigInt(1) then s"\\sqrt{${s.d}}" else s"${p.abs} \\sqrt{${s.d}}"
      val term   = if q == BigInt(1) then root else s"\\frac{$root}{$q}"
      if s.a.isZero then (if p.signum < 0 then (s"-$term", AtSum) else (term, AtProduct))
      else (s"${render(s.a)._1} ${if p.signum < 0 then "-" else "+"} $term", AtSum)

    // F_0008: an interval is its own delimiter. An exact endpoint renders as the rational it is,
    // a fraction (F_0111: stripping `toString` showed `1/3` where a bare rational shows
    // `\frac{1}{3}`); `Double` endpoints keep the outward-rounded display. The literal node
    // renders its endpoints as expressions.
    case i: _Interval if i.isExact => (s"\\left[${render(i.lo)._1}, ${render(i.hi)._1}\\right]", Atomic)
    case i: _Interval =>
      val d = i.toString
      (s"\\left[${d.substring(1, d.length - 1)}\\right]", Atomic)
    case _IntervalOf(a, b) => (s"\\left[${at(a, Grouped)}, ${at(b, Grouped)}\\right]", Atomic)

    // A matrix is its own delimiter, so it is Atomic, and every cell sits in an alignment
    // slot that groups for itself -- hence Grouped and never bracketed.
    case m: _MatrixShaped => (pmatrix(m.rows, m.cols, i => at(m.children(i), Grouped)), Atomic)
    case m: _MatrixValue  =>
      (pmatrix(m.rows, m.cols, i => render(_Number(m.toVector(i)))._1), Atomic)

    // Concrete values render as the REPL shows them.  A leading minus makes the text a sum-
    // level term, so `2 \cdot -3.0` can never be emitted -- the slot brackets it instead.
    case n: _Number =>
      val text = number(n.d)
      (text, if n.d < 0 then AtSum else if text.contains("\\times") then AtProduct else Atomic)
    // F_0484: a readout typesets its digits, as the REPL shows them; a negative one is a sum-level term.
    case d: _DecimalText => (d.display, if d.value.signum < 0 then AtSum else Atomic)
    // A non-real complex value is a sum `a + bi` or a product `bi`: Atomic made `(2i)^x` render
    // `2.0i^{x}`, read as `2·iˣ` (F_0206).  Only the bare `i` is a single symbol.
    // F_0502: an exact complex number with its parts as fractions, `-1 + 2i`, `\frac{1}{2}i`; bracketed as a
    // sum, as the `Double` one is, a lone imaginary part a product.
    case c: _ExactComplex =>
      val mag  = c.im.abs
      val term = if mag == _Rational.One then "i" else s"${render(mag)._1}i"
      if c.re.isZero then (if c.im.signum < 0 then (s"-$term", AtSum) else (term, AtProduct))
      else (s"\\left(${render(c.re)._1} ${if c.im.signum < 0 then "-" else "+"} $term\\right)", Atomic)
    case c: _Complex =>
      val text = escape(c.toString)
      (text, if text == "i" || text.startsWith("(") then Atomic
             else if text.startsWith("-") then AtSum else AtProduct)
    case v: _Value =>
      val text = escape(v.toString)
      (text, if text.startsWith("-") then AtSum else Atomic)

    // The absolute value is its own delimiter — `\left|…\right|`, never `\mathrm{abs}(…)`
    // (F_0036).  The bars group for themselves, so the content is Grouped; the pair is
    // Atomic for the same reason a matrix is.  Must precede the generic NamedFunction arm,
    // which would otherwise render the grammar's spelling instead of the notation.
    case Abs(e) => (s"\\left|${at(e, Grouped)}\\right|", Atomic)
    // F_0501: the parts of a complex number in the textbook notation; the conjugate is a bar,
    // which groups its content as the absolute value's bars do.
    case Re(e)   => (s"\\operatorname{Re}\\left(${at(e, Grouped)}\\right)", Atomic)
    case Im(e)   => (s"\\operatorname{Im}\\left(${at(e, Grouped)}\\right)", Atomic)
    case Arg(e)  => (s"\\arg\\left(${at(e, Grouped)}\\right)", Atomic)
    case Conj(e) => (s"\\overline{${at(e, Grouped)}}", Atomic)

    // F_0324: the floor and the ceiling are their own delimiters too; the remainder is the infix
    // `\bmod`, at product level.  `round` has no bracket notation and takes the generic arm.
    case Floor(e)  => (s"\\left\\lfloor ${at(e, Grouped)}\\right\\rfloor", Atomic)
    case Ceil(e)   => (s"\\left\\lceil ${at(e, Grouped)}\\right\\rceil", Atomic)
    case Mod(a, b) => (s"${at(a, AtProduct)} \\bmod ${at(b, AtProduct)}", AtProduct)
    // F_0448: round's name with the mode as a subscript (none for the default), the decimals a second argument
    case RoundBy(e, m) => (s"\\mathrm{round}_{\\mathrm{${m.word}}}\\left(${at(e, Grouped)}\\right)", Atomic)
    case RoundTo(e, d, m) =>
      val sub = if m == RoundMode.Away then "" else s"_{\\mathrm{${m.word}}}"
      (s"\\mathrm{round}$sub\\left(${at(e, Grouped)}, ${at(d, Grouped)}\\right)", Atomic)

    // A norm is its own delimiter in the same way (F_0039), its order a subscript: a whole order
    // as an integer and `inf` as \infty, since `_{1.0}` and `_{Infinity}` are no one's notation.
    case _Norm(x, order) =>
      val sub = order match
        case NormOrder.Default                             => ""
        case NormOrder.Frobenius                           => "_{F}"
        case NormOrder.Of(_Number(d)) if d.isPosInfinity   => "_{\\infty}"
        case NormOrder.Of(_Number(d)) if Whole.isWhole(d)  => s"_{${d.toLong}}"
        case NormOrder.Of(p)                               => s"_{${at(p, Grouped)}}"
      (s"\\left\\lVert ${at(x, Grouped)}\\right\\rVert$sub", Atomic)

    // The two vector products are infix, at product level (F_0160, F_0161); the trace takes the
    // conventional upright name (F_0162).
    case _Dot(u, v)   => (s"${at(u, AtProduct)} \\cdot ${at(v, AtProduct)}", AtProduct)
    case _Cross(u, v) => (s"${at(u, AtProduct)} \\times ${at(v, AtProduct)}", AtProduct)
    case _Trace(m)    => (s"\\operatorname{tr}\\left(${at(m, Grouped)}\\right)", Atomic)
    // F_0170: no notation for a conversion between tiers, so the call's own name, upright.
    case _Rationalize(x, d) =>
      (s"\\operatorname{rationalize}\\left(${(x :: d.toList).map(at(_, Grouped)).mkString(", ")}\\right)", Atomic)
    case _Dyadic(x) => (s"\\operatorname{dyadic}\\left(${at(x, Grouped)}\\right)", Atomic)   // F_0481, as rationalize
    // F_0173: no agreed notation for a shape, so the call's own name, upright.
    case _Size(m)          => (s"\\operatorname{size}\\left(${at(m, Grouped)}\\right)", Atomic)
    case _SizeAlong(m, k)  => (s"\\operatorname{size}\\left(${at(m, Grouped)}, ${at(k, Grouped)}\\right)", Atomic)

    // ── D_0008: the matrix operations, the relations and the connectives ─────────────────────
    //
    // The parser builds MatSum/MatProduct/MatScale on matrix-shaped operands where it would build
    // Sum/Product otherwise, so they render exactly as the scalar nodes do (the subtraction and the
    // coefficient rules included) through a display-only scalar node.
    case MatSum(a, b)      => render(Sum(a, b))
    case MatScale(k, m)    => render(Product(k, m))
    case MatProduct(a, b)  => (s"${at(a, AtProduct)} \\cdot ${at(b, AtProduct)}", AtProduct)
    case Transpose(m)      => (s"${at(m, Atomic)}^{\\mathsf{T}}", AtPower)
    case Inverse(m)        => (s"${at(m, Atomic)}^{-1}", AtPower)
    case Determinant(m)    => (s"\\det\\left(${at(m, Grouped)}\\right)", Atomic)

    // A relation's sides are sums at most; `==` is a TEST, not an equation, and says so.
    case _Equation(l, r)      => (s"${at(l, AtSum)} = ${at(r, AtSum)}", AtRelation)
    case _EqualityCheck(l, r) => (s"${at(l, AtSum)} \\stackrel{?}{=} ${at(r, AtSum)}", AtRelation)
    case _Comparison(l, op, r) =>
      val sym = op match
        case CompareOp.Lt => "<"
        case CompareOp.Gt => ">"
        case CompareOp.Le => "\\le"
        case CompareOp.Ge => "\\ge"
        case CompareOp.Ne => "\\ne"
      (s"${at(l, AtSum)} $sym ${at(r, AtSum)}", AtRelation)

    // The connectives at the grammar's precedence: `and`, `xor`, `or` fold left, so a right operand of
    // their own level is bracketed (the tree says so); `implies` folds right; `iff` does not chain, so
    // both sides of one are bracketed at its level.  A relation under `not` is bracketed although the
    // grammar would not need it, since `\lnot x > 0` reads as `(\lnot x) > 0` (the F_0327 rule).
    case Not(a)        => (s"\\lnot ${at(a, AtSum)}", AtNot)
    case And(a, b)     => (s"${at(a, AtAnd)} \\land ${at(b, AtAnd + 1)}", AtAnd)
    case Xor(a, b)     => (s"${at(a, AtXor)} \\oplus ${at(b, AtXor + 1)}", AtXor)
    case Or(a, b)      => (s"${at(a, AtOr)} \\lor ${at(b, AtOr + 1)}", AtOr)
    case Implies(a, b) => (s"${at(a, AtImplies + 1)} \\Rightarrow ${at(b, AtImplies)}", AtImplies)
    case Iff(a, b)     => (s"${at(a, AtIff + 1)} \\Leftrightarrow ${at(b, AtIff + 1)}", AtIff)

    // Every other named function: LaTeX's own operator where one exists, upright otherwise.
    case f: NamedFunction =>
      val args = f.children.map(at(_, Grouped)).mkString(", ")
      (s"${operator(f.name)}\\left($args\\right)", Atomic)

    case other => (fallback(other), Atomic)

  /** The LaTeX operator for a function name, upright otherwise.
   *
   *  **Not cosmetic.**  `\sin` carries operator spacing that `\mathrm{sin}` does not, which is
   *  how a reader tells a function from a product of three variables.  Three groups:
   *
   *   -  names LaTeX spells identically (`sin`, `ln`, `cosh`, …) — the macro is the name;
   *   -  names where **the grammar and mathematics disagree**: this library says `asin`,
   *      mathematics says `arcsin`, and LaTeX provides `\arcsin`.  Rendering `\mathrm{asin}`
   *      would be faithful to the input and wrong as notation;
   *   -  `Gamma`, which is the Greek letter itself.
   *
   *  Everything else stays `\mathrm{…}` **deliberately**: `sech` and the inverse hyperbolics
   *  have no built-in macro and no single agreed spelling (`arsinh`? `arcsinh`? `sinh^{-1}`?),
   *  so upright is correct and neutral while inventing a macro would not be.
   */
  private def operator(name: String): String = Operators.getOrElse(name, s"\\mathrm{${escape(name)}}")

  private val Operators: Map[String, String] =
    val identical = List("sin", "cos", "tan", "sec", "csc", "cot",
                         "sinh", "cosh", "tanh", "coth", "exp", "ln", "log")
    identical.map(n => n -> s"\\$n").toMap ++ Map(
      "asin"  -> "\\arcsin", "acos" -> "\\arccos", "atan" -> "\\arctan",
      "Gamma" -> "\\Gamma",
      // F_0056: both the join and the reduction are written \max / \min in mathematics.
      "max" -> "\\max", "min" -> "\\min", "maximum" -> "\\max", "minimum" -> "\\min"
    )

  /** A variable's name as a Greek letter when it *is* one, unchanged otherwise.
   *
   *  **Whole-name match only.**  A prefix match would rename `alphabet` to `\alpha bet`, and
   *  silently renaming a user's variable is worse than leaving it plain.  `omicron` is absent
   *  because LaTeX has no macro for it — it is an ordinary `o`.
   *
   *  Note `pi` and `e` cannot reach here: the parser folds both to numbers at parse time, so
   *  `\pi` is not producible from a parsed expression.  That is a property of the grammar,
   *  not a gap in this table.
   */
  /** A number as typeset (F_0206): `\infty` for an infinity, and an exponent as `× 10^{k}` — the
   *  REPL's `1.0E-4` set as `1.0E − 4`, and `inf` as three italic letters. */
  private def number(d: Double): String =
    if d == Double.PositiveInfinity then "\\infty"
    else if d == Double.NegativeInfinity then "-\\infty"
    else
      val text = _Number(d).toString
      text.indexOf('E') match
        case -1 => text
        case i  => s"${text.take(i)} \\times 10^{${text.drop(i + 1)}}"

  private def greek(name: String): String =
    // A name with an underscore is a base and a subscript, `x_1` → `x_{1}`, the rest escaped:
    // emitted raw, `a_b_c` was a LaTeX double-subscript error and `my_var` a subscripted `v`
    // (F_0206).  The base still finds its Greek letter, so `theta_0` is `\theta_{0}`.
    name.indexOf('_') match
      case -1 => Greek.getOrElse(name, name)
      case i  => s"${Greek.getOrElse(name.take(i), name.take(i))}_{${escape(name.drop(i + 1))}}"

  private val Greek: Map[String, String] =
    val lower = List("alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta",
                     "iota", "kappa", "lambda", "mu", "nu", "xi", "rho", "sigma", "tau",
                     "upsilon", "phi", "chi", "psi", "omega")
    val upper = List("Gamma", "Delta", "Theta", "Lambda", "Xi", "Pi", "Sigma", "Upsilon",
                     "Phi", "Psi", "Omega")
    (lower ++ upper).map(n => n -> s"\\$n").toMap

  /** Lays out `rows × cols` cells as a `pmatrix`, reading each by its row-major index.
   *
   *  Shared by the symbolic and dense carriers so the two cannot drift: they differ only in
   *  what a cell *is* — an `_Expression` against a `Double` — which is exactly what the
   *  `cell` function absorbs.
   *
   *  @param rows the row count
   *  @param cols the column count
   *  @param cell the already-rendered cell at a row-major index
   */
  private def pmatrix(rows: Int, cols: Int, cell: Int => String): String =
    val body = (0 until rows)
      .map(i => (0 until cols).map(j => cell(i * cols + j)).mkString(" & "))
      .mkString(" \\\\ ")
    s"\\begin{pmatrix} $body \\end{pmatrix}"

  /** Everything without a rule yet: its `toString`, escaped, upright.
   *
   *  **Correct and plain rather than wrong** — a node with no rule reads as itself instead of
   *  producing malformed LaTeX or vanishing.  `\mathrm` also stops the renderer italicising
   *  what is really source text.
   */
  private def fallback(e: _Expression): String = s"\\mathrm{${escape(e.toString)}}"

  /** Escapes every character LaTeX reads as markup.
   *
   *  **Load-bearing precisely because of the fallback**: a `toString` is full of `^`, `_` and
   *  parentheses-of-meaning, and one unescaped `^` turns the document into an error — or,
   *  worse, silently changes what is displayed.
   */
  private[latex] def escape(s: String): String =
    val sb = new StringBuilder
    s.foreach {
      case '\\'                       => sb ++= "\\textbackslash{}"
      case '^'                        => sb ++= "\\textasciicircum{}"
      case '~'                        => sb ++= "\\textasciitilde{}"
      case c if "#$%&_{}".contains(c) => sb += '\\'; sb += c
      case c                          => sb += c
    }
    sb.toString

  /** Matches the five integral transforms, rendering each in its own calligraphic operator.
   *
   *  One extractor rather than five cases because they differ only in a symbol and whether
   *  the operator is inverted — the *shape* `\mathcal{X}\{f\}(result)` is identical, and
   *  writing it five times would be five chances for the spacing to drift.
   *
   *  **Which variable appears is the subtle part.**  Each node carries two: a binder the
   *  transform consumes and a variable the answer is a function of.  `children` holds only
   *  the operand, so both names would be lost by any generic rendering — and it is the
   *  *second* that belongs in the output, since `\mathcal{L}\{t\}(s)` is a function of `s`.
   */
  private object Transformed:
    def unapply(e: _Expression): Option[Transformed] = e match
      case _Laplace(f, _, s)           => Some(Transformed("L", inverse = false, f, s))
      case _InverseLaplace(f, _, t)    => Some(Transformed("L", inverse = true,  f, t))
      case _Fourier(f, _, w)           => Some(Transformed("F", inverse = false, f, w))
      // F_0141: the causal transform carries a `+` subscript, the one-sided half of F.
      case _FourierCausal(f, _, w)     => Some(Transformed("F", inverse = false, f, w, "_{+}"))
      case _ZTransform(f, _, z)        => Some(Transformed("Z", inverse = false, f, z))
      case _InverseZTransform(f, _, n) => Some(Transformed("Z", inverse = true,  f, n))
      case _                           => None

  /** One transform's rendering data: the operator letter, whether it is inverted, the operand
   *  and the variable the result is a function of.
   */
  private case class Transformed(symbol: String, inverse: Boolean,
                                 operand: _Expression, result: _Variable, subscript: String = ""):
    /** `\mathcal{L}\{f\}(s)` — the braces are escaped, since bare ones would group silently. */
    def latex: String =
      val op = if inverse then s"\\mathcal{$symbol}^{-1}" else s"\\mathcal{$symbol}$subscript"
      s"$op\\left\\{${at(operand, Grouped)}\\right\\}(${greek(result.variable)})"

  /** Matches an exponent that denotes an `n`-th root, answering `n`.
   *
   *  **Three shapes, one meaning.**  `x^0.5` arrives as a `Double` literal, `x^(1/2)` as a
   *  `Ratio` of two literals that nothing folds at parse time, and exact mode produces a
   *  `_Rational` — all three are the same square root to a reader, so all three must find
   *  the radical or the rendering would depend on how the user happened to type it.
   *
   *  Only a **unit** fraction qualifies: `x^(2/3)` is a genuine power and stays one, since
   *  `\sqrt[3]{x^2}` is a different (if equal) statement and not what was written.  The
   *  degree is capped at a readable size — past that `\sqrt[97]{}` is worse than the power.
   */
  private object Root:
    private val MaxDegree = 9

    def unapply(e: _Expression): Option[Int] = e match
      // Matches a _Rational of one half too: `_Number` is a widening extractor, so exact mode
      // finds the square root here without a case of its own.
      case _Number(0.5)                    => Some(2)
      // Reduced first, as the `_Rational` arm is: the gcd policy lets `8/16` reach here (F_0206).
      case r: _Rational if r.num / r.num.gcd(r.den) == 1 => degreeOf(BigDecimal(r.den / r.num.gcd(r.den)))
      case Ratio(_Number(1.0), _Number(d)) => degreeOf(BigDecimal(d))
      case _                               => None

    /** A denominator is a root degree only when it is a WHOLE number in `2..MaxDegree`.
     *
     *  The wholeness test is load-bearing: truncating would read `x^(1/3.5)` as a cube root,
     *  which is a different number rendered with total confidence.
     */
    private def degreeOf(den: BigDecimal): Option[Int] =
      if den.isWhole && den >= 2 && den <= MaxDegree then Some(den.toInt) else None

  /** Matches the AST's spellings of a negated term, answering its positive counterpart.
   *
   *  Display-only arithmetic: the rebuilt positive node exists just long enough to be
   *  rendered, never stored.  An **exact** negative coefficient is negated by `_Rational.negate`,
   *  which is exact (F_0412: it was matched only at the bare `-1`, on the belief that negating
   *  it would demote it, and `x - 1/2*y` typeset as `x + \left(-\frac{1}{2}\right) \cdot y`).
   */
  private object Negated:
    def unapply(e: _Expression): Option[_Expression] = e match
      case Product(_Number(-1.0), b)       => Some(b)
      case Product(n: _Number, b) if n.d < 0 => Some(Product(_Number(-n.d), b))
      // A matrix difference is `MatSum(a, MatScale(-1, b))` (D_0008), the parser's `mkNeg` on a matrix.
      case Product(r: _Rational, b) if r.signum < 0 => Some(Product(r.negate, b))
      case MatScale(_Number(-1.0), b)       => Some(b)
      case MatScale(n: _Number, b) if n.d < 0 => Some(MatScale(_Number(-n.d), b))
      case MatScale(r: _Rational, b) if r.signum < 0 => Some(MatScale(r.negate, b))
      case n: _Number if n.d < 0           => Some(_Number(-n.d))
      // An exact negative TERM negates exactly — no demotion — so `x - 1/3` renders
      // `x - \frac{1}{3}`, not `x + -\frac{1}{3}` (F_0206).
      case r: _Rational if r.signum < 0    => Some(r.negate)
      case _                               => None
