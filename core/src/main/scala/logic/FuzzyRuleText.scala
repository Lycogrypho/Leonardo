package it.grypho.scala.leonardo
package logic

import core.MaxExpressionDepth
import scala.util.parsing.combinator.RegexParsers


/** The rule language of `fis(...)` (F_0417): one quoted rule, read into a [[FuzzyRule]].
 *
 *  {{{
 *  rule       ::= "if" condition "then" conclusion ["(" number ")"]     -- the number is the weight
 *  condition  ::= conjunct ("or" conjunct)*
 *  conjunct   ::= negated ("and" negated)*
 *  negated    ::= "not" negated | "(" condition ")" | name "is" ["not"] hedge* name
 *  hedge      ::= "very" | "somewhat"
 *  conclusion ::= name "is" name                    -- Mamdani: an output term
 *               | name "=" affine                   -- Sugeno: a constant, or affine in the inputs
 *  affine     ::= ["+" | "-"] summand (("+" | "-") summand)*
 *  summand    ::= number ["*"] name | number | name
 *  }}}
 *
 *  The words are matched only inside a rule string, so none is reserved in the grammar; a name is one
 *  of the grammar's (`[a-zA-Z][a-zA-Z0-9_]*`) and is not one of this language's words.  The rule's
 *  names are resolved by [[fuzzyController]], which says which one is unknown; only a Sugeno
 *  conclusion's names are resolved here, since its coefficients are ordered by the inputs.
 */
private[leonardo] object FuzzyRuleText extends RegexParsers:

  /** The words of the rule language, never a name. */
  private val Words = Set("if", "then", "is", "and", "or", "not", "very", "somewhat")

  private def word(w: String): Parser[String] = s"$w(?![a-zA-Z0-9_])".r

  private val name: Parser[String] = "[a-zA-Z][a-zA-Z0-9_]*".r ^? (
    { case s if !Words(s) => s },
    s => s"'$s' is a word of the rule language, not a name")

  private val number: Parser[Double] =
    """(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?""".r ^^ (_.toDouble)

  private lazy val condition: Parser[Antecedent] =
    rep1sep(conjunct, word("or")) ^^ (_.reduceLeft(Antecedent.Disjunction(_, _)))

  private lazy val conjunct: Parser[Antecedent] =
    rep1sep(negated, word("and")) ^^ (_.reduceLeft(Antecedent.Conjunction(_, _)))

  /** How deep the rule being read is nested: `not` and `(` recurse, bounded at `core.MaxExpressionDepth` (F_0463) as
   *  the main grammar bounds its own, by the same `ThreadLocal` mechanism.  An `Error`, not a `Failure`, so no
   *  alternative is tried and the message reaches the user. */
  private val depth: ThreadLocal[Int] = new ThreadLocal[Int] {
    override def initialValue(): Int = 0
  }

  private def deeper(p: => Parser[Antecedent]): Parser[Antecedent] = Parser { in =>
    val d = depth.get()
    if d >= MaxExpressionDepth then Error(s"the rule is nested deeper than $MaxExpressionDepth", in)
    else
      depth.set(d + 1)
      try p(in)
      finally depth.set(d)
  }

  private lazy val negated: Parser[Antecedent] =
    (word("not") ~> deeper(negated) ^^ Antecedent.Negation.apply) |
      ("(" ~> deeper(condition) <~ ")") |
      (name ~ (word("is") ~> opt(word("not"))) ~ rep(word("very") | word("somewhat")) ~ name ^^ {
        case v ~ not ~ hedges ~ t =>
          val hedged = hedges.foldRight(Antecedent.Is(v, t): Antecedent) {
            case ("very", a) => Antecedent.Concentrated(a)
            case (_, a)      => Antecedent.Dilated(a)
          }
          if not.isDefined then Antecedent.Negation(hedged) else hedged
      })

  /** A summand of an affine conclusion: `(Some(name), coefficient)`, or `(None, constant)`. */
  private val summand: Parser[(Option[String], Double)] =
    (number ~ (opt("*") ~> name) ^^ { case c ~ n => (Some(n), c) }) |
      (number ^^ (c => (None, c))) |
      (name ^^ (n => (Some(n), 1.0)))

  private val signed: Parser[Double] = ("+" ^^^ 1.0) | ("-" ^^^ -1.0)

  private val affine: Parser[List[(Option[String], Double)]] =
    opt(signed) ~ summand ~ rep(signed ~ summand) ^^ { case s ~ first ~ rest =>
      def scaled(k: Double, t: (Option[String], Double)) = (t._1, k * t._2)
      scaled(s.getOrElse(1.0), first) :: rest.map { case k ~ t => scaled(k, t) }
    }

  /** A conclusion before its Sugeno names are resolved. */
  private enum Said:
    case IsTerm(output: String, term: String)
    case Equals(output: String, summands: List[(Option[String], Double)])

  private val conclusion: Parser[Said] =
    (name ~ (word("is") ~> name) ^^ { case o ~ t => Said.IsTerm(o, t) }) |
      (name ~ ("=" ~> affine) ^^ { case o ~ a => Said.Equals(o, a) })

  private val rule: Parser[(Antecedent, Said, Option[Double])] =
    word("if") ~> condition ~ (word("then") ~> conclusion) ~ opt("(" ~> number <~ ")") ^^ {
      case a ~ c ~ w => (a, c, w)
    }

  /** One rule string read against the controller's inputs.
   *  @param text   the rule as written between the quotes
   *  @param inputs the input names, in order: a Sugeno conclusion's coefficients follow it
   *  @return the rule, or why the text is not one
   */
  def read(text: String, inputs: Seq[String]): Either[String, FuzzyRule] =
    parseAll(rule, text) match
      case NoSuccess.I(msg, next) => Left(s"$msg at column ${next.pos.column}")
      case Success((antecedent, said, weight), _) =>
        val concluded: Either[String, Consequent] = said match
          case Said.IsTerm(o, t) => Right(Consequent.Term(o, t))
          case Said.Equals(o, summands) =>
            summands.collectFirst { case (Some(n), _) if !inputs.contains(n) => n } match
              case Some(n) => Left(s"'$n' in the conclusion is not an input")
              case None =>
                val constant = summands.collect { case (None, c) => c }.sum
                val coefficients = inputs.toVector.map(i => summands.collect { case (Some(`i`), c) => c }.sum)
                Right(
                  if summands.forall(_._1.isEmpty) then Consequent.Constant(o, constant)
                  else Consequent.Linear(o, coefficients, constant))
        concluded.map(c => FuzzyRule(antecedent, c, weight.getOrElse(1.0)))
