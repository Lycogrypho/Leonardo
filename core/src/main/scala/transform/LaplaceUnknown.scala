package it.grypho.scala.leonardo
package transform

import core.*
import scalar.*


/** `laplace(model, y, t, s[, initial])`: the Laplace transform of a linear, constant-coefficient differential
 *  equation in named unknown functions of `t` (F_0494, Leonardo_Training/L_0137, the owner's option 1).
 *
 *  Inside `model`, and only there, `y'` and `y''` are the derivatives of the unknown `y` (the parser reads the
 *  primes in that argument alone).  The answer is the model with `L{y⁽ᵏ⁾} = sᵏ·Y − Σ s^(k−1−j)·y⁽ʲ⁾(0)` for each
 *  unknown and [[laplaceOf]] for the rest: an equation in `Y` (the name with its first letter capitalised) that
 *  `solve` reads.  The initial values are the symbols `y0`, `dy0`, `d2y0`, … unless `initial` gives them: a value
 *  gives every one (`0` for a transfer function), a row `[[y(0), y'(0), …]]` the one unknown's.
 *
 *  It stays unevaluated, with [[declineReason]] saying why, when the model is not linear with constant
 *  coefficients in the unknowns, when a new name is already taken, or when a term has no transform.
 *
 *  @param e        the model: an equation or an expression
 *  @param unknowns the unknown functions, at least one
 *  @param t        the time variable (binder -- excluded from `children`)
 *  @param s        the complex frequency variable (free in the result)
 *  @param initial  the initial values, a value or a row, optional
 */
case class _LaplaceUnknown(e: _Expression, unknowns: List[_Variable], t: _Variable, s: _Variable,
                           initial: Option[_Expression]) extends _Functional with _Rewrites with _AnswersIn:
  override def answerVariable: _Variable = s
  override def toString: String =
    val us = unknowns match
      case List(u) => u.toString
      case many    => many.mkString("[[", ", ", "]]")
    s"laplace($e, $us, $t, $s${initial.fold("")(i => s", $i")})"
  override def children: List[_Expression] = e :: initial.toList
  override def rebuild(c: List[_Expression]): _Expression = _LaplaceUnknown(c.head, unknowns, t, s, c.tail.headOption)
  override def eval(env: Environment): Either[_Expression, _Value] =
    laplaceOfModel(composed(env), env) match
      case Right(r) => r.eval(env)
      case Left(_)  => Left(this)

  /** Why this call stays unevaluated, or `None` when it answers.
   *  @param env the evaluation environment, whose bound parameters are read
   *  @return the reason, or `None` */
  def declineReason(env: Environment): Option[String] = laplaceOfModel(composed(env), env).left.toOption

  /** This call with the transforms inside its model replaced by what they answer (F_0548). */
  private def composed(env: Environment): _LaplaceUnknown = copy(e = composedOperand(e, t, env))


/** The name a primed name derives, and how many primes it carries: `y''` is `("y", 2)`. */
private def primedParts(name: String): (String, Int) =
  val base = name.reverse.dropWhile(_ == '\'').reverse
  (base, name.length - base.length)

/** The transform's name for an unknown: its first letter capitalised, `Theta` for `theta`. */
private def transformedName(u: String): String = u.head.toUpper.toString + u.tail

/** The symbol of `u`'s `j`-th derivative at `0`: `y0`, `dy0`, `d2y0`, … */
private def initialName(u: String, j: Int): String = j match
  case 0 => s"${u}0"
  case 1 => s"d${u}0"
  case _ => s"d$j${u}0"

/** The transformed model, or why there is none. */
private def laplaceOfModel(n: _LaplaceUnknown, env: Environment): Either[String, _Expression] =
  val names   = n.unknowns.map(_.variable)
  val (t, s)  = (n.t.variable, n.s.variable)
  val free    = n.e.freeVars
  val derived = free.filter(_.contains('\''))
  val parts   = derived.map(d => d -> primedParts(d)).toMap
  val deepest = parts.values.groupMapReduce(_._1)(_._2)(math.max)
  for
    _ <- Either.cond(names.distinct.size == names.size, (), "an unknown is named twice")
    _ <- names.find(u => u == t || u == s).toLeft(()).left.map(u => s"$u names the unknown and a variable of the transform")
    _ <- names.find(u => transformedName(u) == u).toLeft(()).left
           .map(u => s"$u starts with a capital, so its transform could not be told from it: name it in lower case")
    _ <- derived.find(d => !names.contains(parts(d)._1)).toLeft(()).left
           .map(d => s"$d is the derivative of ${parts(d)._1}, which is not a named unknown")
    _ <- Either.cond(t != s, (), "the time and the transform variable must differ")
    _ <- Either.cond(!free.contains(s), (), s"$s is the transform's variable, so the model cannot use it")
    orders = names.map(u => u -> deepest.getOrElse(u, 0)).toMap
    taken  = (free -- derived -- names) + t + s
    capitals = names.map(transformedName)
    _ <- capitals.find(c => taken.contains(c) || names.contains(c)).toLeft(()).left
           .map(c => s"$c is already a name in the model, and it would name a transform")
    _ <- capitals.find(c => env.get(c).isDefined).toLeft(()).left
           .map(c => s"$c is bound in the session, and it would name a transform")
    icNames = names.flatMap(u => (0 until orders(u)).map(j => (u, j) -> initialName(u, j))).toMap
    // F_0529: an unknown's own name too, `[[y, dy0]]` with `y''`
    _ <- icNames.values.find(c => taken.contains(c) || names.contains(c)).toLeft(()).left
           .map(c => s"$c is already a name in the model, and it would name an initial value")
    initials <- initialValues(n, names, orders, icNames, env)
    keep     = names.toSet ++ derived + t + s
    model    = bindParameters(n.e, keep, env)
    lit      = (k: Int) => _Rational.literalLike(k, model, env)
    answer <- transformedModel(model, names, orders, initials, n.t, n.s, lit)
  yield answer

/** The transform of the model: an equation's sides one by one (`_ElementWise`, so `transform` needs no import of
 *  `equation`), else the expression itself. */
private def transformedModel(model: _Expression, names: List[String], orders: Map[String, Int],
                             initials: Map[(String, Int), _Expression], t: _Variable, s: _Variable,
                             lit: Int => _Value): Either[String, _Expression] = model match
  case w: _ElementWise =>
    w.children.foldRight[Either[String, List[_Expression]]](Right(Nil)) { (c, acc) =>
      for tail <- acc; head <- transformedModel(c, names, orders, initials, t, s, lit) yield head :: tail
    }.map(w.rebuild)
  case other => transformedSide(other, names, orders, initials, t, s, lit)

/** `f` with the session's bound values read for every free name but `keep`. */
private def bindParameters(f: _Expression, keep: Set[String], env: Environment): _Expression =
  val values = (f.freeVars -- keep).flatMap(n => env.get(n).map(v => n -> (v: _Expression))).toMap
  if values.isEmpty then f else substitute(f, values)

/** Each initial value's expression: the symbols, or what `initial` gives. */
private def initialValues(n: _LaplaceUnknown, names: List[String], orders: Map[String, Int],
                          icNames: Map[(String, Int), String],
                          env: Environment): Either[String, Map[(String, Int), _Expression]] =
  val symbols = icNames.map((k, v) => k -> (_Variable(v): _Expression))
  n.initial.map(_.eval(env).toExpression) match
    case None => Right(symbols)
    case Some(row) =>
      rowCells(row) match
        case None => Right(symbols.map((k, _) => k -> row))
        case Some(cells) => names match
          case List(u) if cells.size == orders(u) => Right(cells.zipWithIndex.map((c, j) => (u, j) -> c).toMap)
          case List(u) =>
            Left(s"$u's highest derivative is of order ${orders(u)}, so the row must give ${orders(u)} initial " +
                 s"values, not ${cells.size}")
          case _ => Left("a row of initial values is for one unknown; with several, give one value for all")

/** The cells of a one-row matrix, or `None` for anything else. */
private def rowCells(e: _Expression): Option[Vector[_Expression]] = e match
  case m: matrix._Matrix if m.rows == 1 => Some(m.elems)
  case m: _MatrixValue if m.rows == 1   => Some(m.toVector.map(d => _Number(d): _Expression))
  case _                                 => None

/** The transform of one side, or why there is none. */
private def transformedSide(side: _Expression, names: List[String], orders: Map[String, Int],
                            initials: Map[(String, Int), _Expression], t: _Variable, s: _Variable,
                            lit: Int => _Value): Either[String, _Expression] =
  val exact       = lit(0).isInstanceOf[_Rational]
  val unknowns    = names.flatMap(u => (0 to orders(u)).map(k => (u + "'" * k, (u, k))))
  val unknownVars = unknowns.map(_._1)
  val partsOf     = unknowns.toMap
  val present     = unknownVars.filter(side.freeVars.contains)
  val coefficients = present.map(w => w -> simplifyFullyInTier(derive(side, _Variable(w)), exact))
  val forbidden    = unknownVars.toSet + t.variable
  lazy val staircase = staircaseOver(side, present.toSet)
  coefficients.find((_, c) => c.freeVars.exists(forbidden.contains)) match
    case Some((w, c)) =>
      val on = unknownVars.filter(c.freeVars.contains) ++ Option.when(c.freeVars.contains(t.variable))(t.variable)
      Left(s"the model is not linear with constant coefficients: the coefficient of $w, $c, depends on " +
           on.mkString(", "))
    case None if staircase.isDefined =>
      val f = staircase.get
      Left(s"the model is not linear: $f is a staircase in ${present.filter(f.freeVars.contains).mkString(", ")}, " +
           "flat between its jumps, not a multiple of it")
    case None =>
      val rest      = simplifyFullyInTier(substitute(side, present.map(_ -> (lit(0): _Expression)).toMap), exact)
      val restImage = if isZeroLiteral(rest) then lit(0) else laplaceOf(rest, t, s)
      if containsLaplace(restImage) then Left(s"$rest has no Laplace transform the rule table knows")
      else
        val images = coefficients.map { (w, c) =>
          val (u, k) = partsOf(w)
          Product(c, derivativeImage(u, k, initials, s, lit)): _Expression
        }
        Right(simplifyFullyInTier((images :+ restImage).reduceLeft(Sum.apply), exact))

/** The first staircase (`floor`, `ceil`, `round`, `roundBy`, `roundTo`, `mod`) over one of `names` in `e`, if any
 *  (F_0522).  `derive` reads a staircase as flat between its jumps, so linearity by derivatives alone took
 *  `floor(y)` for `0·y` and `mod(y, 1)` for `y`. */
private def staircaseOver(e: _Expression, names: Set[String]): Option[_Expression] = e match
  case f @ (_: Floor | _: Ceil | _: Round | _: RoundBy | _: RoundTo | _: Mod) if f.freeVars.exists(names.contains) =>
    Some(f)
  case other => other.children.iterator.map(staircaseOver(_, names)).collectFirst { case Some(f) => f }

/** `L{u⁽ᵏ⁾} = sᵏ·U − Σ s^(k−1−j)·u⁽ʲ⁾(0)`. */
private def derivativeImage(u: String, k: Int, initials: Map[(String, Int), _Expression], s: _Variable,
                            lit: Int => _Value): _Expression =
  def sPow(j: Int): _Expression = j match
    case 0 => lit(1)
    case 1 => s
    case _ => Power(s, lit(j))
  val head: _Expression = Product(sPow(k), _Variable(transformedName(u)))
  (0 until k).foldLeft(head)((acc, j) => Sum(acc, Product(lit(-1), Product(sPow(k - 1 - j), initials((u, j))))))
