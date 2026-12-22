package it.grypho.scala.leonardo
package control

import core.*
import scalar.*
import spire.math.Rational as Q


/** The Routh array in the textbook form (F_0490): a free gain kept as a symbol, a row of zeros replaced by the
 *  derivative of the auxiliary polynomial, and a zero first entry replaced by `eps`, each case named in a note.
 *
 *  **Every entry is a rational function of at most one parameter over the rationals**, kept in lowest terms by
 *  [[qLowestTerms]], so `(2K − 1)/K` stays that and a zero is exactly zero.  A `Double` plant enters by its
 *  coefficients' exact binary values and leaves as `Double`s: the arithmetic in between is exact, so it is the
 *  table of the numbers given, never one bent by rounding.  An entry of such a plant is nevertheless **zero where
 *  [[routhTable]] reads it so**, at `RationalEps` of the terms that formed it (F_0521): `0.1` is not one tenth in
 *  binary, and the residue of `0.3 − 0.03/0.1` would otherwise hide the zero row of `(s² + 0.3)(s + 0.1)`.
 *  [[_Routh]] takes this route only where the present tables cannot answer, so a regular table keeps the answer
 *  it always had.
 *
 *  @param rows      the rows from the highest power down, each entry `(numerator, denominator)` in the parameter
 *  @param parameter the parameter the entries are functions of: the plant's free gain, or the `eps` this table
 *                   introduced
 *  @param exact     whether the plant was exact, which decides the tier of the cells
 *  @param notes     one note per special case met, naming the row
 */
private[control] final case class RouthArray(rows: Vector[Vector[(QPoly, QPoly)]], parameter: Option[_Variable],
                                             exact: Boolean, notes: Vector[String]):

  /** The table as a matrix of expressions, each row padded with zeros to the width of the first.
   *  @return the cells, row by row */
  def cells: Vector[Vector[_Expression]] =
    val width = rows.map(_.size).max
    rows.map(r => r.padTo(width, routhConst(Q.zero)).map(routhCellExpr(_, parameter, exact)))


private type RouthCell = (QPoly, QPoly)

/** The cap on an entry's degree in the parameter: the exact tier's own ([[MaxRationalDegree]]). */
private def routhCapped(c: RouthCell): Boolean = c._1.size <= MaxRationalDegree + 1 && c._2.size <= MaxRationalDegree + 1

private def routhTrim(p: QPoly): QPoly = p.take(p.lastIndexWhere(c => !c.isZero) + 1)

private def routhPolyAdd(a: QPoly, b: QPoly): QPoly =
  routhTrim(Vector.tabulate(math.max(a.size, b.size))(k => a.lift(k).getOrElse(Q.zero) + b.lift(k).getOrElse(Q.zero)))

/** An entry in lowest terms; the zero entry is `0/1`. */
private def routhCell(n: QPoly, d: QPoly): RouthCell =
  val (nn, dd) = (routhTrim(n), routhTrim(d))
  if nn.isEmpty then (Vector.empty, Vector(Q.one)) else qLowestTerms(nn, dd)

private def routhConst(q: Q): RouthCell = routhCell(Vector(q), Vector(Q.one))
private def routhIsZero(c: RouthCell): Boolean = routhTrim(c._1).isEmpty
private def routhMul(a: RouthCell, b: RouthCell): RouthCell = routhCell(qTimesPoly(a._1, b._1), qTimesPoly(a._2, b._2))
private def routhDiv(a: RouthCell, b: RouthCell): RouthCell = routhCell(qTimesPoly(a._1, b._2), qTimesPoly(a._2, b._1))
private def routhSub(a: RouthCell, b: RouthCell): RouthCell =
  routhCell(routhPolyAdd(qTimesPoly(a._1, b._2), qTimesPoly(b._1, a._2).map(-_)), qTimesPoly(a._2, b._2))

/** An entry as an expression in the parameter, its literals in the plant's tier. */
private def routhCellExpr(c: RouthCell, p: Option[_Variable], exact: Boolean): _Expression =
  def lit(q: Q): _Expression = if exact then exactQ(q) else _Number(spireToDouble(q))
  def poly(cs: QPoly): _Expression = p match
    case Some(v) if cs.size > 1 => if exact then qPolyToExpr(cs, v) else polyToExpr(cs.map(spireToDouble), v)
    case _                      => lit(cs.headOption.getOrElse(Q.zero))
  val (n, d) = c
  if d.size <= 1 then poly(n.map(_ / d.headOption.getOrElse(Q.one))) else Ratio(poly(n), poly(d))

/** The Routh array of a denominator given highest power first, with the two special cases in the textbook form.
 *
 *  @param desc      the coefficients, highest power first, each an entry in the parameter
 *  @param s         the frequency variable, for the notes
 *  @param parameter the plant's free gain, if it has one
 *  @param epsName   the name a zero first entry is replaced by, fresh in `G`
 *  @param exact     whether the plant was exact
 *  @return the array, or why it cannot be built */
private[control] def routhArrayOf(desc: Vector[RouthCell], s: _Variable, parameter: Option[_Variable],
                                  epsName: String, exact: Boolean): Either[String, RouthArray] =
  val n       = desc.size - 1
  val epsCell: RouthCell = (Vector(Q.zero, Q.one), Vector(Q.one))
  var param   = parameter
  var notes   = Vector.empty[String]
  def power(k: Int) = s"${s.variable}^${n - k}"

  /** Row `k` with its special case repaired, given the rows above it. */
  def repaired(k: Int, r: Vector[RouthCell], above: Vector[Vector[RouthCell]]): Either[String, Vector[RouthCell]] =
    if r.forall(routhIsZero) then
      val p   = n - (k - 1)
      val src = above(k - 1)
      val aux = src.zipWithIndex.collect { case (c, j) if !routhIsZero(c) =>
        val term = routhCellExpr(c, param, exact)
        val e    = p - 2 * j
        val pw   = if e == 0 then None else Some(if e == 1 then s else Power(s, exactWhole(e)))
        pw.fold(term)(x => if c == routhConst(Q.one) then x else Product(term, x))
      }.reduceOption(Sum.apply).getOrElse(routhCellExpr(routhConst(Q.zero), param, exact))
      notes :+= s"row ${power(k)} is all zeros: it is replaced by the derivative of the auxiliary polynomial " +
        s"$aux from row ${power(k - 1)}, whose roots are roots of the denominator too, symmetric about the origin"
      Right(src.zipWithIndex.collect { case (c, j) if p - 2 * j >= 1 => routhMul(c, routhConst(Q(p - 2 * j))) })
    else if routhIsZero(r.head) then
      if param.exists(_.variable != epsName) then
        Left(s"row ${power(k)} begins with 0 in a table with the free parameter ${param.map(_.variable).getOrElse("")}: " +
             "replacing it by eps would need a second symbol")
      else
        param = Some(_Variable(epsName))
        notes :+= s"row ${power(k)} begins with 0: it is replaced by $epsName, a small positive number; " +
          s"read the first column's signs as $epsName -> 0+"
        Right(epsCell +: r.tail)
    else Right(r)

  def next(a: Vector[RouthCell], b: Vector[RouthCell]): Vector[RouthCell] =
    Vector.tabulate(math.max(0, a.size - 1)) { i =>
      val (ai, bi) = (a.lift(i + 1).getOrElse(routhConst(Q.zero)), b.lift(i + 1).getOrElse(routhConst(Q.zero)))
      routhSub(ai, routhDiv(routhMul(a.head, bi), b.head))
    }

  // F_0521: a Double plant's entry is zero where [[routhTable]] reads it so, at RationalEps of the magnitude of the
  // terms that formed it, carried row to row as there; else a binary residue of `0.1*0.3 - 0.03` hid a zero row.
  // Only while every entry is a number: past a gain or an `eps` the cells are functions and stay exact.
  def snapping: Boolean = !exact && param.isEmpty
  def magnitudes(a: Vector[RouthCell], b: Vector[RouthCell], am: Vector[Double], bm: Vector[Double]): Vector[Double] =
    val pivot = math.abs(routhNumber(b.head))
    Vector.tabulate(math.max(0, a.size - 1))(i => am.lift(i + 1).getOrElse(0.0) + am(0) * bm.lift(i + 1).getOrElse(0.0) / pivot)
  def snapped(r: Vector[RouthCell], m: Vector[Double]): Vector[RouthCell] =
    r.zip(m).map((c, mag) => if math.abs(routhNumber(c)) <= RationalEps * mag then routhConst(Q.zero) else c)

  if n < 1 then Right(RouthArray(Vector(desc), parameter, exact, Vector.empty))
  else
    val (evens, odds) = desc.zipWithIndex.partition(_._2 % 2 == 0)
    var mags          = Vector(evens.map(c => math.abs(routhNumber(c._1))))
    val built = (1 to n).foldLeft[Either[String, Vector[Vector[RouthCell]]]](Right(Vector(evens.map(_._1)))) { (acc, k) =>
      acc.flatMap { rows =>
        val raw = if k == 1 then odds.map(_._1) else next(rows(k - 2), rows(k - 1))
        val read =
          if !snapping then raw
          else
            val m = if k == 1 then raw.map(c => math.abs(routhNumber(c))) else magnitudes(rows(k - 2), rows(k - 1), mags(k - 2), mags(k - 1))
            mags :+= m
            snapped(raw, m)
        repaired(k, read, rows).flatMap { r =>
          // A repaired row is a fresh seed: its magnitudes are its own, as routhTable's are.
          if snapping && (r ne read) then mags = mags.updated(k, r.map(c => math.abs(routhNumber(c))))
          if r.forall(routhCapped) then Right(rows :+ r)
          else Left(s"the entries of row ${power(k)} grew past degree $MaxRationalDegree in the parameter")
        }
      }
    }
    built.map(rows => RouthArray(rows, param, exact, notes))

/** A constant entry's value as a `Double`; `0` for an entry in the parameter, which is never snapped. */
private def routhNumber(c: RouthCell): Double =
  if c._1.size <= 1 && c._2.size == 1 then spireToDouble(c._1.headOption.getOrElse(Q.zero) / c._2.head) else 0.0

/** The denominator of `e` as written: the product of every divisor along its products and quotients. */
private def routhDenominator(e: _Expression): _Expression = e match
  case Ratio(a, d)   => Product(routhDenominator(a), d)
  case Product(a, b) => Product(routhDenominator(a), routhDenominator(b))
  case Power(b, k) => k.eval(new Environment()) match
    case Right(_Number(x)) if x < 0 && x.isWhole => Power(b, _Number(-x))
    case _                                     => _Number(1)
  case _ => _Number(1)

/** Whether `e` is a rational function of `s` as [[routhDenominator]] reads it: every factor along its products
 *  and quotients, divisors included, a polynomial in `s`. */
private def routhRationalIn(e: _Expression, s: _Variable): Boolean = e match
  case Ratio(a, d)   => routhRationalIn(a, s) && collect(d, s).isDefined
  case Product(a, b) => routhRationalIn(a, s) && routhRationalIn(b, s)
  case Power(b, k) if routhDenominator(e) != _Number(1) => collect(b, s).isDefined
  case _             => collect(e, s).isDefined

/** A coefficient's value as a rational, and whether it was exact. */
private def routhValue(r: Either[_Expression, _Value]): Option[(Q, Boolean)] = r match
  case Right(q: _Rational) => Some((Q(q.num, q.den), true))
  case Right(_Number(d))   => _Rational.fromDouble(d).map(q => (Q(q.num, q.den), false))
  case _                   => None

/** The textbook array of `G`'s denominator (F_0490), or why it cannot be built: exact coefficients enter
 *  exactly, numeric ones by their binary values, and a plant with one free name keeps it as the parameter.
 *  **A parametric denominator is read as written**: a factor common to it and the numerator is not cancelled, as the
 *  numeric routes cancel it, since that needs a gcd over the rational functions of the parameter (F_0529).
 *  @param g the transfer function, its session bindings already substituted
 *  @param s the frequency variable
 *  @return the array or the reason */
private[control] def routhTextbook(g: _Expression, s: _Variable): Either[String, RouthArray] =
  val names       = g.freeVars - s.variable
  val epsName     = LazyList.from(0).map(i => if i == 0 then "eps" else s"eps$i").find(w => !names.contains(w)).get
  val notRational = s"the argument is not a rational function of ${s.variable} with numeric coefficients"
  qRationalCoeffs(g, s) match
    case Some((num, den)) =>
      routhArrayOf(qLowestTerms(num, den)._2.reverse.map(routhConst), s, None, epsName, exact = true)
    case None => coeffsOf(g, s) match
      case Some((_, den)) =>
        val qs = den.reverse.map(d => routhValue(Right(_Number(d))))
        if qs.exists(_.isEmpty) then Left("a coefficient is not a finite number")
        else routhArrayOf(qs.flatten.map(q => routhConst(q._1)), s, None, epsName, exact = false)
      case None =>
        // Only the denominator's names matter: a gain in the numerator never enters the table.
        val denominator = routhDenominator(g)
        val parameters  = denominator.freeVars - s.variable
        if !routhRationalIn(g, s) then Left(notRational)
        else if parameters.size > 1 then
          Left(s"the table takes one free parameter, and G has ${parameters.toList.sorted.mkString(", ")}")
        else
          val p = parameters.headOption.map(_Variable(_))
          val coefficients = collect(denominator, s).map(_.map(c => p match
            case Some(v) => collect(c, v).map(_.map(x => routhValue(x.eval(new Environment()))))
            case None    => Some(Vector(routhValue(c.eval(new Environment()))))))
          coefficients match
            case Some(cs) if cs.forall(_.exists(_.forall(_.isDefined))) =>
              val polys = cs.map(_.getOrElse(Vector.empty).flatten)
              val exact = polys.forall(_.forall(_._2))
              val desc  = polys.reverse.map(c => routhCell(c.map(_._1), Vector(Q.one)))
              // F_0529: a denominator free of s, `1/K`, is its one-row table, as a numeric one is
              if desc.isEmpty || routhIsZero(desc.head) then Left(notRational)
              else routhArrayOf(desc, s, p, epsName, exact)
            case _ => Left(notRational)
