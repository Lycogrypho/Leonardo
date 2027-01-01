package it.grypho.scala.leonardo
package numbertheory

import core.*
import matrix._Matrix
import scalar.{Floor, NamedFunction, NumberValued, simplestBetween}


/** The functions of this package at the prompt, each with the word it is written with. */
enum NumberFunction(val word: String) extends Keyworded:
  def keyword: String = word

  /** Whether the function is called with `n` arguments.
   *  @param n how many
   *  @return two or more for `gcd` and `lcm`, two for the functions of a pair, else one */
  def takes(n: Int): Boolean = this match
    case Gcd | Lcm                            => n >= 2
    case ModInv | Crt | Stirling1 | Stirling2 => n == 2
    case _                                    => n == 1

  /** `gcd(a, b, …)`. */
  case Gcd        extends NumberFunction("gcd")
  /** `lcm(a, b, …)`. */
  case Lcm        extends NumberFunction("lcm")
  /** `modinv(a, m)`. */
  case ModInv     extends NumberFunction("modinv")
  /** `crt(remainders, moduli)`, two rows. */
  case Crt        extends NumberFunction("crt")
  /** `isprime(n)`. */
  case IsPrime    extends NumberFunction("isprime")
  /** `factorint(n)`: rows `[prime, exponent]`. */
  case FactorInt  extends NumberFunction("factorint")
  /** `totient(n)`. */
  case Totient    extends NumberFunction("totient")
  /** `primepi(x)`. */
  case PrimePi    extends NumberFunction("primepi")
  /** `cfrac(x)`: the partial quotients, as a row. */
  case CFrac      extends NumberFunction("cfrac")
  /** `farey(n)`: the sequence, as a row. */
  case Farey      extends NumberFunction("farey")
  /** `bernoulli(n)`. */
  case Bernoulli  extends NumberFunction("bernoulli")
  /** `stirling1(n, k)`, signed. */
  case Stirling1  extends NumberFunction("stirling1")
  /** `stirling2(n, k)`. */
  case Stirling2  extends NumberFunction("stirling2")
  /** `bell(n)`. */
  case Bell       extends NumberFunction("bell")
  /** `partitions(n)`. */
  case Partitions extends NumberFunction("partitions")


/** A number-theory function of its arguments.
 *
 *  Exact arguments give an exact answer and a whole `Double` a `Double` one, the tier rule of every sequence
 *  here.  An argument that is not yet a number leaves the call as written, and so does one the function
 *  refuses, where [[declineReason]] says why.
 *
 *  @param f    the function
 *  @param args its arguments, as many as `f.takes` allows
 */
case class _NumberTheory(f: NumberFunction, args: List[_Expression]) extends _Expression with NamedFunction with NumberValued:
  override def name: String = f.word
  override def children: List[_Expression] = args
  override def rebuild(c: List[_Expression]): _Expression = _NumberTheory(f, c)

  private[leonardo] override def isNumberValued: Boolean = f match
    case NumberFunction.IsPrime | NumberFunction.FactorInt | NumberFunction.CFrac | NumberFunction.Farey => false
    case _                                                                                               => true

  /** The arguments' values.  `primepi` counts up to any real number, so it reads the whole part, which is exact where
   *  the number itself is `10*pi` or a surd. */
  private def operands(env: Environment): List[Either[_Expression, _Value]] =
    def value(e: _Expression) = e.eval(env).map(_Based.unwrapExact)
    if f == NumberFunction.PrimePi then args.map(a => Floor(a).eval(env).fold(_ => value(a), Right(_)))
    else args.map(value)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val values = operands(env)
    if values.forall(ready) then computed(values, env).getOrElse(Left(this))
    else Left(rebuild(values.map(_.toExpression)))

  /** Why the call stays unevaluated, or `None` when it answers or waits for a free name.
   *  @param env the bindings and budgets
   *  @return the reason in prose */
  def declineReason(env: Environment): Option[String] =
    val values = operands(env)
    if values.forall(ready) then computed(values, env).left.toOption.map(_.reason)
    else Option.when(values.forall(_.toExpression.freeVars.isEmpty))("the arguments must be numbers")

  /** Whether an argument is a number, or for `crt` a row or column of them. */
  private def ready(v: Either[_Expression, _Value]): Boolean = v match
    case Right(_Number(_))      => f != NumberFunction.Crt
    case Right(_: _MatrixValue) => f == NumberFunction.Crt
    case Left(m: _MatrixShaped) => f == NumberFunction.Crt && m.children.forall { case _Number(_) => true; case _ => false }
    case _                      => false

  private type Answer = Either[NumberTheoryFailure, Either[_Expression, _Value]]

  private def computed(values: List[Either[_Expression, _Value]], env: Environment): Answer =
    val cells = values.map {
      case Left(m)                => m.children.toVector
      case Right(m: _MatrixValue) => m.toVector.map(_Number(_))
      case Right(v)               => Vector(v)
    }
    val exact = cells.flatten.forall { case _: _Rational => true; case _ => false }

    def number(n: BigInt, d: BigInt = BigInt(1)): _Value =
      val q = if d == BigInt(1) then _Rational(n) else _Rational(n).divide(_Rational(d)).getOrElse(_Rational(n))
      if exact then q else _Number(q.toDouble)
    /** A scalar answer, refused when it overflows a `Double`. */
    def scalar(n: BigInt, d: BigInt = BigInt(1)): Answer = number(n, d) match
      case _Number(x) if !exact && !x.isFinite =>
        Left(NumberTheoryFailure.InvalidInput("the answer is past the range of a Double: exact on gives it"))
      case v => Right(Right(v))
    def grid(rows: Int, cols: Int, cellsOf: Vector[_Value]): Answer = Right(_Matrix(rows, cols, cellsOf).eval(env))

    def wholes: Either[NumberTheoryFailure, Vector[BigInt]] = all(cells.flatten.toVector.map(whole))
    def one(k: (BigInt, Environment) => Either[NumberTheoryFailure, BigInt]): Answer =
      wholes.flatMap(ns => k(ns(0), env)).flatMap(scalar(_))
    def two(k: (BigInt, BigInt, Environment) => Either[NumberTheoryFailure, BigInt]): Answer =
      wholes.flatMap(ns => k(ns(0), ns(1), env)).flatMap(scalar(_))

    f match
      case NumberFunction.Gcd     => wholes.flatMap(greatestCommonDivisor(_, env)).flatMap(scalar(_))
      case NumberFunction.Lcm     => wholes.flatMap(leastCommonMultiple(_, env)).flatMap(scalar(_))
      case NumberFunction.ModInv  => two(modularInverse)
      case NumberFunction.Crt     =>
        for
          rs <- all(cells(0).map(whole))
          ms <- all(cells(1).map(whole))
          x  <- chineseRemainder(rs, ms, env)
          v  <- scalar(x)
        yield v
      case NumberFunction.IsPrime => wholes.flatMap(ns => isPrime(ns(0), env)).map(b => Right(_Bool(b)))
      case NumberFunction.FactorInt =>
        for
          ns <- wholes
          fs <- factorise(ns(0), env)
          v  <- grid(fs.size, 2, fs.flatMap((p, k) => Vector(number(p), number(BigInt(k)))))
        yield v
      case NumberFunction.Totient => one(eulerTotient)
      case NumberFunction.PrimePi => floorOf(cells(0)(0)).flatMap(primeCount(_, env)).flatMap(scalar(_))
      case NumberFunction.CFrac =>
        for
          q  <- fraction(cells(0)(0))
          qs <- continuedFraction(q, env)
          _  <- if exact || qs.forall(_.abs <= MaxWholeDouble) then Right(()) else unsure
          v  <- grid(1, qs.size, qs.map(number(_)))
        yield v
      case NumberFunction.Farey =>
        for
          ns <- wholes
          fs <- fareySequence(ns(0), env)
          v  <- grid(1, fs.size, fs.map(number(_, _)))
        yield v
      case NumberFunction.Bernoulli  => wholes.flatMap(ns => bernoulliNumber(ns(0), env)).flatMap(scalar(_, _))
      case NumberFunction.Stirling1  => two(stirlingFirst)
      case NumberFunction.Stirling2  => two(stirlingSecond)
      case NumberFunction.Bell       => one(bellNumber)
      case NumberFunction.Partitions => one(partitionCount)

private def all[A](es: Vector[Either[NumberTheoryFailure, A]]): Either[NumberTheoryFailure, Vector[A]] =
  es.foldLeft[Either[NumberTheoryFailure, Vector[A]]](Right(Vector.empty))((acc, e) => acc.flatMap(as => e.map(as :+ _)))

/** Past `2^53` neighbouring whole numbers share a `Double`. */
private def sure(d: Double): Either[NumberTheoryFailure, BigInt] =
  val n = BigDecimal(math.floor(d)).toBigInt
  if n.abs > MaxWholeDouble then unsure else Right(n)

private def unsure: Left[NumberTheoryFailure, Nothing] =
  invalid("a decimal past 2^53 does not say which whole number is meant: use exact on")

/** A number read as the whole number it must be. */
private def whole(e: _Expression): Either[NumberTheoryFailure, BigInt] = e match
  case r: _Rational                     => r.toBigIntExact.fold(invalid(s"$r is not a whole number"))(Right(_))
  case v: _Value if _Surd.isExact(v)    => invalid(s"$v is not a whole number")
  case _Number(d) if Whole.isWhole(d)   => sure(d)
  case other                            => invalid(s"$other is not a whole number")

/** The whole part of a real number, for a count up to it. */
private def floorOf(e: _Expression): Either[NumberTheoryFailure, BigInt] = e match
  case r: _Rational              => Right((r.num - r.num.mod(r.den)) / r.den)
  case _Number(d) if d.isFinite => sure(d)
  case other                     => invalid(s"$other is not a finite number")

/** A number as the fraction it stands for: itself when exact, else the simplest one within 4 units in the
 *  last place, the reading `rationalize` gives a decimal. */
private def fraction(e: _Expression): Either[NumberTheoryFailure, _Rational] = e match
  case r: _Rational                  => Right(r)
  case v: _Value if _Surd.isExact(v) => invalid(s"$v is irrational, so its continued fraction does not end")
  case _Number(d) if d.isFinite      =>
    val ends = for
      lo <- _Rational.fromDouble(d - 4 * math.ulp(d))
      hi <- _Rational.fromDouble(d + 4 * math.ulp(d))
      (n, k) = simplestBetween(lo.num, lo.den, hi.num, hi.den)
      q  <- _Rational(n).divide(_Rational(k))
    yield q
    ends.fold(invalid(s"$e has no fraction"))(Right(_))
  case other                         => invalid(s"$other is not a finite number")
