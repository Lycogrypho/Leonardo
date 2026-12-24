package it.grypho.scala.leonardo
package probability

import core.*
import scalar.{Sum, Product, Ratio, Power, dependsOn}


/** Builds a distribution from parameter *expressions*: `normal(mu, sigma)` and friends.
 *
 *  The node/value split `_Matrix` has with `_MatrixValue`: this is the symbolic form, whose
 *  `eval` folds to a [[_Distribution]] once every parameter reduces to a number.  It keeps
 *  `normal(m, s)` meaningful while `m` and `s` are still free variables.
 *
 *  @param kind the family
 *  @param args the parameter expressions, in the family's declared order
 */
case class _DistributionOf(kind: DistKind, args: List[_Expression]) extends _Expression:
  override def toString: String = s"${DistKind.keyword(kind)}(${args.mkString(", ")})"
  override def children: List[_Expression] = args
  override def rebuild(c: List[_Expression]): _Expression = _DistributionOf(kind, c)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val reduced = args.map(_.eval(env))
    val exact   = reduced.collect { case Right(r: _Rational) => r }
    val numbers = reduced.flatMap(realReading)   // a constant under `exact on` read as `exact off` does (F_0408)
    // Every parameter an exact rational, in a family with exact kernels: the exact value (F_0534).
    if exact.size == args.size && _ExactDistribution.hasExactKernel(kind) then
      _ExactDistribution.of(kind, exact.toVector).toRight(_DistributionOf(kind, reduced.map(_.toExpression)))
    else if numbers.size != args.size then Left(_DistributionOf(kind, reduced.map(_.toExpression)))
    else _Distribution.of(kind, numbers.toVector) match
      case Some(d) => Right(d)
      case None    => Left(_DistributionOf(kind, reduced.map(_.toExpression)))   // invalid parameters


/** What a [[_DistributionQuery]] asks of a distribution. */
enum Query extends Keyworded:
  /** The grammar keyword (F_0148); the table is the companion's. */
  def keyword: String = Query.keyword(this)
  /** `pdf(d, x)` — density or mass at a point. */
  case Pdf
  /** `cdf(d, x)` — `P(X ≤ x)`. */
  case Cdf
  /** `prob(d, lo, hi)` — `P(lo ≤ X ≤ hi)`. */
  case Prob
  /** `prob(pred)` — the probability that a predicate over a random variable holds. */
  case ProbOf
  /** `quantile(d, p)` — the inverse cdf. */
  case Quantile

object Query:
  /** The grammar keyword for a query.
   *
   *  `ProbOf` shares `prob`: it is the same function seen through a predicate rather than an
   *  interval, and it has to print that way to round-trip.
   */
  def keyword(q: Query): String = q match
    case ProbOf => "prob"
    case other  => other.toString.toLowerCase


/** A numeric question about a distribution: `pdf`, `cdf`, `prob` or `quantile`.
 *
 *  One node for all four rather than four nodes, for the same reason [[DistKind]] is one
 *  enum: they differ only in which kernel they call.
 *
 *  **Why `prob(d, lo, hi)` and not `P(X < 2)`.**  The grammar has no comparison operators —
 *  only `=` and `==`, which build equations — so a predicate like `X < 2` cannot be
 *  expressed.  Adding `<` and `>` would be a change to the expression language, not to this
 *  domain.  An interval is the honest shape available today.
 *
 *  @param query the question
 *  @param dist  the distribution expression
 *  @param args  the query's own arguments (one for `pdf`/`cdf`/`quantile`, two for `prob`)
 */
case class _DistributionQuery(query: Query, dist: _Expression, args: List[_Expression])
    extends _Expression:
  override def toString: String =
    s"${Query.keyword(query)}(${(dist :: args).mkString(", ")})"
  override def children: List[_Expression] = dist :: args
  override def rebuild(c: List[_Expression]): _Expression =
    _DistributionQuery(query, c.head, c.tail)

  override def eval(env: Environment): Either[_Expression, _Value] =
    if query == Query.ProbOf then evalPredicate(env) else evalNumeric(env)

  /** `prob(pred)` — the predicate form.
   *
   *  Its single `dist` slot holds the *predicate*, not a distribution, so it takes none of
   *  the numeric-argument path below.  An unrecognised predicate stays symbolic: the bad
   *  failure mode here is not an error but silently answering a different question.
   */
  private def evalPredicate(env: Environment): Either[_Expression, _Value] =
    exactProbabilityOfPredicate(dist, env).getOrElse(   // F_0534: an exact random variable first
      probabilityOfPredicate(dist, env)
        .map(p => Right(_Number(p)))
        .getOrElse(Left(this)))

  /** `pdf` / `cdf` / `prob(d, lo, hi)` / `quantile` — the numeric-argument forms. */
  private def evalNumeric(env: Environment): Either[_Expression, _Value] =
    val rd = dist.eval(env)
    val ra = args.map(_.eval(env))
    val xs = ra.flatMap(realReading)   // F_0408
    val exactAnswer = rd match
      case Right(d: _ExactDistribution) => exactQuery(d, ra, env)
      case _                            => None
    // Without an exact answer an exact distribution answers through its Double view, as before F_0534.
    val numeric = rd.map(v => _ExactDistribution.doubleView(v).getOrElse(v))
    exactAnswer.getOrElse {
      (numeric, xs.size == args.size) match
        case (Right(d: _Distribution), true) =>
          val result = (query, xs) match
            case (Query.Pdf, List(x))          => d.pdf(x)
            case (Query.Cdf, List(x))          => d.cdf(x)
            case (Query.Prob, List(lo, hi))    => d.probability(lo, hi)
            case (Query.Quantile, List(p))     => quantileOf(d, p)
            case _                             => None      // wrong arity: stays symbolic
          result.map(v => Right(_Number(v)))
                .getOrElse(Left(_DistributionQuery(query, rd.toExpression, ra.map(_.toExpression))))
        case _ => Left(_DistributionQuery(query, rd.toExpression, ra.map(_.toExpression)))
    }

  /** The exact answer of a query on an exact distribution (F_0534): every argument an exact rational, or an
   *  infinite end of `prob`'s interval.  The closed form is evaluated here, so the poisson's and the exponential's
   *  `exp` is read as the same expression typed at the prompt would be.
   *  @return the answer, or `None` when the query has no exact form here */
  private def exactQuery(d: _ExactDistribution, ra: List[Either[_Expression, _Value]],
                         env: Environment): Option[Either[_Expression, _Value]] =
    // An end of the interval: an exact rational, or the infinity on its own side (`None`); the other infinity
    // is left to the Double view.
    def end(r: Either[_Expression, _Value], lower: Boolean): Option[Option[_Rational]] = r match
      case Right(x: _Rational) => Some(Some(x))
      case Right(_Number(x)) if x == (if lower then Double.NegativeInfinity else Double.PositiveInfinity) => Some(None)
      case _                   => None
    val point = ra.collect { case Right(x: _Rational) => x }
    val form = (query, ra) match
      case (Query.Pdf, List(_)) if point.size == 1      => d.pdf(point.head, env)
      case (Query.Cdf, List(_)) if point.size == 1      => d.cdf(point.head, env)
      case (Query.Quantile, List(_)) if point.size == 1 => d.quantile(point.head, env)
      case (Query.Prob, List(lo, hi)) =>
        for l <- end(lo, lower = true); h <- end(hi, lower = false); f <- d.probability(l, h, env) yield f
      case _ => None
    form.map(_.eval(env))


/** The expectation `expect(e, X)`, or `expect(d)` for a distribution's own mean.
 *
 *  **Why not `E[·]`.**  Square brackets are the matrix literal, so `E[X]` would parse as `E`
 *  times a one-element matrix.  `expect` is unambiguous and needs no grammar change.
 *
 *  The one-argument form is the mean of a distribution; the two-argument form is `E[e]`
 *  where `x` names the random variable inside `e`, and is where the linearity rules live.
 *
 *  @param e the expression whose expectation is wanted, or the distribution itself
 *  @param x the random variable, or `None` for the one-argument form
 */
case class _Expectation(e: _Expression, x: Option[_Variable]) extends _Expression:
  override def toString: String =
    x match
      case Some(v) => s"expect($e, $v)"
      case None    => s"expect($e)"
  // The random variable is a BINDER: it names the thing being averaged over, so `substitute`
  // must not rewrite it -- the same convention `_Derivative` and `_Integral` follow.
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = _Expectation(c.head, x)

  override def eval(env: Environment): Either[_Expression, _Value] =
    Moments.expectation(e, x, env) match
      case Some(r) => r
      case None    => Left(this)


/** The variance `variance(e, X)`, or `variance(d)` for a distribution's own variance.
 *
 *  @param e the expression whose variance is wanted, or the distribution itself
 *  @param x the random variable, or `None` for the one-argument form
 */
case class _Variance(e: _Expression, x: Option[_Variable]) extends _Expression:
  override def toString: String =
    x match
      case Some(v) => s"variance($e, $v)"
      case None    => s"variance($e)"
  override def children: List[_Expression] = List(e)
  override def rebuild(c: List[_Expression]): _Expression = _Variance(c.head, x)

  override def eval(env: Environment): Either[_Expression, _Value] =
    Moments.variance(e, x, env) match
      case Some(r) => r
      case None    => Left(this)


/** Numerically inverts a cdf by bisection.
 *
 *  Brackets outward from the mean before bisecting, so it needs no per-family quantile
 *  formula and works for any distribution whose cdf is monotone — which is all of them.
 *
 *  @param d the distribution
 *  @param p the probability, in `(0, 1)`
 *  @return the smallest `x` with `cdf(x) ≥ p`, or `None` outside `(0, 1)`
 *
 *  Package-visible since F_0067: `draw` samples by inverting the cdf through this same function,
 *  so `quantile` and `draw` cannot disagree about where a probability falls.
 */
private[probability] def quantileOf(d: _Distribution, p: Double): Option[Double] =
  if p.isNaN || p <= 0.0 || p >= 1.0 then None
  else
    val centre = d.mean.getOrElse(0.0)
    val spread = d.variance.map(v => math.sqrt(v)).filter(_ > 0.0).getOrElse(1.0)
    // Expand the bracket until it straddles p; 60 doublings covers any reachable tail.  The step
    // really doubles every time (`scalb`): it stopped growing at 2^20, so the bracket reached only
    // ±4e7 spreads and `quantile(studentt(1), 1e-9)` stayed unevaluated (F_0195).
    var lo   = centre - spread
    var hi   = centre + spread
    var i    = 0
    while i < 60 && d.cdf(lo).exists(_ > p) do { lo -= spread * math.scalb(1.0, i); i += 1 }
    i = 0
    while i < 60 && d.cdf(hi).exists(_ < p) do { hi += spread * math.scalb(1.0, i); i += 1 }
    if !d.cdf(lo).exists(_ <= p) || !d.cdf(hi).exists(_ >= p) then None
    else
      var a = lo
      var b = hi
      var k = 0
      // To the resolution of a Double, at any scale (F_0125): the stop at 1e-14·max(1, |a|) was
      // absolute below unit scale, and quantile(normal(0, 1e-12), 0.975) came out 0.1 % off.
      // A midpoint that cannot split the bracket any more is the end; 200 halvings bound it.
      var m = 0.5 * (a + b)
      while k < 200 && m > a && m < b do
        if d.cdf(m).exists(_ < p) then a = m else b = m
        m = 0.5 * (a + b)
        k += 1
      Some(if d.isDiscrete then math.ceil(b - 1e-9) else 0.5 * (a + b))
