package it.grypho.scala.leonardo
package ode

import core.*


/** The integration methods of the vector tier, always named by the caller (F_0051).
 *
 *  **Never a hidden default**, the `c2d` / `minimize` rule: two methods give different answers
 *  at the same step, so a silent choice would make two correct-looking results disagree.
 */
enum OdeMethod extends Keyworded:
  /** The slot word (F_0148); the table is the companion's. */
  def keyword: String = OdeMethod.keyword(this)
  /** Explicit Euler: first order, one stage. */
  case Euler
  /** The classic fourth-order Runge–Kutta method. */
  case RK4
  /** Dormand–Prince 5(4), adaptive: the step is chosen to hold a local-error tolerance tied to
   *  the precision, and `h` is the interval between OUTPUT points, not the step. */
  case RK45

object OdeMethod:
  /** The keyword a method is written with. */
  def keyword(m: OdeMethod): String = m match
    case Euler => "euler"
    case RK4   => "rk4"
    case RK45  => "rk45"


/** How a system's state is named (F_0051 Decision A). */
enum OdeState:
  /** One name bound to the whole `n×1` column: the form for `A(t)*y` and `at(y, i, 1)`. */
  case Whole(name: _Variable)
  /** One name per component, bound to its number: `[[x], [v]]`, so a right-hand side reads as
   *  written (`[[v], [-x]]`). */
  case Components(names: Vector[_Variable])

object OdeState:
  /** The state as the grammar writes it: a bare name, or a column of names. */
  def render(s: OdeState): String = s match
    case Whole(v)       => v.variable
    case Components(vs) => vs.map(v => s"[${v.variable}]").mkString("[", ", ", "]")


/** Why the vector tier declined (F_0052 Decision A: a reason at the Scala level, which the REPL
 *  appends as a note).  The node stays symbolic; this explains it. */
enum OdeFailure:
  /** The problem as written is malformed; `detail` says how. */
  case InvalidInput(detail: String)
  /** The right-hand side did not evaluate to numbers at time `t`. */
  case NotEvaluable(t: Double)
  /** The right-hand side is not an `n×1` column matching the state. */
  case ShapeMismatch(rows: Int, cols: Int, n: Int)
  /** The state left the finite numbers at time `t`. */
  case NonFinite(t: Double)
  /** The adaptive step shrank below any representable change of `t` — a stiff problem or a
   *  singularity at time `t`. */
  case StepSizeUnderflow(t: Double)
  /** [[MaxOdeSteps]] were taken without reaching the end. */
  case MaxSteps(limit: Int)
  /** `ode`'s automatic step failed its certificate: `n` and `2n` steps disagree by `difference`. */
  case NotCertified(difference: Double)
  /** The trajectory would have more than [[MaxTrajectoryRows]] rows. */
  case TooManyRows(rows: Long)


/** The most steps one integration may take, fixed or adaptive.  The scalar RK4's own ceiling
 *  too, so the two tiers cannot run away differently.  The **default** of
 *  [[core.Limit.MaxOdeSteps]] (F_0124): every tier reads its environment's value. */
val MaxOdeSteps: Int = Limit.MaxOdeSteps.default.toInt

/** The most rows `odeSolve` materialises.  The `Session.MaxSampleCount` rule: the trajectory is
 *  built in full before it is returned, so an uncapped `h` is an out-of-memory error rather
 *  than a refusal.  **Measured** (F_0051, JVM): 99,991 rows of a two-state RK4 trajectory take
 *  0.38 s, and one row past the cap is refused before any work.  The **default** of
 *  [[core.Limit.MaxTrajectoryRows]] (F_0124). */
val MaxTrajectoryRows: Int = Limit.MaxTrajectoryRows.default.toInt


/** One integration problem: `y' = rhs(t, y)` with the state named by `state`. */
private[ode] final class VectorProblem(rhs: _Expression, state: OdeState, indepVar: _Variable,
                                       env: Environment):
  /** The right-hand side's cells compiled once (F_0511), when the state is named by component and the
   *  side is written as a column of that size, or as one expression for a single state.  A state named
   *  whole enters as a matrix, which the compilation table does not read. */
  private val cells: Option[Array[Double] => Option[Array[Double]]] = state match
    case OdeState.Whole(_)       => None
    case OdeState.Components(vs) =>
      val column = rhs match
        case m: _MatrixShaped => Option.when(m.cols == 1 && m.rows == vs.size)(m.children.toVector)
        case e                => Option.when(vs.size == 1)(Vector(e))
      column.map(scalar.evaluatorOf(_, indepVar +: vs, env))

  /** The derivative at `(t, y)`, or why it is not available. */
  def f(t: Double, y: Vector[Double]): Either[OdeFailure, Vector[Double]] =
    // Where a cell has no finite value the tree says why.
    cells.flatMap(_(t +: y.toArray)).fold(byTree(t, y))(ks => Right(ks.toVector))

  private def byTree(t: Double, y: Vector[Double]): Either[OdeFailure, Vector[Double]] =
    val at = state match
      case OdeState.Whole(v) =>
        env.withBinding(indepVar.variable, _Number(t)).withBinding(v.variable, _MatrixValue(y.size, 1, y.toArray))
      case OdeState.Components(vs) =>
        vs.zip(y).foldLeft(env.withBinding(indepVar.variable, _Number(t))) { case (acc, (v, d)) =>
          acc.withBinding(v.variable, _Number(d))
        }
    rhs.eval(at) match
      case Right(m: _MatrixValue) =>
        if m.cols != 1 || m.rows != y.size then Left(OdeFailure.ShapeMismatch(m.rows, m.cols, y.size))
        else finite(m.toVector, t)
      case Right(_Number(d)) if y.size == 1 => finite(Vector(d), t)
      // An exact column stays a symbolic `_Matrix`; read its cells as numbers (demoted, the
      // `expm` precedent).  A non-column is a shape error, never broadcast.
      case Left(m: _MatrixShaped) =>
        if m.cols != 1 || m.rows != y.size then Left(OdeFailure.ShapeMismatch(m.rows, m.cols, y.size))
        else
          val cells = m.children.collect { case _Number(d) => d }
          if cells.size == y.size then finite(cells.toVector, t) else Left(OdeFailure.NotEvaluable(t))
      case _ => Left(OdeFailure.NotEvaluable(t))

  private def finite(v: Vector[Double], t: Double): Either[OdeFailure, Vector[Double]] =
    if v.forall(d => d.isFinite) then Right(v) else Left(OdeFailure.NonFinite(t))


// ── state arithmetic ──

private def axpy(a: Double, x: Vector[Double], y: Vector[Double]): Vector[Double] = x.lazyZip(y).map(a * _ + _)

/** `y + h · Σ cᵢ·kᵢ`, the combination every stage and every method needs. */
private def combine(y: Vector[Double], h: Double, terms: Seq[(Double, Vector[Double])]): Vector[Double] =
  terms.foldLeft(y) { case (acc, (c, k)) => if c == 0.0 then acc else axpy(h * c, k, acc) }


/** One explicit Euler step. */
private def eulerStep(p: VectorProblem, t: Double, y: Vector[Double], h: Double): Either[OdeFailure, Vector[Double]] =
  p.f(t, y).map(k => axpy(h, k, y))

/** One classic RK4 step — the same combination `solveODE`'s scalar step uses. */
private def rk4Step(p: VectorProblem, t: Double, y: Vector[Double], h: Double): Either[OdeFailure, Vector[Double]] =
  for
    k1 <- p.f(t, y)
    k2 <- p.f(t + h / 2, axpy(h / 2, k1, y))
    k3 <- p.f(t + h / 2, axpy(h / 2, k2, y))
    k4 <- p.f(t + h, axpy(h, k3, y))
  yield combine(y, h, Seq(1.0 / 6 -> k1, 2.0 / 6 -> k2, 2.0 / 6 -> k3, 1.0 / 6 -> k4))

/** `n` fixed steps of `method` (Euler or RK4) from `(t0, y0)` to `t1`. */
private[ode] def fixedSteps(p: VectorProblem, method: OdeMethod, t0: Double, y0: Vector[Double],
                            t1: Double, n: Int): Either[OdeFailure, Vector[Double]] =
  val h = (t1 - t0) / n
  val step: (Double, Vector[Double]) => Either[OdeFailure, Vector[Double]] = method match
    case OdeMethod.Euler => eulerStep(p, _, _, h)
    case _               => rk4Step(p, _, _, h)
  @annotation.tailrec
  def loop(i: Int, y: Vector[Double]): Either[OdeFailure, Vector[Double]] =
    if i >= n then Right(y)
    else step(t0 + i * h, y) match
      case Left(fail)                                           => Left(fail)
      case Right(next) if next.exists(d => !d.isFinite) => Left(OdeFailure.NonFinite(t0 + (i + 1) * h))
      case Right(next)                                          => loop(i + 1, next)
  loop(0, y0)


// ── Dormand–Prince 5(4) ──

/** The Dormand–Prince tableau: nodes, the stage matrix, the 5th-order weights, and the
 *  difference between the 5th- and 4th-order weights that estimates the local error. */
private object DP:
  val c: Vector[Double] = Vector(0.0, 1.0 / 5, 3.0 / 10, 4.0 / 5, 8.0 / 9, 1.0, 1.0)
  val a: Vector[Vector[Double]] = Vector(
    Vector(),
    Vector(1.0 / 5),
    Vector(3.0 / 40, 9.0 / 40),
    Vector(44.0 / 45, -56.0 / 15, 32.0 / 9),
    Vector(19372.0 / 6561, -25360.0 / 2187, 64448.0 / 6561, -212.0 / 729),
    Vector(9017.0 / 3168, -355.0 / 33, 46732.0 / 5247, 49.0 / 176, -5103.0 / 18656),
    Vector(35.0 / 384, 0.0, 500.0 / 1113, 125.0 / 192, -2187.0 / 6784, 11.0 / 84))
  val b5: Vector[Double] = Vector(35.0 / 384, 0.0, 500.0 / 1113, 125.0 / 192, -2187.0 / 6784, 11.0 / 84, 0.0)
  private val b4: Vector[Double] = Vector(5179.0 / 57600, 0.0, 7571.0 / 16695, 393.0 / 640,
                                          -92097.0 / 339200, 187.0 / 2100, 1.0 / 40)
  val e: Vector[Double] = b5.lazyZip(b4).map(_ - _)

/** One Dormand–Prince attempt: the 5th-order state and the local-error estimate (max norm). */
private def dpAttempt(p: VectorProblem, t: Double, y: Vector[Double],
                      h: Double): Either[OdeFailure, (Vector[Double], Double)] =
  val stages = DP.c.indices.foldLeft[Either[OdeFailure, Vector[Vector[Double]]]](Right(Vector.empty)) {
    (acc, i) => acc.flatMap { ks =>
      val yi = combine(y, h, DP.a(i).zip(ks))
      p.f(t + DP.c(i) * h, yi).map(ks :+ _)
    }
  }
  stages.map { ks =>
    val y5  = combine(y, h, DP.b5.zip(ks))
    val err = combine(Vector.fill(y.size)(0.0), h, DP.e.zip(ks)).map(math.abs).maxOption.getOrElse(0.0)
    (y5, err)
  }

/** Integrates from `(t0, y0)` exactly to `t1` with adaptive Dormand–Prince steps.
 *
 *  The local error per step is held below `tol · S`, `S` the largest `‖y‖∞` of the run so far
 *  and of the candidate step (F_0211): `tol · (1 + ‖y‖∞)` was absolute below unit scale, so a
 *  state of `10⁻⁸` took one step and was answered to a few per cent.  The run's largest norm,
 *  not the current one, so a state passing through zero is not held to nothing; invariant under
 *  `y → k·y`.  The step grows by at most 5× and
 *  shrinks by at most 5× per attempt (the usual 0.9 safety factor), and the last step is cut to
 *  land on `t1`.  A step below `1e-12` of the time scale is a stiff problem or a singularity, and
 *  declines rather than crawls. */
private[ode] def adaptive(p: VectorProblem, t0: Double, y0: Vector[Double], t1: Double,
                          tol: Double, budget: Int): Either[OdeFailure, (Vector[Double], Int)] =
  val dir = math.signum(t1 - t0)
  val timeScale = math.max(math.abs(t1), math.abs(t1 - t0))
  def norm(v: Vector[Double]): Double = v.map(math.abs).maxOption.getOrElse(0.0)
  @annotation.tailrec
  def loop(t: Double, y: Vector[Double], h: Double, steps: Int, seen: Double): Either[OdeFailure, (Vector[Double], Int)] =
    // Both floors are relative to the run's own time scale (F_0125): against max(1, |t|) a
    // span of 5e-12 needed a step below the 1e-12 floor, and rk45 declined StepSizeUnderflow.
    if dir * (t1 - t) <= 1e-14 * timeScale then Right((y, steps))
    else if steps >= budget then Left(OdeFailure.MaxSteps(budget))
    else
      val hh = if dir * (t + h - t1) > 0 then t1 - t else h
      // A step is too small only when it no longer moves `t` by more than rounding: the floor
      // `1e-12·|t|` declined any problem needing `h < 0.01` at `t = 1e10` (F_0184).
      if math.abs(hh) <= 2 * Math.ulp(math.max(math.abs(t), math.abs(t1))) then Left(OdeFailure.StepSizeUnderflow(t))
      else dpAttempt(p, t, y, hh) match
        case Left(fail) => Left(fail)
        case Right((y5, err)) =>
          val reach  = math.max(seen, norm(y5))
          val scale  = tol * reach
          val factor = if err == 0.0 then 5.0 else math.min(5.0, math.max(0.2, 0.9 * math.pow(scale / err, 0.2)))
          if err <= scale && y5.forall(d => d.isFinite) then loop(t + hh, y5, hh * factor, steps + 1, reach)
          else loop(t, y, hh * factor, steps + 1, seen)
  if t1 == t0 then Right((y0, 0)) else loop(t0, y0, t1 - t0, 0, norm(y0))


/** The local-error tolerance of `rk45`: three orders below the tolerance `=` uses, so that the
 *  global error over an ordinary interval still sits inside it.  **Measured** (F_0051): the
 *  harmonic oscillator over `2π` ends about 1/400 of the `=` tolerance from its start at every
 *  precision tried (3, 5, 8, 10) — e.g. `1.4e-8` against `5e-6` at the default. */
private[ode] def rk45Tolerance(env: Environment): Double = 0.5 * math.pow(10, -env.precision) * 1e-3


/** One step of `method` from `(t0, y0)` over `h` (F_0051's `odeStep`).
 *
 *  For `euler` and `rk4` this is exactly one step of size `h`, uncertified — the step is the
 *  caller's choice, and a fixed step is what a controller simulation wants.  For `rk45`, `h` is
 *  the interval: the state at `t0 + h`, reached by as many adaptive steps as the tolerance needs.
 *
 *  @return the state at `t0 + h`, or why it was not computed
 */
def odeStep(rhs: _Expression, state: OdeState, indepVar: _Variable, t0: Double, y0: Vector[Double],
            h: Double, method: OdeMethod, env: Environment): Either[OdeFailure, Vector[Double]] =
  validated(state, y0, h).flatMap { _ =>
    val p = VectorProblem(rhs, state, indepVar, env)
    method match
      case OdeMethod.RK45 => adaptive(p, t0, y0, t0 + h, rk45Tolerance(env), env.limits.count(Limit.MaxOdeSteps)).map(_._1)
      case m              => fixedSteps(p, m, t0, y0, t0 + h, 1)
  }

/** The trajectory from `t0` to `t1` at output spacing `h` (F_0051's `odeSolve`).
 *
 *  One row per output time, `t` first: `t0, t0 + h, …` and `t1` itself, the last interval cut short
 *  when `h` does not divide the span.  Each interval is one step of `euler`/`rk4`, or adaptive
 *  `rk45` steps landing exactly on the output time.
 *
 *  @return the rows `(t, state)`, or why they were not computed
 */
def odeSolve(rhs: _Expression, state: OdeState, indepVar: _Variable, t0: Double, y0: Vector[Double],
             t1: Double, h: Double, method: OdeMethod,
             env: Environment): Either[OdeFailure, Vector[(Double, Vector[Double])]] =
  for
    _    <- validated(state, y0, h)
    _    <- Either.cond(t1 != t0 && math.signum(t1 - t0) == math.signum(h), (),
                        OdeFailure.InvalidInput("h must be non-zero and point from t0 towards t1"))
    // Counted as a Double and compared with the cap before any conversion: `toLong` saturated
    // past ~9.2e18 rows and `+ 1` wrapped negative, so `h = 1e-300` passed the cap (F_0184).
    rowsD = math.ceil(math.abs((t1 - t0) / h) - 1e-9) + 1
    _    <- Either.cond(rowsD <= env.limits(Limit.MaxTrajectoryRows).toDouble, (),
                        OdeFailure.TooManyRows(math.min(rowsD, Long.MaxValue.toDouble).toLong))
    path <- trajectory(VectorProblem(rhs, state, indepVar, env), method, t0, y0, t1, h, rowsD.toInt, env)
  yield path

private def trajectory(p: VectorProblem, method: OdeMethod, t0: Double, y0: Vector[Double], t1: Double,
                       h: Double, rows: Int, env: Environment): Either[OdeFailure, Vector[(Double, Vector[Double])]] =
  // `t0 + i·h`, counted, never `t + h` iterated: below half an ulp of `t0` the iterate never
  // advanced and the output loop ran for ever (F_0184).
  val times = Vector.tabulate(rows - 1)(i => t0 + i * h) :+ t1
  times.sliding(2).foldLeft[Either[OdeFailure, Vector[(Double, Vector[Double])]]](Right(Vector((t0, y0)))) {
    (acc, pair) => acc.flatMap { rows =>
      val (ta, tb) = (pair(0), pair(1))
      val y        = rows.last._2
      val next = method match
        case OdeMethod.RK45 => adaptive(p, ta, y, tb, rk45Tolerance(env), env.limits.count(Limit.MaxOdeSteps)).map(_._1)
        case m              => fixedSteps(p, m, ta, y, tb, 1)
      next.map(s => rows :+ (tb, s))
    }
  }

private def validated(state: OdeState, y0: Vector[Double], h: Double): Either[OdeFailure, Unit] =
  val n = y0.size
  if n == 0 then Left(OdeFailure.InvalidInput("the initial state is empty"))
  else if y0.exists(d => !d.isFinite) then Left(OdeFailure.InvalidInput("the initial state must be finite"))
  else if h == 0.0 || !h.isFinite then Left(OdeFailure.InvalidInput("h must be a finite non-zero number"))
  else state match
    case OdeState.Components(vs) if vs.size != n =>
      Left(OdeFailure.InvalidInput(s"${vs.size} state names for an initial state of $n entries"))
    case OdeState.Components(vs) if vs.distinct.size != vs.size =>
      Left(OdeFailure.InvalidInput("the state names must be distinct"))
    case _ => Right(())


/** `ode`'s automatic vector integration (F_0051 steps 2 and Decision B): RK4 with the scalar
 *  tier's `stepCount`, **certified by step doubling** — the problem is integrated with `n` and
 *  `2n` steps, and answered (the finer result) only when the two agree within the tolerance `=`
 *  uses **relative to the run's largest state component** (F_0211 Decision 1: it was absolute,
 *  which is a claim about the state's units).  A stiff or under-resolved problem then declines instead of returning a finite,
 *  confident and wrong number.  **The certificate triples the work** (`n + 2n` steps):
 *  measured 121 ms for the oscillator over `2π` and 214 ms for Lotka–Volterra over 5 (JVM),
 *  while a stiff `y' = -10⁶(y - cos t)` declines in 7 ms, its state going non-finite.
 *
 *  @return the state at `target`, or why it was not certified
 */
def odeCertified(rhs: _Expression, state: OdeState, indepVar: _Variable, t0: Double,
                 y0: Vector[Double], target: Double, env: Environment): Either[OdeFailure, Vector[Double]] =
  // The input checks the public step and trajectory make (F_0184): an empty state threw on
  // `.max`, and a repeated state name answered a meaningless problem.
  validated(state, y0, 1.0).flatMap(_ => certifiedRun(rhs, state, indepVar, t0, y0, target, env))

private def certifiedRun(rhs: _Expression, state: OdeState, indepVar: _Variable, t0: Double,
                         y0: Vector[Double], target: Double, env: Environment): Either[OdeFailure, Vector[Double]] =
  if target == t0 then Right(y0)
  else
    val p  = VectorProblem(rhs, state, indepVar, env)
    val n  = stepCount(math.abs(target - t0), env.precision, env.limits(Limit.MaxOdeSteps))
    for
      coarse <- fixedSteps(p, OdeMethod.RK4, t0, y0, target, n)
      fine   <- fixedSteps(p, OdeMethod.RK4, t0, y0, target, 2 * n)
      diff    = coarse.lazyZip(fine).map((a, b) => math.abs(a - b)).max
      // At the solution's own scale (F_0211, the owner's Decision 1): the absolute `=` tolerance
      // accepted a state of 1e-8 with ~10% error, and decided `y0 = 1e-8` differently from the
      // same linear problem at `y0 = 1`.  The scale is the run's — `y0`'s and both ends' — so a
      // state that ends at a zero crossing is not judged by the zero.
      scale   = (y0 ++ coarse ++ fine).map(math.abs).max
      _      <- Either.cond(diff <= 0.5 * math.pow(10, -env.precision) * scale, (), OdeFailure.NotCertified(diff))
    yield fine

/** Reads an evaluated initial state as a column of numbers (an exact column demoted, the `expm`
 *  precedent), or `None` when it is not one. */
private[ode] def columnState(e: _Expression, env: Environment): Option[Vector[Double]] =
  e.eval(env) match
    case Right(m: _MatrixValue) if m.cols == 1 => Some(m.toVector)
    case Left(m: _MatrixShaped) if m.cols == 1 =>
      val cells = m.children.collect { case _Number(d) => d }
      Option.when(cells.size == m.rows)(cells.toVector)
    case _ => None
