package it.grypho.scala.leonardo
package control

import core.*


// A discrete PID with limits, anti-windup and bumpless transfer (F_0398, AIACE L_0118; the fuzzy
// requirements' F2-01 and F2-02).  Library-only: a prompt form would reserve `pid` (the 2.13 cost).

/** Why a PID call declined (F_0398). */
enum PidFailure:
  /** The parameters do not describe a controller; `detail` says why. */
  case InvalidParameters(detail: String)
  /** A reading or a state is malformed (not finite), or the output overflowed; `detail` says which. */
  case InvalidInput(detail: String)
  /** No state of the controller gives the output asked for, and `gap` is how far the output it does
   *  give is from it: a controller with **no integral action** cannot absorb a difference, and an
   *  output outside the limits, or further than one rate-limited step, cannot be reached.  Reported
   *  rather than jumped over (F2-02). */
  case NotContinuous(gap: Double)

/** How the integrator is kept from winding up while the output is limited (F_0398).  The rate limit
 *  counts as a limit: an integrator behind a rate-limited actuator winds up too. */
enum AntiWindup:
  /** None: the integrator integrates whatever the output does. */
  case Off
  /** Conditional integration: while the output is limited, a step whose integral increment would
   *  push it further into the limit is not integrated. */
  case Clamping
  /** Back-calculation: the integrator is driven back by `(u − v)·Ts/Tt`, `v` the output before the
   *  limits and `u` after them, so it follows the limited output with the tracking time `tt`.
   *  @param tt the tracking time, positive; commonly between `Td` and `Ti` */
  case BackCalculation(tt: Double)

/** The two PID algorithms (F_0398). */
enum PidForm:
  /** The output is `P + I + D`, the integral a state of its own. */
  case Positional
  /** The **increment** `ΔP + ΔI + ΔD` is added to the previous applied output, which is then
   *  limited: no integral is stored, so nothing can wind up, and it takes [[AntiWindup.Off]] only
   *  (Decision B). */
  case Velocity

/** The parameters of a discrete PID (F_0398), in the **parallel** form (Decision A):
 *
 *  `u = Kp·(b·r − y) + Ki·∫(r − y) + Kd·d/dt(c·r − y)` with the derivative filtered,
 *  `Kd·s/(1 + tf·s)`, discretised by `method` at `ts`.
 *
 *  One stored form, so a record has one meaning and every controller is expressible: the ideal form
 *  cannot hold a pure integral controller (`Kp = 0` with `Ki > 0`).  [[PidParams.ideal]] and
 *  [[PidParams.series]] convert from the other two.  Derivative on the measurement is `c = 0`; a
 *  reverse-acting loop (more output lowers the measurement) has negative gains.  `ki = 0` is **no
 *  integral term at all** in the positional form, so a P controller is `u = Kp·(b·r − y)` with no bias.
 *
 *  @param kp         the proportional gain
 *  @param ki         the integral gain, `Kp/Ti` in the ideal form; `0` for none
 *  @param kd         the derivative gain, `Kp·Td` in the ideal form; `0` for none
 *  @param tf         the derivative filter's time constant, `Td/N`; positive when `kd` is not `0`
 *  @param ts         the sample period, positive (FX-05: always given)
 *  @param method     the discretisation, named (X-05): `ForwardEuler`, `BackwardEuler` or `Tustin`, the
 *                    substitutions `c2d` makes with the same names
 *  @param b          the setpoint weight on the proportional term
 *  @param c          the setpoint weight on the derivative term; `0` for derivative on the measurement
 *  @param uMin       the lower output limit, `-∞` for none
 *  @param uMax       the upper output limit, `∞` for none
 *  @param rate       the rate limit, `|u(k) − u(k−1)| ≤ rate·ts`; `∞` for none
 *  @param antiWindup how the integrator is kept from winding up
 *  @param form       positional or velocity
 */
final case class PidParams(kp: Double, ki: Double, kd: Double, tf: Double, ts: Double,
                           method: DiscretisationMethod, b: Double = 1.0, c: Double = 1.0,
                           uMin: Double = Double.NegativeInfinity, uMax: Double = Double.PositiveInfinity,
                           rate: Double = Double.PositiveInfinity, antiWindup: AntiWindup = AntiWindup.Off,
                           form: PidForm = PidForm.Positional)

/** The ideal and series forms, converted to the parallel one (F_0398, Decision A). */
object PidParams:
  /** The ideal (ISA) form `Kp·(1 + 1/(Ti·s) + Td·s/(1 + Td·s/N))`: `Ki = Kp/Ti`, `Kd = Kp·Td`,
   *  `tf = Td/N`.  Ziegler–Nichols and Tyreus–Luyben produce this form.
   *
   *  @param kp     the proportional gain
   *  @param ti     the integral time, positive; `∞` for no integral action
   *  @param td     the derivative time, `≥ 0`
   *  @param n      the derivative filter's divisor, positive when `td > 0` (commonly 8 to 20)
   *  @param ts     the sample period
   *  @param method the discretisation
   *  @return the parameters, the rest at their defaults, or why not */
  def ideal(kp: Double, ti: Double, td: Double, n: Double, ts: Double,
            method: DiscretisationMethod): Either[PidFailure, PidParams] =
    times(ti, td, n).map { _ =>
      PidParams(kp, if ti.isInfinite then 0.0 else kp / ti, kp * td, if td > 0 then td / n else 0.0, ts, method)
    }

  /** The series (interacting) form `Kc·(1 + 1/(Ti·s))·(1 + Td·s)`: `Kp = Kc·(1 + Td/Ti)`, `Ki = Kc/Ti`,
   *  `Kd = Kc·Td`, exactly.  **The filter is then put on the derivative term**, `tf = Td/N`, the usual
   *  practice: filtering the whole series controller, `(1 + Td·s)/(1 + Td·s/N)`, has no parallel
   *  equivalent with a filtered derivative alone.  SIMC's PID is in this form.
   *
   *  @param kc     the series gain
   *  @param ti     the integral time, positive; `∞` for no integral action
   *  @param td     the derivative time, `≥ 0`
   *  @param n      the derivative filter's divisor, positive when `td > 0`
   *  @param ts     the sample period
   *  @param method the discretisation
   *  @return the parameters, the rest at their defaults, or why not */
  def series(kc: Double, ti: Double, td: Double, n: Double, ts: Double,
             method: DiscretisationMethod): Either[PidFailure, PidParams] =
    times(ti, td, n).map { _ =>
      val (kp, ki) = if ti.isInfinite then (kc, 0.0) else (kc * (1 + td / ti), kc / ti)
      PidParams(kp, ki, kc * td, if td > 0 then td / n else 0.0, ts, method)
    }

  /** Checks the times of the ideal and series forms. */
  private def times(ti: Double, td: Double, n: Double): Either[PidFailure, Unit] =
    if !(ti > 0) then Left(PidFailure.InvalidParameters("the integral time Ti must be positive (infinite for none)"))
    else if !(td >= 0) || td.isInfinite then Left(PidFailure.InvalidParameters("the derivative time Td must be non-negative and finite"))
    else if td > 0 && (!(n > 0) || n.isInfinite) then
      Left(PidFailure.InvalidParameters("the derivative filter's N must be positive and finite when Td is positive"))
    else Right(())

/** A validated PID description (F_0398): built by [[pid]] only, so an invalid controller cannot exist.
 *  @param params the parameters it was built from */
final case class Pid private[control] (params: PidParams)

/** The state of a PID between samples (F_0398), state in and new state out (FX-04).
 *
 *  @param integral        the integral term as of the last output; in the velocity form, the part of
 *                         the last output that is neither proportional nor derivative
 *  @param error           the last error `r − y`
 *  @param proportional    the last proportional input `b·r − y`
 *  @param derivative      the last derivative term
 *  @param derivativeInput the last derivative input `c·r − y`
 *  @param output          the last output, after the limits: what the rate limit and the velocity
 *                         form start from */
final case class PidState(integral: Double, error: Double, proportional: Double, derivative: Double,
                          derivativeInput: Double, output: Double)

/** Validates PID parameters into a controller (F_0398).
 *
 *  Declines, each with its reason: a sample period that is not positive; a method other than forward
 *  Euler, backward Euler and Tustin (the others are a plant's response equivalences, not a
 *  controller's); a gain or weight that is not finite; a derivative with no filter; **forward Euler
 *  with `Ts ≥ 2·tf`**, which puts the filter's pole `1 − Ts/tf` on or outside the unit circle, so the
 *  derivative diverges; `uMin > uMax`; a rate limit or a tracking time that is not positive; the
 *  velocity form with an anti-windup, which it cannot use (Decision B).
 *
 *  @param params the parameters
 *  @return the controller, or why not
 */
def pid(params: PidParams): Either[PidFailure, Pid] =
  val q = params
  def bad(detail: String) = Left(PidFailure.InvalidParameters(detail))
  val numbers = List("kp" -> q.kp, "ki" -> q.ki, "kd" -> q.kd, "b" -> q.b, "c" -> q.c)
  numbers.find((_, v) => !v.isFinite) match
    case Some((name, v)) => bad(s"$name must be finite, not ${_Number.render(v)}")
    case None =>
      if !(q.ts > 0) || q.ts.isInfinite then bad("the sample period Ts must be positive and finite")
      else if !List(ForwardEuler, BackwardEuler, Tustin).contains(q.method) then
        bad(s"a PID is discretised by forward, backward or tustin, not ${q.method.keyword}: the others are a plant's equivalences")
      else if !(q.tf >= 0) || q.tf.isInfinite then bad("the derivative filter's time constant tf must be non-negative and finite")
      else if q.kd != 0 && q.tf == 0 then bad("a derivative needs its filter: tf must be positive when kd is not 0")
      else if q.kd != 0 && q.method == ForwardEuler && q.ts >= 2 * q.tf then
        bad(s"forward Euler makes the derivative filter unstable: its pole 1 - Ts/tf = ${_Number.render(1 - q.ts / q.tf)} " +
            s"is not inside the unit circle (Ts must be below 2*tf = ${_Number.render(2 * q.tf)})")
      else if q.uMin.isNaN || q.uMax.isNaN || q.uMin > q.uMax then bad("the output limits must satisfy uMin <= uMax")
      else if !(q.rate > 0) then bad("the rate limit must be positive (infinite for none)")
      else q.antiWindup match
        case AntiWindup.BackCalculation(tt) if !(tt > 0) || tt.isInfinite =>
          bad("the back-calculation tracking time Tt must be positive and finite")
        case aw if q.form == PidForm.Velocity && aw != AntiWindup.Off =>
          bad("the velocity form stores no integral, so it cannot wind up: it takes antiWindup Off")
        case _ => Right(Pid(q))

/** One sample of the controller (F_0398, F2-01), state in and new state out.
 *
 *  The integral and the filtered derivative are discretised by the substitution `c2d` makes for the
 *  same method, so **with no limit active the controller is `c2d` of the continuous PID**: the integral
 *  adds `Ki·Ts` times the previous error (forward Euler), the current one (backward Euler) or their
 *  mean (Tustin).  The output is limited by the rate limit, then by the range; with an anti-windup the
 *  integrator is corrected for the difference.
 *
 *  @param p     the controller
 *  @param state the state after the previous sample
 *  @param r     the setpoint
 *  @param y     the measurement
 *  @return the output and the new state, or why not
 */
def pidStep(p: Pid, state: PidState, r: Double, y: Double): Either[PidFailure, (Double, PidState)] =
  if !r.isFinite || !y.isFinite then Left(PidFailure.InvalidInput("the setpoint and the measurement must be finite"))
  else if !pidFinite(state) then Left(PidFailure.InvalidInput("every field of the state must be finite"))
  else
    val (u, next) = pidKernel(p.params, state, r, y)
    if u.isFinite && pidFinite(next) then Right((u, next))
    else Left(PidFailure.InvalidInput("the output is not finite: the gains or the readings are too large"))

/** The state from which [[pidStep]] at `(r, y)` outputs exactly `u0` (F_0398, F2-01): a switch to
 *  automatic with no jump.
 *
 *  The derivative starts at rest and the integral takes up the rest of `u0`.  **Verified by running
 *  the step**: when no state reaches `u0` — a positional controller with no integral action whose
 *  `Kp·(b·r − y)` is not `u0`, an output outside the limits, or a velocity controller whose first
 *  integral increment is wider than its rate limit — it declines with the gap.
 *
 *  @param p  the controller
 *  @param u0 the output to start from
 *  @param r  the setpoint
 *  @param y  the measurement
 *  @return the state, or why not
 */
def pidInit(p: Pid, u0: Double, r: Double, y: Double): Either[PidFailure, PidState] =
  if !(u0.isFinite && r.isFinite && y.isFinite) then Left(PidFailure.InvalidInput("u0, r and y must be finite"))
  else
    val q    = p.params
    val e    = r - y
    val prop = q.b * r - y
    val w    = q.c * r - y
    // The integral increment of a step at constant (r, y), the same for the three methods.
    val dI   = q.ki * q.ts * e
    val state = q.form match
      case PidForm.Positional =>
        PidState(if q.ki == 0 then 0.0 else u0 - q.kp * prop - dI, e, prop, 0.0, w, u0)
      case PidForm.Velocity =>
        PidState(u0 - dI - q.kp * prop, e, prop, 0.0, w, u0 - dI)
    val (u, _) = pidKernel(q, state, r, y)
    val gap = math.abs(u - u0)
    if gap <= pidRounding(u0, q.kp * prop, dI, state.integral, state.output) then Right(state)
    else Left(PidFailure.NotContinuous(gap))

/** The state as if the last output had been `uApplied` (F_0398, F2-02): the integrator follows an
 *  output applied from outside — a manual output, a selector's choice, a saturated actuator — so
 *  the next [[pidStep]] continues from it.
 *
 *  Call it after each step whose output was not the one applied.  The limits apply at the next step,
 *  so an applied output outside them is followed by a move to the limit.  A positional controller with
 *  no integral action cannot follow: it declines unless `uApplied` already is its output.
 *
 *  @param p        the controller
 *  @param state    the state after the last step
 *  @param uApplied the output actually applied
 *  @return the state, or why not
 */
def pidTrack(p: Pid, state: PidState, uApplied: Double): Either[PidFailure, PidState] =
  val q = p.params
  if !uApplied.isFinite then Left(PidFailure.InvalidInput("the applied output must be finite"))
  else if !pidFinite(state) then Left(PidFailure.InvalidInput("every field of the state must be finite"))
  else
    val own = q.kp * state.proportional + state.derivative
    if q.form == PidForm.Positional && q.ki == 0 then
      val gap = math.abs(uApplied - own)
      if gap <= pidRounding(uApplied, q.kp * state.proportional, state.derivative) then Right(state.copy(output = uApplied))
      else Left(PidFailure.NotContinuous(gap))
    else Right(state.copy(integral = uApplied - own, output = uApplied))

/** The state from which the new controller `next` outputs at `(r, y)` exactly what `p` would have
 *  (F_0398, F2-02): a change of parameters with no jump.  [[pidInit]] of `next` at the output
 *  [[pidStep]] of `p` gives; it declines, rather than jump, when `next` has no integral action
 *  and its own output differs.
 *
 *  @param p     the controller in use
 *  @param next  the controller to switch to
 *  @param state the state of `p` after the previous sample
 *  @param r     the setpoint
 *  @param y     the measurement
 *  @return the state for `next`, or why not
 */
def pidRetune(p: Pid, next: Pid, state: PidState, r: Double, y: Double): Either[PidFailure, PidState] =
  pidStep(p, state, r, y).flatMap((u, _) => pidInit(next, u, r, y))

/** The step itself, on validated parameters and finite arguments. */
private def pidKernel(q: PidParams, s: PidState, r: Double, y: Double): (Double, PidState) =
  val e    = r - y
  val prop = q.b * r - y
  val w    = q.c * r - y
  val dI   = q.ki * q.ts * (q.method match
    case ForwardEuler  => s.error
    case BackwardEuler => e
    case _             => (e + s.error) / 2)
  val d    = pidDerivative(q, s, w)
  q.form match
    case PidForm.Positional =>
      val before = if q.ki == 0 then 0.0 else s.integral
      val iNew   = if q.ki == 0 then 0.0 else before + dI
      val v      = q.kp * prop + iNew + d
      val u      = pidLimited(q, s.output, v)
      val (kept, out) = q.antiWindup match
        // Not integrated when the increment pushes further into the limit.
        case AntiWindup.Clamping if u != v && dI != 0 && math.signum(dI) == math.signum(v - u) =>
          (before, pidLimited(q, s.output, q.kp * prop + before + d))
        case AntiWindup.BackCalculation(tt) => (iNew + q.ts / tt * (u - v), u)
        case _                               => (iNew, u)
      (out, PidState(kept, e, prop, d, w, out))
    case PidForm.Velocity =>
      val v = s.output + q.kp * (prop - s.proportional) + dI + (d - s.derivative)
      val u = pidLimited(q, s.output, v)
      (u, PidState(u - q.kp * prop - d, e, prop, d, w, u))

/** The filtered derivative `Kd·s/(1 + tf·s)` of the input `w`, by the method's substitution. */
private def pidDerivative(q: PidParams, s: PidState, w: Double): Double =
  if q.kd == 0 then 0.0
  else
    val dw = w - s.derivativeInput
    q.method match
      case ForwardEuler  => ((q.tf - q.ts) * s.derivative + q.kd * dw) / q.tf
      case BackwardEuler => (q.tf * s.derivative + q.kd * dw) / (q.tf + q.ts)
      case _             => ((2 * q.tf - q.ts) * s.derivative + 2 * q.kd * dw) / (2 * q.tf + q.ts)

/** `v` held to the rate limit from the previous output, then to the range. */
private def pidLimited(q: PidParams, previous: Double, v: Double): Double =
  val rated = if q.rate.isInfinite then v
              else math.min(math.max(v, previous - q.rate * q.ts), previous + q.rate * q.ts)
  math.min(math.max(rated, q.uMin), q.uMax)

/** The rounding of a sum of the given terms: what two outputs computed from them may differ by. */
private def pidRounding(terms: Double*): Double = 16 * Math.ulp(1.0) * terms.map(math.abs).sum

/** Whether every field of `s` is finite. */
private def pidFinite(s: PidState): Boolean =
  List(s.integral, s.error, s.proportional, s.derivative, s.derivativeInput, s.output).forall(_.isFinite)
