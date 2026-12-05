package it.grypho.scala.leonardo
package control

import core.*


// PID tuning rules (F_0400, AIACE L_0120; the fuzzy requirements' F2-05, second half).  Library-only.

/** The ultimate point of a loop (F_0400): the gain `ku` at which a proportional controller holds a
 *  sustained oscillation, and its period `pu`, what [[relayAnalyze]] reads off a relay test (with
 *  hysteresis only approximately: its gain belongs to the phase it reports, not to `-pi`).
 *  @param ku the ultimate gain, positive
 *  @param pu the ultimate period, positive */
final case class UltimatePoint(ku: Double, pu: Double)

/** A PID tuning rule (F_0400, X-05: always named).  Each reads one kind of model and declines the others. */
enum TuningRule:
  /** Skogestad's SIMC (2003).  On an [[Fopdt]] a PI: `Kc = tau/(K*(tauC + theta))`,
   *  `tauI = min(tau, 4*(tauC + theta))`.  On an [[Sopdt]] the PID of the **series** form, with `tau1`
   *  for `tau` and `tauD = tau2`.
   *  @param tauC the closed-loop time constant, positive; `None` for `theta`, SIMC's tight-control choice */
  case Simc(tauC: Option[Double] = None)
  /** Rivera, Morari and Skogestad's IMC PID (1986) on an [[Fopdt]], from the first-order Pade dead time:
   *  `Kc = (2*tau + theta)/(K*(2*lambda + theta))`, `tauI = tau + theta/2`,
   *  `tauD = tau*theta/(2*tau + theta)`, the ideal form.
   *  @param lambda the filter time constant, positive and at least `theta/4`; `None` for `theta` */
  case Imc(lambda: Option[Double] = None)
  /** Ziegler and Nichols' reaction-curve PID on an [[Fopdt]]: `Kp = 1.2*tau/(K*theta)`, `Ti = 2*theta`,
   *  `Td = theta/2`, the ideal form, for `0.1 <= theta/tau <= 1`. */
  case ZieglerNicholsStep
  /** Ziegler and Nichols' ultimate-gain PID on an [[UltimatePoint]]: `Kp = 0.6*Ku`, `Ti = Pu/2`, `Td = Pu/8`. */
  case ZieglerNicholsUltimate
  /** Tyreus and Luyben's PID on an [[UltimatePoint]]: `Kp = Ku/2.2`, `Ti = 2.2*Pu`, `Td = Pu/6.3`. */
  case TyreusLuyben

/** Why [[tunePid]] declined (F_0400). */
enum TuningFailure:
  /** The model or an option is malformed; `detail` says how. */
  case InvalidInput(detail: String)
  /** The rule does not read this kind of model; `detail` names what it reads. */
  case WrongModel(detail: String)
  /** The model lies outside the rule's validity range: `ratio` is its `theta/tau`, the range `[lo, hi]` (F2-05). */
  case OutOfRange(ratio: Double, lo: Double, hi: Double)
  /** The tuned gains do not make a controller; `failure` says why. */
  case Controller(failure: PidFailure)

/** Tunes a PID from a plant model by a named rule (F_0400, F2-05), as the parameters [[pid]] validates.
 *
 *  The rule reads one kind of model ([[TuningRule]]) and declines another kind with the reason; Ziegler and
 *  Nichols' reaction curve also declines a model outside `0.1 <= theta/tau <= 1`, the range in the failure.
 *  A negative gain gives negative controller gains (a reverse-acting loop).  The derivative filter is
 *  `Td/n`, and the result carries the defaults of [[PidParams]] for the rest (weights, limits, anti-windup).
 *
 *  @param model  the plant: an [[Fopdt]], an [[Sopdt]] or an [[UltimatePoint]]
 *  @param rule   the rule, named
 *  @param n      the derivative filter's divisor, positive (commonly 8 to 20; no value is right for every plant)
 *  @param ts     the controller's sample period, positive
 *  @param method the controller's discretisation: forward Euler, backward Euler or Tustin
 *  @return the controller's parameters, or why not */
def tunePid(model: Fopdt | Sopdt | UltimatePoint, rule: TuningRule, n: Double, ts: Double,
            method: DiscretisationMethod): Either[TuningFailure, PidParams] =
  import TuningFailure.*
  val form: Either[TuningFailure, Either[PidFailure, PidParams]] = (rule, model) match
    case (TuningRule.Simc(tauC), m: Fopdt) =>
      for
        p  <- validFopdt(m)
        tc <- closedLoopTime(tauC, p.theta, "tauC")
      yield PidParams.series(p.tau / (p.k * (tc + p.theta)), math.min(p.tau, 4 * (tc + p.theta)), 0.0, n, ts, method)
    case (TuningRule.Simc(tauC), m: Sopdt) =>
      for
        p  <- checkedSopdt(m).left.map(f => InvalidInput(fopdtReason(f)))
        tc <- closedLoopTime(tauC, p.theta, "tauC")
      yield PidParams.series(p.tau1 / (p.k * (tc + p.theta)), math.min(p.tau1, 4 * (tc + p.theta)), p.tau2, n, ts, method)
    case (TuningRule.Imc(lambda), m: Fopdt) =>
      for
        p <- validFopdt(m)
        l <- closedLoopTime(lambda, p.theta, "lambda")
        _ <- Either.cond(l >= p.theta / 4, (), InvalidInput(
               s"lambda must be at least theta/4 = ${_Number.render(p.theta / 4)}, Rivera, Morari and Skogestad's limit"))
      yield PidParams.ideal((2 * p.tau + p.theta) / (p.k * (2 * l + p.theta)), p.tau + p.theta / 2,
                            p.tau * p.theta / (2 * p.tau + p.theta), n, ts, method)
    case (TuningRule.ZieglerNicholsStep, m: Fopdt) =>
      for
        p <- validFopdt(m)
        r  = p.theta / p.tau
        _ <- Either.cond(r >= 0.1 && r <= 1.0, (), OutOfRange(r, 0.1, 1.0))
      yield PidParams.ideal(1.2 * p.tau / (p.k * p.theta), 2 * p.theta, p.theta / 2, n, ts, method)
    case (TuningRule.ZieglerNicholsUltimate, u: UltimatePoint) =>
      validUltimate(u).map(p => PidParams.ideal(0.6 * p.ku, p.pu / 2, p.pu / 8, n, ts, method))
    case (TuningRule.TyreusLuyben, u: UltimatePoint) =>
      validUltimate(u).map(p => PidParams.ideal(p.ku / 2.2, 2.2 * p.pu, p.pu / 6.3, n, ts, method))
    case (r, m) => Left(WrongModel(s"${ruleName(r)} reads ${readsWhat(r)}, not ${modelName(m)}"))
  form.flatMap(_.left.map(Controller(_))).flatMap(p => pid(p).left.map(Controller(_)).map(_ => p))

/** The rule's name, for a failure. */
private def ruleName(r: TuningRule): String = r match
  case TuningRule.Simc(_)                => "SIMC"
  case TuningRule.Imc(_)                 => "IMC"
  case TuningRule.ZieglerNicholsStep     => "Ziegler-Nichols' reaction curve"
  case TuningRule.ZieglerNicholsUltimate => "Ziegler-Nichols' ultimate gain"
  case TuningRule.TyreusLuyben           => "Tyreus-Luyben"

/** The models a rule reads, for a failure. */
private def readsWhat(r: TuningRule): String = r match
  case TuningRule.Simc(_)                                          => "an FOPDT (PI) or an SOPDT (PID)"
  case TuningRule.Imc(_) | TuningRule.ZieglerNicholsStep           => "an FOPDT"
  case TuningRule.ZieglerNicholsUltimate | TuningRule.TyreusLuyben => "an ultimate point"

/** The kind of a model, for a failure. */
private def modelName(m: Fopdt | Sopdt | UltimatePoint): String = m match
  case _: Fopdt         => "an FOPDT"
  case _: Sopdt         => "an SOPDT"
  case _: UltimatePoint => "an ultimate point"

/** The FOPDT a rule reads, or the decline. */
private def validFopdt(m: Fopdt): Either[TuningFailure, Fopdt] =
  checkedModel(m).left.map(f => TuningFailure.InvalidInput(fopdtReason(f)))

/** The ultimate point a rule reads, or the decline. */
private def validUltimate(u: UltimatePoint): Either[TuningFailure, UltimatePoint] =
  if u.ku > 0 && u.ku.isFinite && u.pu > 0 && u.pu.isFinite then Right(u)
  else Left(TuningFailure.InvalidInput("the ultimate gain Ku and period Pu must be positive and finite"))

/** A closed-loop or filter time constant: the one given, else `theta`; positive either way. */
private def closedLoopTime(chosen: Option[Double], theta: Double, name: String): Either[TuningFailure, Double] =
  val t = chosen.getOrElse(theta)
  if t > 0 && t.isFinite then Right(t)
  else if chosen.isEmpty then Left(TuningFailure.InvalidInput(s"with no dead time $name has no default; give it, positive"))
  else Left(TuningFailure.InvalidInput(s"$name must be positive and finite"))

/** The text of a model's decline. */
private def fopdtReason(f: FopdtFailure): String = f match
  case FopdtFailure.InvalidInput(detail) => detail
  case other                             => other.toString
