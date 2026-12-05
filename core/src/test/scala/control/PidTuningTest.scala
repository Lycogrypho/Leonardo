package it.grypho.scala.leonardo
package control

import core.*
import DiscretisationMethod.*
import org.scalatest.flatspec.AnyFlatSpec


/** F_0400: PID tuning rules and the SOPDT fit (AIACE L_0120; the fuzzy requirements' F2-05). */
class PidTuningTest extends AnyFlatSpec:

  private def ok[A](x: Either[?, A]): A = x.fold(f => fail(s"declined: $f"), identity)
  private def near(a: Double, b: Double, tol: Double = 1e-12) = math.abs(a - b) <= tol * math.max(1.0, math.abs(b))
  private def tuned(model: Fopdt | Sopdt | UltimatePoint, rule: TuningRule): PidParams = ok(tunePid(model, rule, 10, 0.1, Tustin))
  private def gains(p: PidParams, kp: Double, ki: Double, kd: Double): Unit =
    assert(near(p.kp, kp) && near(p.ki, ki) && near(p.kd, kd), s"$p against ($kp, $ki, $kd)")

  /** A step test of `response` from `tStep`, unit input step, baseline 0. */
  private def record(dt: Double, end: Double, tStep: Double)(response: Double => Double) =
    val t = Vector.tabulate((end / dt).round.toInt + 1)(_ * dt)
    (t, t.map(s => if s >= tStep then response(s - tStep) else 0.0), t.map(s => if s >= tStep then 1.0 else 0.0))

  private def sopdtResponse(m: Sopdt)(s: Double): Double =
    if s <= m.theta then 0.0
    else
      val l = s - m.theta
      m.k * (1 - (m.tau1 * math.exp(-l / m.tau1) - m.tau2 * math.exp(-l / m.tau2)) / (m.tau1 - m.tau2))

  "SIMC" should "give the PI Kc = 5, tauI = 8 on the FOPDT (1, 10, 1) with tauC = 1, tauC defaulting to theta" in
  {
    gains(tuned(Fopdt(1, 10, 1), TuningRule.Simc(Some(1.0))), 5, 5.0 / 8, 0)
    assert(tuned(Fopdt(1, 10, 1), TuningRule.Simc()) == tuned(Fopdt(1, 10, 1), TuningRule.Simc(Some(1.0))))
  }

  it should "give the series PID Kc = 5, tauI = 8, tauD = 2 on the SOPDT (1, 10, 2, 1), converted exactly" in
  {
    val p = tuned(Sopdt(1, 10, 2, 1), TuningRule.Simc(Some(1.0)))
    gains(p, 6.25, 0.625, 10)
    assert(near(p.tf, 0.2))
    // the parallel controller is the series law Kc(1 + 1/(Ti s))(1 + Td s) at every frequency (filter aside)
    for w <- List(0.01, 0.3, 1.0, 7.0) do
      val (kc, ti, td) = (5.0, 8.0, 2.0)
      val (ar, ai) = (1.0, -1 / (ti * w))
      val (br, bi) = (1.0, td * w)
      val (sr, si) = (kc * (ar * br - ai * bi), kc * (ar * bi + ai * br))
      assert(near(p.kp, sr, 1e-12) && near(-p.ki / w + p.kd * w, si, 1e-12), s"at w = $w")
  }

  "IMC" should "give Kc = 7, tauI = 10.5, tauD = 10/21 on (1, 10, 1) with lambda = 1" in
  {
    gains(tuned(Fopdt(1, 10, 1), TuningRule.Imc(Some(1.0))), 7, 7 / 10.5, 7 * 10.0 / 21)
  }

  "Ziegler-Nichols" should "give Kp = 12, Ti = 2, Td = 0.5 from the reaction curve of (1, 10, 1)" in
  {
    val p = tuned(Fopdt(1, 10, 1), TuningRule.ZieglerNicholsStep)
    gains(p, 12, 6, 6)
    assert(near(p.tf, 0.05))
  }

  it should "give Kp = 4.8, Ti = 1.814, Td = 0.4535 from Ku = 8, Pu = 3.628" in
  {
    gains(tuned(UltimatePoint(8, 3.628), TuningRule.ZieglerNicholsUltimate), 4.8, 4.8 / 1.814, 4.8 * 0.4535)
  }

  "Tyreus-Luyben" should "give Kp = Ku/2.2, Ti = 2.2 Pu, Td = Pu/6.3" in
  {
    val kp = 8 / 2.2
    gains(tuned(UltimatePoint(8, 3.628), TuningRule.TyreusLuyben), kp, kp / (2.2 * 3.628), kp * 3.628 / 6.3)
  }

  "tunePid" should "decline a model the rule does not read, naming what it reads" in
  {
    for (m, r) <- List[(Fopdt | Sopdt | UltimatePoint, TuningRule)](
           (UltimatePoint(8, 3), TuningRule.Simc()), (Fopdt(1, 10, 1), TuningRule.ZieglerNicholsUltimate),
           (Sopdt(1, 10, 2, 1), TuningRule.Imc()), (Sopdt(1, 10, 2, 1), TuningRule.ZieglerNicholsStep),
           (Fopdt(1, 10, 1), TuningRule.TyreusLuyben)) do
      tunePid(m, r, 10, 0.1, Tustin) match
        case Left(TuningFailure.WrongModel(why)) => assert(why.contains(" reads "), why)
        case other                               => fail(s"$r on $m: $other")
  }

  it should "decline the reaction curve outside 0.1 <= theta/tau <= 1, the range in the failure" in
  {
    assert(tunePid(Fopdt(1, 1, 2), TuningRule.ZieglerNicholsStep, 10, 0.1, Tustin) == Left(TuningFailure.OutOfRange(2.0, 0.1, 1.0)))
    assert(tunePid(Fopdt(1, 100, 1), TuningRule.ZieglerNicholsStep, 10, 0.1, Tustin) == Left(TuningFailure.OutOfRange(0.01, 0.1, 1.0)))
  }

  it should "decline invalid models and options, and gains no controller can hold" in
  {
    def invalid(x: Either[TuningFailure, PidParams]) = x match
      case Left(TuningFailure.InvalidInput(_)) => succeed
      case other                               => fail(s"$other")
    invalid(tunePid(Fopdt(1, 10, 0), TuningRule.Simc(), 10, 0.1, Tustin))               // no default tauC without dead time
    invalid(tunePid(Fopdt(1, -1, 1), TuningRule.Simc(), 10, 0.1, Tustin))
    invalid(tunePid(Sopdt(1, 2, 3, 1), TuningRule.Simc(), 10, 0.1, Tustin))             // tau1 < tau2
    invalid(tunePid(UltimatePoint(0, 3), TuningRule.TyreusLuyben, 10, 0.1, Tustin))
    invalid(tunePid(Fopdt(1, 10, 1), TuningRule.Imc(Some(0.1)), 10, 0.1, Tustin))       // lambda below theta/4
    invalid(tunePid(Fopdt(1, 10, 1), TuningRule.Simc(Some(-1.0)), 10, 0.1, Tustin))
    // forward Euler with Ts >= 2 tf: Td = 0.5, N = 10, tf = 0.05
    assert(tunePid(Fopdt(1, 10, 1), TuningRule.ZieglerNicholsStep, 10, 0.1, ForwardEuler) match
      case Left(TuningFailure.Controller(_)) => true
      case _                                 => false)
  }

  it should "carry a reverse-acting plant into negative gains" in
  {
    gains(tuned(Fopdt(-1, 10, 1), TuningRule.Simc(Some(1.0))), -5, -5.0 / 8, 0)
  }

  it should "tune, end to end, a controller from a fitted FOPDT" in
  {
    val (t, y, u) = record(0.01, 60, 1)(s => if s > 1 then 2 * (1 - math.exp(-(s - 1) / 5)) else 0.0)
    val m = ok(fopdtFit(t, y, u, FopdtMethod.TwoPoint))
    val p = tuned(m, TuningRule.Simc())
    assert(math.abs(p.kp - 1.25) < 1e-4 && math.abs(p.ki - 0.25) < 1e-4, s"$m -> $p")
    assert(pid(p).isRight)
  }

  "sopdtFit" should "recover a true SOPDT (2, 5, 2, 1)" in
  {
    val truth = Sopdt(2, 5, 2, 1)
    val (t, y, u) = record(0.05, 80, 2)(sopdtResponse(truth))
    val m = ok(sopdtFit(t, y, u))
    assert(math.abs(m.k - 2) < 1e-3 && math.abs(m.tau1 - 5) < 1e-2 && math.abs(m.tau2 - 2) < 1e-2 && math.abs(m.theta - 1) < 1e-2, s"$m")
  }

  it should "lie near the half rule's SOPDT (1, 1.5, 1, 0.5) on 1/(s+1)^3" in
  {
    val (t, y, u) = record(0.02, 40, 1)(s => 1 - math.exp(-s) * (1 + s + s * s / 2))
    val m = ok(sopdtFit(t, y, u))
    info(s"$m")
    assert(math.abs(m.k - 1) < 1e-2 && math.abs(m.tau1 - 1.5) < 0.5 && math.abs(m.tau2 - 1) < 0.5 && math.abs(m.theta - 0.5) < 0.5, s"$m")
  }

  it should "recover a critically damped plant 1/(s+1)^2, where the textbook form is 0/0" in
  {
    val (t, y, u) = record(0.02, 30, 1)(s => 1 - math.exp(-s) * (1 + s))
    val m = ok(sopdtFit(t, y, u))
    info(s"$m")
    // the split enters at second order, so the two constants are loosely fixed while the response is exact
    assert(math.abs(m.k - 1) < 1e-6 && math.abs(m.tau1 - 1) < 0.05 && math.abs(m.tau2 - 1) < 0.05 && m.theta < 1e-3, s"$m")
    val critical = (s: Double) => if s > m.theta then {
      val (a, b) = (m.tau1, m.tau2); val l = s - m.theta
      if a == b then 1 - math.exp(-l / a) * (1 + l / a) else m.k * (1 - (a * math.exp(-l / a) - b * math.exp(-l / b)) / (a - b)) } else 0.0
    val worst = t.zip(y).filter(_._1 >= 1).map((s, v) => math.abs(critical(s - 1) - v)).max
    assert(worst < 1e-5, s"$m: $worst")
  }

  it should "decline a record that is not one step, as fopdtFit does" in
  {
    val (t, y, _) = record(0.05, 40, 1)(sopdtResponse(Sopdt(1, 5, 2, 0)))
    assert(sopdtFit(t, y, t.map(_ => 1.0)) == Left(FopdtFailure.NotAStep("the input does not change")))
  }
