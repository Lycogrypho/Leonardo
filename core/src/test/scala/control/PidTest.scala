package it.grypho.scala.leonardo
package control

import core.*
import scalar.*
import org.scalatest.flatspec.AnyFlatSpec


/** F_0398: the discrete PID (AIACE L_0118; the fuzzy requirements' F2-01 and F2-02). */
class PidTest extends AnyFlatSpec:

  private val methods = List(ForwardEuler, BackwardEuler, Tustin)

  private def ok[A](x: Either[PidFailure, A]): A = x.fold(f => fail(s"declined: $f"), identity)
  private def controller(q: PidParams): Pid = ok(pid(q))
  private def rest(p: Pid): PidState = ok(pidInit(p, 0, 0, 0))

  /** The outputs of `p` over the readings, from `s0`, and the final state. */
  private def run(p: Pid, s0: PidState, rs: Seq[Double], ys: Seq[Double]): (Vector[Double], PidState) =
    rs.zip(ys).foldLeft((Vector.empty[Double], s0)) { case ((us, s), (r, y)) =>
      val (u, next) = ok(pidStep(p, s, r, y))
      (us :+ u, next)
    }

  private def close(a: Double, b: Double, tol: Double = 1e-12): Boolean =
    math.abs(a - b) <= tol * math.max(1.0, math.max(math.abs(a), math.abs(b)))

  /** A first-order plant `τ·y' = K·u − y` under a zero-order hold: one sample. */
  private def plant(y: Double, u: Double, ts: Double, tau: Double = 1.0, k: Double = 1.0): Double =
    val a = math.exp(-ts / tau)
    a * y + (1 - a) * k * u

  // ── F2-01's acceptance ──

  "a P controller" should "answer Kp*e: Kp = 2, e = 1 gives 2" in
  {
    val p = controller(PidParams(2, 0, 0, 0, 0.1, BackwardEuler))
    assert(ok(pidStep(p, rest(p), 1, 0))._1 == 2.0)
  }

  "an I controller" should "integrate to 1.0 over ten steps of e = 1 at Ki = 1, Ts = 0.1 (backward Euler)" in
  {
    val p = controller(PidParams(0, 1, 0, 0, 0.1, BackwardEuler))
    val (us, s) = run(p, rest(p), Seq.fill(10)(1.0), Seq.fill(10)(0.0))
    assert(close(us.last, 1.0) && close(s.integral, 1.0), s"$us")
  }

  "a setpoint step with c = 0" should "cause no derivative kick, where c = 1 does" in
  {
    val base = ok(PidParams.ideal(1, Double.PositiveInfinity, 1, 10, 0.1, BackwardEuler))
    val onMeasurement = controller(base.copy(c = 0))
    val (u0, s0) = ok(pidStep(onMeasurement, rest(onMeasurement), 1, 0))
    assert(u0 == 1.0 && s0.derivative == 0.0)
    val onError = controller(base)
    val (u1, _) = ok(pidStep(onError, rest(onError), 1, 0))
    assert(u1 > 5, s"the kick: $u1")
  }

  "anti-windup" should "recover faster than none on a saturated first-order plant" in
  {
    val ts = 0.1
    val base = PidParams(2, 2, 0, 0, ts, BackwardEuler, uMin = -1.2, uMax = 1.2)
    /** The last sample at which |e| > 0.02, over 300 samples of a unit setpoint step. */
    def settling(q: PidParams): Int =
      val p = controller(q)
      val (_, _, last) = (0 until 300).foldLeft((rest(p), 0.0, 0)) { case ((s, y, last), k) =>
        val (u, next) = ok(pidStep(p, s, 1, y))
        (next, plant(y, u, ts), if math.abs(1 - y) > 0.02 then k else last)
      }
      last
    val none     = settling(base)
    val back     = settling(base.copy(antiWindup = AntiWindup.BackCalculation(0.5)))
    val clamping = settling(base.copy(antiWindup = AntiWindup.Clamping))
    assert(back < none && clamping < none, s"settling: none $none, back-calculation $back, clamping $clamping")
  }

  "with no limit active the controller" should "equal c2d of the continuous PID, for each method" in
  {
    val (kp, ki, kd, tf, ts) = (2.0, 1.5, 0.4, 0.08, 0.1)
    val s = _Variable("s")
    val z = _Variable("z")
    val g = Sum(Sum(_Number(kp), Ratio(_Number(ki), s)), Ratio(Product(_Number(kd), s), Sum(_Number(1), Product(_Number(tf), s))))
    val es = (0 until 60).map(k => math.sin(0.37 * k) + 0.2 * (k % 7) - 0.5)
    for method <- methods do
      val (num, den) = c2d(g, s, z, ts, method).flatMap(coeffsOf(_, z)).getOrElse(fail(s"no c2d for $method"))
      val n = den.size - 1
      // a_n u(k) = Σ_j b_j e(k − n + j) − Σ_{i<n} a_i u(k − n + i), zero before k = 0.
      val reference = es.indices.foldLeft(Vector.empty[Double]) { (us, k) =>
        def at(xs: IndexedSeq[Double], i: Int) = if i < 0 then 0.0 else xs(i)
        val forced = num.indices.map(j => num(j) * at(es, k - n + j)).sum
        val past   = (0 until n).map(i => den(i) * at(us, k - n + i)).sum
        us :+ (forced - past) / den(n)
      }
      val p = controller(PidParams(kp, ki, kd, tf, ts, method))
      val (us, _) = run(p, rest(p), es, Seq.fill(es.size)(0.0))
      us.zip(reference).zipWithIndex.foreach { case ((a, b), k) =>
        assert(close(a, b, 1e-9), s"$method at k = $k: $a against c2d's $b")
      }
  }

  // ── F2-02's acceptance ──

  "pidRetune" should "keep u continuous across Kp 2 -> 4 at a constant error, against a jump of 2e without it" in
  {
    val p    = controller(PidParams(2, 1, 0, 0, 0.1, BackwardEuler))
    val next = controller(PidParams(4, 1, 0, 0, 0.1, BackwardEuler))
    val (us, s) = run(p, rest(p), Seq.fill(5)(1.0), Seq.fill(5)(0.0))
    val jumped = ok(pidStep(next, s, 1, 0))._1
    assert(jumped - us.last >= 2.0, s"without retune: ${us.last} -> $jumped")
    val retuned = ok(pidRetune(p, next, s, 1, 0))
    val (u1, s1) = ok(pidStep(next, retuned, 1, 0))
    val (u2, _)  = ok(pidStep(next, s1, 1, 0))
    // Only the integral's own motion, Ki·Ts·e = 0.1 a step.
    assert(close(u1 - us.last, 0.1) && close(u2 - u1, 0.1), s"${us.last} -> $u1 -> $u2")
  }

  it should "decline, rather than jump, a change to a controller with no integral action" in
  {
    val p    = controller(PidParams(2, 1, 0, 0, 0.1, BackwardEuler))
    val next = controller(PidParams(4, 0, 0, 0, 0.1, BackwardEuler))
    val (_, s) = run(p, rest(p), Seq.fill(5)(1.0), Seq.fill(5)(0.0))
    pidRetune(p, next, s, 1, 0) match
      case Left(PidFailure.NotContinuous(gap)) => assert(gap > 1)
      case other                             => fail(s"expected NotContinuous, got $other")
  }

  "switching to automatic after 50 steps of tracking" should "move only by the step's own motion" in
  {
    val ts = 0.1
    val p  = controller(PidParams(1, 1, 0, 0, ts, BackwardEuler))
    val manual = 0.5
    /** 50 manual samples, tracked or not; then the first automatic output, and the readings around it. */
    def switch(tracked: Boolean): (Double, Double, Double) =
      val (s, y, yPrev) = (0 until 50).foldLeft((rest(p), 0.0, 0.0)) { case ((s, y, _), _) =>
        val (_, stepped) = ok(pidStep(p, s, 1, y))
        (if tracked then ok(pidTrack(p, stepped, manual)) else stepped, plant(y, manual, ts), y)
      }
      (ok(pidStep(p, s, 1, y))._1, y, yPrev)
    val (u, y, yPrev) = switch(tracked = true)
    // Kp·Δ(b·r − y) + Ki·Ts·e: what any step at these readings moves by.
    assert(math.abs(u - manual) <= math.abs(y - yPrev) + ts * math.abs(1 - y) + 1e-12, s"$manual -> $u")
    val (wound, _, _) = switch(tracked = false)
    assert(wound - manual > 1, s"untracked: $wound")
  }

  // ── pidInit ──

  "pidInit" should "give the state from which the next step outputs exactly u0, in both forms and every method" in
  {
    for method <- methods; form <- List(PidForm.Positional, PidForm.Velocity) do
      val p = controller(PidParams(1.7, 0.9, 0.3, 0.07, 0.1, method, b = 0.6, c = 0.4, uMin = -10, uMax = 10, form = form))
      val s = ok(pidInit(p, 3.25, 2.0, 1.4))
      assert(close(ok(pidStep(p, s, 2.0, 1.4))._1, 3.25), s"$method, $form")
  }

  it should "decline an output outside the limits, and one a controller with no integral action cannot hold" in
  {
    val limited = controller(PidParams(1, 1, 0, 0, 0.1, BackwardEuler, uMin = 0, uMax = 1))
    assert(pidInit(limited, 2, 0, 0).isLeft)
    val proportional = controller(PidParams(2, 0, 0, 0, 0.1, BackwardEuler))
    assert(pidInit(proportional, 0.5, 1, 0).swap.exists(_.isInstanceOf[PidFailure.NotContinuous]))
    assert(pidInit(proportional, 2, 1, 0).isRight)
  }

  // ── the two forms, the limits ──

  "the velocity form" should "equal the positional form when no limit is active" in
  {
    val rs = (0 until 40).map(k => if k < 10 then 0.0 else 1.0)
    val ys = (0 until 40).map(k => 0.3 * math.cos(0.5 * k))
    for method <- methods do
      val q = PidParams(1.3, 0.8, 0.2, 0.06, 0.1, method, b = 0.7, c = 0.5)
      val positional = controller(q)
      val velocity   = controller(q.copy(form = PidForm.Velocity))
      val (a, _) = run(positional, rest(positional), rs, ys)
      val (b, _) = run(velocity, rest(velocity), rs, ys)
      a.zip(b).foreach((x, v) => assert(close(x, v, 1e-10), s"$method: $x against $v"))
  }

  "the rate limit" should "hold every move to rate*Ts, and count as saturation for anti-windup" in
  {
    val q = PidParams(5, 2, 0, 0, 0.1, BackwardEuler, rate = 1.0)
    val p = controller(q)
    val (us, s) = run(p, rest(p), Seq.fill(20)(1.0), Seq.fill(20)(0.0))
    (0.0 +: us).sliding(2).foreach(w => assert(math.abs(w(1) - w(0)) <= 0.1 + 1e-12, s"$us"))
    val back = controller(q.copy(antiWindup = AntiWindup.BackCalculation(0.2)))
    val (_, sb) = run(back, rest(back), Seq.fill(20)(1.0), Seq.fill(20)(0.0))
    assert(sb.integral < s.integral, s"integral with back-calculation ${sb.integral}, without ${s.integral}")
  }

  // ── the conversions and the declines ──

  "the ideal and series forms" should "convert to the parallel gains" in
  {
    val i = ok(PidParams.ideal(2, 4, 0.5, 10, 0.1, Tustin))
    assert(i.kp == 2 && i.ki == 0.5 && i.kd == 1 && close(i.tf, 0.05))
    val s = ok(PidParams.series(2, 4, 0.5, 10, 0.1, Tustin))
    assert(s.kp == 2.25 && s.ki == 0.5 && s.kd == 1 && close(s.tf, 0.05))
    assert(ok(PidParams.ideal(2, Double.PositiveInfinity, 0, 0, 0.1, Tustin)).ki == 0)
    assert(PidParams.ideal(2, 0, 0, 10, 0.1, Tustin).isLeft)
    assert(PidParams.ideal(2, 1, 0.5, 0, 0.1, Tustin).isLeft)
  }

  "pid" should "decline what is no controller, each with its reason" in
  {
    val good = PidParams(1, 1, 0.5, 0.05, 0.1, BackwardEuler)
    val cases = List(
      good.copy(ts = 0)                                  -> "Ts",
      good.copy(method = Zoh)                            -> "zoh",
      good.copy(kp = Double.NaN)                         -> "kp",
      good.copy(tf = 0)                                  -> "filter",
      good.copy(method = ForwardEuler)                   -> "unstable",
      good.copy(uMin = 1, uMax = 0)                      -> "uMin",
      good.copy(rate = 0)                                -> "rate",
      good.copy(antiWindup = AntiWindup.BackCalculation(0)) -> "Tt",
      good.copy(form = PidForm.Velocity, antiWindup = AntiWindup.Clamping) -> "velocity")
    for (q, word) <- cases do
      pid(q) match
        case Left(PidFailure.InvalidParameters(detail)) => assert(detail.contains(word), s"$q: $detail")
        case other                                      => fail(s"$q: expected a decline, got $other")
    // Forward Euler is stable once Ts < 2*tf.
    assert(pid(good.copy(method = ForwardEuler, tf = 0.06)).isRight)
  }

  "pidStep" should "decline a reading that is not finite" in
  {
    val p = controller(PidParams(1, 1, 0, 0, 0.1, BackwardEuler))
    assert(pidStep(p, rest(p), Double.NaN, 0).isLeft)
  }
