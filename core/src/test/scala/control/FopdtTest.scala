package it.grypho.scala.leonardo
package control

import core.*
import scalar.*
import org.scalatest.flatspec.AnyFlatSpec


/** F_0399: FOPDT identification and the discrete FOPDT (AIACE L_0119; the fuzzy requirements' F2-05). */
class FopdtTest extends AnyFlatSpec:

  private def ok[A](x: Either[FopdtFailure, A]): A = x.fold(f => fail(s"declined: $f"), identity)

  /** A step test: `u` steps from `u0` by `du` at `tStep`; `y` is the baseline plus `du` times `response(t − tStep)`. */
  private def record(dt: Double, end: Double, tStep: Double, du: Double, y0: Double)
                    (response: Double => Double): (Vector[Double], Vector[Double], Vector[Double]) =
    val t = Vector.tabulate((end / dt).round.toInt + 1)(_ * dt)
    (t, t.map(s => y0 + (if s >= tStep then du * response(s - tStep) else 0.0)), t.map(s => if s >= tStep then 1.0 + du else 1.0))

  private def fopdtResponse(m: Fopdt)(s: Double): Double =
    if s > m.theta then m.k * (1 - math.exp(-(s - m.theta) / m.tau)) else 0.0

  private val truth = Fopdt(2, 5, 1)

  "twoPoint" should "recover a true FOPDT (2, 5, 1) to the sampling, with the unrounded constants" in
  {
    val (t, y, u) = record(0.01, 120, 5, 1.5, 3.0)(fopdtResponse(truth))
    val m = ok(fopdtFit(t, y, u, FopdtMethod.TwoPoint))
    assert(math.abs(m.k - 2) < 1e-6 && math.abs(m.tau - 5) < 1e-4 && math.abs(m.theta - 1) < 1e-4, s"$m")
  }

  "lsq" should "recover a true FOPDT (2, 5, 1), within F2-05's 1 % and far better" in
  {
    val (t, y, u) = record(0.05, 120, 5, 1.5, 3.0)(fopdtResponse(truth))
    val m = ok(fopdtFit(t, y, u, FopdtMethod.Lsq))
    assert(math.abs(m.k - 2) < 1e-4 && math.abs(m.tau - 5) < 1e-3 && math.abs(m.theta - 1) < 1e-3, s"$m")
  }

  it should "recover a plant with no dead time, (2, 5, 0), whose optimum would sit on the step sample's kink" in
  {
    val (t, y, u) = record(0.05, 120, 5, 1.5, 3.0)(fopdtResponse(Fopdt(2, 5, 0)))
    val m = ok(fopdtFit(t, y, u, FopdtMethod.Lsq))
    assert(math.abs(m.k - 2) < 1e-4 && math.abs(m.tau - 5) < 1e-3 && m.theta < 1e-3, s"$m")
  }

  "both methods on 1/(s+1)^3" should "lie near Skogestad's half rule (1, 1.5, 1.5)" in
  {
    val (t, y, u) = record(0.02, 40, 1, 1.0, 0.0)(s => 1 - math.exp(-s) * (1 + s + s * s / 2))
    for method <- List(FopdtMethod.TwoPoint, FopdtMethod.Lsq) do
      val m = ok(fopdtFit(t, y, u, method))
      info(s"$method: $m")
      // two-point reads the gain off the final value; least squares fits it with the curve, so on a plant
      // that is no FOPDT it trades gain for shape (1.0029 here), still inside F2-05's 1 %
      val gainTolerance = if method == FopdtMethod.TwoPoint then 1e-6 else 1e-2
      assert(math.abs(m.k - 1) < gainTolerance && math.abs(m.tau - 1.5) < 0.6 && math.abs(m.theta - 1.5) < 0.6, s"$method: $m")
  }

  "fopdtDiscrete" should "equal c2d(K/(tau*s + 1), zoh) at theta = 0" in
  {
    val m  = Fopdt(2, 5, 0)
    val dm = ok(fopdtDiscrete(m, 0.5))
    val (s, z) = (_Variable("s"), _Variable("z"))
    val reference = c2d(Ratio(_Number(2), Sum(Product(_Number(5), s), _Number(1))), s, z, 0.5, Zoh)
      .flatMap(coeffsOf(_, z)).getOrElse(fail("no c2d"))
    val mine = coeffsOf(dm.transfer, z).getOrElse(fail("no coefficients"))
    def monic(p: (Vector[Double], Vector[Double])) = (p._1.map(_ / p._2.last), p._2.map(_ / p._2.last))
    val ((n1, d1), (n2, d2)) = (monic(mine), monic(reference))
    assert(n1.size == n2.size && d1.size == d2.size, s"$mine against $reference")
    (n1 ++ d1).zip(n2 ++ d2).foreach((a, b) => assert(math.abs(a - b) < 1e-12, s"$mine against $reference"))
  }

  it should "step like the continuous FOPDT at the sample instants, with a fractional dead time" in
  {
    for theta <- List(0.0, 0.5, 1.37, 2.0) do
      val m  = Fopdt(2, 5, theta)
      val ts = 0.5
      val dm = ok(fopdtDiscrete(m, ts))
      val steps = 40
      val n = dm.a.rows
      val (ys, _) = dlsim(dm.a, dm.b, dm.c, dm.d, _MatrixValue(1, steps, Array.fill(steps)(1.0)), _MatrixValue(n, 1, Array.fill(n)(0.0)))
        .fold(f => fail(s"dlsim: $f"), identity)
      val expected = ok(fopdtStep(m, Vector.tabulate(steps)(_ * ts)))
      ys.toVector.zip(expected).zipWithIndex.foreach { case ((a, b), k) =>
        assert(math.abs(a - b) < 1e-12, s"theta = $theta, k = $k: $a against $b")
      }
  }

  "fopdtFit" should "decline a record that is not one step, shows no response, has not settled or is not monotone" in
  {
    val (t, y, u) = record(0.05, 60, 5, 1.0, 0.0)(fopdtResponse(truth))
    def failure(t: Vector[Double], y: Vector[Double], u: Vector[Double]) =
      fopdtFit(t, y, u, FopdtMethod.TwoPoint).swap.getOrElse(fail("expected a decline"))
    assert(failure(t, y, u.map(_ => 1.0)).isInstanceOf[FopdtFailure.NotAStep])
    assert(failure(t, y, u.updated(u.size - 1, 7.0)).isInstanceOf[FopdtFailure.NotAStep])
    assert(failure(t, y.map(_ => 4.0), u) == FopdtFailure.NoResponse)
    val (ts, ys, us) = record(0.05, 12, 5, 1.0, 0.0)(fopdtResponse(truth))
    assert(failure(ts, ys, us).isInstanceOf[FopdtFailure.NotSettled])
    val (to, yo, uo) = record(0.05, 60, 5, 1.0, 0.0)(s => 1 - math.exp(-0.3 * s) * math.cos(2 * s))
    assert(failure(to, yo, uo).isInstanceOf[FopdtFailure.NotMonotone])
  }

  it should "decline a negative dead time: a response that starts before the step" in
  {
    val (t, _, u) = record(0.05, 80, 5, 1.0, 0.0)(fopdtResponse(truth))
    val early = t.map(s => if s >= 3 then 2 * (1 - math.exp(-(s - 3) / 5)) else 0.0)
    assert(fopdtFit(t, early, u, FopdtMethod.TwoPoint).swap.exists(_.isInstanceOf[FopdtFailure.NegativeDeadTime]))
  }

  "fopdtStep and fopdtDiscrete" should "decline a model that is no FOPDT" in
  {
    assert(fopdtStep(Fopdt(1, 0, 1), Vector(1.0)).isLeft)
    assert(fopdtStep(Fopdt(1, 1, -1), Vector(1.0)).isLeft)
    assert(fopdtDiscrete(Fopdt(1, 1, 1), 0).isLeft)
  }
