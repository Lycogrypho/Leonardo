package it.grypho.scala.leonardo
package control

import core.*
import org.scalatest.flatspec.AnyFlatSpec


/** F_0403: Davison's and Penttinen and Koivo's multivariable PI (AIACE L_0123). */
class MimoPiTest extends AnyFlatSpec:

  private val env = new Environment()
  private def ok[A](x: Either[MimoPiFailure, A]): A = x.fold(f => fail(s"declined: $f"), identity)
  private def dense(rows: Int, cells: Double*): _MatrixValue = _MatrixValue(rows, cells.size / rows, cells.toArray)

  // x+ = A x + B u, y = x: a stable, coupled 2x2 first-order plant; G0 = (I - A)^-1 B
  private val a  = dense(2, 0.8, 0.0, 0.0, 0.6)
  private val b  = dense(2, 1.0, 0.5, 0.3, 1.0)
  private val c  = dense(2, 1.0, 0.0, 0.0, 1.0)
  private val g0 = dense(2, 5.0, 2.5, 0.75, 2.5)

  /** The spectral radius of the loop u = Kp e + Ki z(k+1), z(k+1) = z(k) + e(k), on state (x, z). */
  private def radius(k: MimoPiGains): Double =
    val kk = k.kp.add(k.ki)
    val top = a.add(b.multiply(kk).multiply(c).scale(-1))
    val bki = b.multiply(k.ki)
    val m = _MatrixValue(4, 4, Array.tabulate(16) { idx =>
      val (i, j) = (idx / 4, idx % 4)
      if i < 2 && j < 2 then top(i, j) else if i < 2 then bki(i, j - 2)
      else if j < 2 then -c(i - 2, j) else if i == j then 1.0 else 0.0
    })
    m.eigenDecompose.getOrElse(fail("no eigenvalues")).map {
      case z: _Complex => math.hypot(z.re, z.im)
      case _Number(x)  => math.abs(x)
      case other       => fail(s"$other")
    }.max

  /** The output after `steps` samples of tracking `r` from rest. */
  private def track(k: MimoPiGains, r: Vector[Double], steps: Int): Vector[Double] =
    (1 to steps).foldLeft((Vector(0.0, 0.0), Vector(0.0, 0.0))) { case ((x, z), _) =>
      val e  = r.zip(x).map(_ - _)
      val z1 = z.zip(e).map(_ + _)
      val u  = (0 until 2).map(i => (0 until 2).map(j => k.kp(i, j) * e(j) + k.ki(i, j) * z1(j)).sum)
      val x1 = (0 until 2).map(i => (0 until 2).map(j => a(i, j) * x(j) + b(i, j) * u(j)).sum).toVector
      (x1, z1)
    }._1

  /** The least epsilon on a geometric grid at which the loop is unstable: this plant's epsilon*. */
  private def epsilonStar(method: MimoPiMethod, delta: Double): Double =
    Iterator.iterate(1e-3)(_ * 1.02).takeWhile(_ < 100).find(e => radius(ok(mimoPi(g0, method, e, delta, env))) >= 1)
      .getOrElse(fail("no unstable epsilon below 100"))

  for (name, method) <- List("Davison" -> MimoPiMethod.Davison, "Penttinen-Koivo" -> MimoPiMethod.PenttinenKoivo(b)) do
    s"$name's PI" should "track a setpoint without offset below the plant's epsilon* and diverge above it" in
    {
      val delta = 0.05
      val star  = epsilonStar(method, delta)
      val r     = Vector(1.0, -0.5)
      val below = ok(mimoPi(g0, method, 0.5 * star, delta, env))
      assert(radius(below) < 1)
      val y = track(below, r, 3000)
      assert(y.zip(r).forall((v, w) => math.abs(v - w) < 1e-6), s"epsilon* = $star: $y")
      val above = ok(mimoPi(g0, method, 2 * star, delta, env))
      assert(radius(above) > 1)
      // diverged: past 1e3, or overflowed to infinity and NaN
      assert(track(above, r, 300).exists(v => !(math.abs(v) < 1e3)), s"epsilon* = $star")
    }

  "the gains" should "be delta and epsilon times the inverses each method names" in
  {
    val (eps, del) = (0.2, 0.05)
    val dv = ok(mimoPi(g0, MimoPiMethod.Davison, eps, del, env))
    val pk = ok(mimoPi(g0, MimoPiMethod.PenttinenKoivo(b), eps, del, env))
    def isScaledIdentity(m: _MatrixValue, k: Double) =
      (0 until 2).forall(i => (0 until 2).forall(j => math.abs(m(i, j) - (if i == j then k else 0.0)) < 1e-12))
    assert(isScaledIdentity(dv.ki.multiply(g0), eps) && isScaledIdentity(dv.kp.multiply(g0), del))
    assert(isScaledIdentity(pk.ki.multiply(g0), eps) && isScaledIdentity(pk.kp.multiply(b), del))
  }

  it should "reduce to independent PIs when G0 = CB = I" in
  {
    val id = dense(2, 1, 0, 0, 1)
    for method <- List(MimoPiMethod.Davison, MimoPiMethod.PenttinenKoivo(id)) do
      val k = ok(mimoPi(id, method, 0.3, 0.1, env))
      assert(k.kp == id.scale(0.1) && k.ki == id.scale(0.3), s"$method: $k")
  }

  "firstMarkovParameter" should "be C B of a strictly proper plant, and decline D != 0" in
  {
    assert(ok(firstMarkovParameter(b, c, dense(2, 0, 0, 0, 0))) == c.multiply(b))
    assert(firstMarkovParameter(b, c, dense(2, 0, 0.1, 0, 0)).isLeft)
    assert(firstMarkovParameter(b, dense(1, 1, 0, 0), dense(2, 0, 0, 0, 0)).isLeft)
  }

  "mimoPi" should "decline a non-positive epsilon, a negative delta, a singular or misshapen gain" in
  {
    import MimoPiFailure.*
    assert(mimoPi(g0, MimoPiMethod.Davison, 0, 0.1, env).left.exists(_.isInstanceOf[InvalidInput]))
    assert(mimoPi(g0, MimoPiMethod.Davison, 0.1, -1, env).left.exists(_.isInstanceOf[InvalidInput]))
    assert(mimoPi(dense(2, 1, 2, 2, 4), MimoPiMethod.Davison, 0.1, 0.1, env).left.exists {
      case Singular("G0", _) => true
      case _                 => false })
    assert(mimoPi(g0, MimoPiMethod.PenttinenKoivo(dense(2, 1, 2, 2, 4)), 0.1, 0.1, env).left.exists {
      case Singular("CB", _) => true
      case _                 => false })
    assert(mimoPi(g0, MimoPiMethod.PenttinenKoivo(dense(1, 1, 2)), 0.1, 0.1, env).left.exists(_.isInstanceOf[InvalidInput]))
    assert(mimoPi(dense(1, 1, 2), MimoPiMethod.Davison, 0.1, 0.1, env).left.exists(_.isInstanceOf[InvalidInput]))
    // a gain matrix in units 1e-12 is as regular as in units 1: the rank test is relative
    assert(mimoPi(g0.scale(1e-12), MimoPiMethod.Davison, 0.1, 0.1, env).isRight)
  }
