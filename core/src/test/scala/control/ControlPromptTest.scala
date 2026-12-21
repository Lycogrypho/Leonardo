package it.grypho.scala.leonardo
package control

import core.*
import matrix._Matrix
import parser.Parser
import org.scalatest.flatspec.AnyFlatSpec

/** F_0092: the control analysis functions at the prompt — `tfpoles`/`tfzeros` (Decision A),
 *  `isStable`/`isStableDiscrete` (Decision B), `stateSpace` and `c2d` — each a thin node over
 *  the library function, so every expectation is the library's own answer. */
class ControlPromptTest extends AnyFlatSpec:

  private val env = new Environment()
  private val s   = _Variable("s")
  private val z   = _Variable("z")

  private def parse(src: String): _Expression =
    val r = Parser.parse(src)
    assert(r.successful, s"parse failed for \"$src\": $r")
    r.get

  private def run(src: String, e: Environment = env) = parse(src).eval(e)

  "the pole and stability functions" should "work at any scale of the frequency variable (F_0121)" in
  {
    // 1e-12s² + s + 1: poles about -1e12 and -1; the s² coefficient was dropped and one was listed.
    val wide = roots(run("tfpoles(1/(1e-12*s^2 + s + 1), s)"))
    assert(wide.size == 2 && math.abs(wide(0)._1 / -999999999999.0 - 1) <= 1e-9 && math.abs(wide(1)._1 + 1) <= 1e-9, wide)
    // feedback(1e-6/(s + 1e-6), 1) = 1e-6/(s + 2e-6): the common factor (s + 1e-6) went uncancelled
    // and was reported as a pole.
    val fb = roots(run("tfpoles(feedback(1e-6/(s + 1e-6), 1, s), s)"))
    assert(fb.size == 1 && math.abs(fb(0)._1 / -2e-6 - 1) <= 1e-9, fb)
    // A plant with a slow stable pole is stable: the test was Re(p) < -1e-9, absolute.
    assert(run("isStable(1/(s + 1e-10), s)") == Right(_Bool(true)))
    assert(run("isStable(1/(s^2 + 1), s)") == Right(_Bool(false)), "an undamped pair is still not stable")
  }

  /** The real parts of a `1×n` row of roots, sorted; complex roots by their real part. */
  private def roots(r: Either[_Expression, _Value]): Vector[(Double, Double)] = r match
    case Left(m: _Matrix) if m.rows == 1 => m.elems.map {
      case c: _Complex => _Complex.parts(c).getOrElse(fail(s"not finite: $c"))
      case _Number(d)  => (d, 0.0)
      case other       => fail(s"not a root: $other")
    }.sortBy(p => (p._1, p._2))
    case other => fail(s"expected a row of roots, got $other")

  private def close(a: Double, b: Double) = math.abs(a - b) < 1e-9

  "tfpoles" should "give the poles as a row, the eigen shape" in
  {
    val ps = roots(run("tfpoles(1/((s + 1)*(s + 3)), s)"))
    assert(ps.size == 2 && close(ps(0)._1, -3) && close(ps(1)._1, -1), ps)
  }

  it should "keep a conjugate pair complex" in
  {
    val ps = roots(run("tfpoles(1/(s^2 + 1), s)"))
    assert(ps.size == 2 && ps.forall(p => close(p._1, 0) && close(math.abs(p._2), 1)), ps)
  }

  it should "answer false for provably none, the stationary/singularities convention" in
  {
    assert(run("tfpoles(s + 1, s)") == Right(_Bool(false)))
    assert(run("tfzeros(1/(s + 1), s)") == Right(_Bool(false)))
  }

  it should "agree with the library, including after cancellation" in
  {
    // feedback's uncancelled form would report spurious poles at 0 and -2.
    val g = feedback(parse("1/(s*(s+2))"), _Number(1), s)
    val viaPrompt = roots(_TfPoles(g, s).eval(env))
    val viaLibrary = poles(g, s).getOrElse(fail("no poles")).map {
      case _Number(d) => (d, 0.0); case c: _Complex => _Complex.parts(c).getOrElse((0.0, 0.0)); case v => fail(s"$v")
    }.sortBy(p => (p._1, p._2))
    assert(viaPrompt.size == viaLibrary.size)
    viaPrompt.zip(viaLibrary).foreach((a, b) => assert(close(a._1, b._1) && close(a._2, b._2), s"$a vs $b"))
  }

  it should "read a bound parameter, but never the frequency variable's own binding" in
  {
    val ps = roots(run("tfpoles(1/(s + a), s)", env.withBinding("a", _Number(2))))
    assert(ps.size == 1 && close(ps(0)._1, -2), ps)
    val withS = roots(run("tfpoles(1/(s + 1), s)", env.withBinding("s", _Number(3))))
    assert(withS.size == 1 && close(withS(0)._1, -1), withS)
  }

  "tfzeros" should "give the numerator's roots" in
  {
    val zs = roots(run("tfzeros((s + 2)/((s + 1)*(s + 3)), s)"))
    assert(zs.size == 1 && close(zs(0)._1, -2), zs)
  }

  "tfpoles and the stability predicates" should "stay as written for a non-rational G or a free coefficient, and say why" in
  {
    for src <- Seq("tfpoles(exp(-2*s)/(s + 1), s)", "tfzeros(exp(-2*s)/(s + 1), s)",
                   "isStable(1/(s^2 + a*s + 1), s)", "isStableDiscrete(1/(z - a), z)") do
      val e = parse(src)
      assert(e.eval(env) == Left(e), src)
    assert(_TfPoles(parse("exp(-2*s)/(s + 1)"), s).declineReason(env).isDefined)
  }

  "isStable" should "decide from the poles, strictly" in
  {
    assert(run("isStable(1/(s^2 + 3*s + 2), s)") == Right(_Bool(true)))
    assert(run("isStable(1/(s - 1), s)") == Right(_Bool(false)))
    assert(run("isStable(1/(s^2 + 1), s)") == Right(_Bool(false)), "marginal is not stable")
  }

  "isStableDiscrete" should "test the unit circle, not the half-plane" in
  {
    assert(run("isStableDiscrete(1/(z - 0.5), z)") == Right(_Bool(true)))
    assert(run("isStableDiscrete(1/(z - 1.5), z)") == Right(_Bool(false)))
    // The same G read as continuous is unstable: the predicates must not be interchangeable.
    assert(run("isStable(1/(z - 0.5), z)") == Right(_Bool(false)))
  }

  it should "check F_0060's acceptance at the prompt: arx2tf's pole is 0.8" in
  {
    val ps = roots(run("tfpoles(arx2tf([[0.8]], [[0.5]], 1, z), z)"))
    assert(ps.size == 1 && close(ps(0)._1, 0.8), ps)
    assert(run("isStableDiscrete(arx2tf([[0.8]], [[0.5]], 1, z), z)") == Right(_Bool(true)))
  }

  "stateSpace" should "build the 1x4 row the rest of control reads" in
  {
    parse("stateSpace([[0, 1], [-2, -3]], [[0], [1]], [[1, 0]], [[0]])") match
      case m: _Matrix => assert(m.rows == 1 && m.cols == 4)
      case other      => fail(s"unexpected: $other")
  }

  "c2d" should "discretise exactly as the library does, the method always named" in
  {
    val g = parse("1/(s + 1)")
    for (word, method) <- Seq("tustin" -> Tustin, "zoh" -> Zoh) do
      val viaPrompt  = run(s"c2d(1/(s + 1), s, z, 0.1, $word)")
      val viaLibrary = c2d(g, s, z, 0.1, method).getOrElse(fail(s"$word declined"))
      val at = env.withBinding("z", _Number(2.0))
      (viaPrompt.toExpression.eval(at), viaLibrary.eval(at)) match
        case (Right(_Number(a)), Right(_Number(b))) => assert(close(a, b), s"$word: $a vs $b")
        case other                                  => fail(s"$word: $other")
  }

  it should "decline a sample period that is not a positive number" in
  {
    for src <- Seq("c2d(1/(s + 1), s, z, 0, tustin)", "c2d(1/(s + 1), s, z, -0.1, zoh)",
                   "c2d(1/(s + 1), s, z, T, tustin)") do
      val e = parse(src)
      assert(e.eval(env) == Left(e), src)
    assert(_C2d(parse("1/(s+1)"), s, z, _Number(0), Tustin).declineReason(env).isDefined)
  }

  /** The rows `[p, ζ, ωn]` of a `damp` answer, each cell as `(re, im)`. */
  private def dampRows(r: Either[_Expression, _Value]): Vector[Vector[(Double, Double)]] = r match
    case Left(m: _Matrix) if m.cols == 3 => m.elems.map {
      case c: _Complex => _Complex.parts(c).getOrElse(fail(s"not finite: $c"))
      case _Number(d)  => (d, 0.0)
      case other       => fail(s"not a number: $other")
    }.grouped(3).toVector
    case other => fail(s"expected an n×3 matrix, got $other")

  "damp" should "give each pole with its damping ratio and natural frequency (F_0501)" in
  {
    // s² + 2s + 5: poles -1 ± 2i, ωn = √5, ζ = 1/√5; tfpoles's order, the lower half-plane first.
    val rows = dampRows(run("damp(1/(s^2 + 2*s + 5), s)"))
    assert(rows.size == 2, rows)
    assert(close(rows(0)(0)._1, -1) && close(rows(0)(0)._2, -2) && close(rows(1)(0)._2, 2), rows)
    for row <- rows do
      assert(close(row(1)._1, 1 / math.sqrt(5)) && row(1)._2 == 0.0, row)
      assert(close(row(2)._1, math.sqrt(5)) && row(2)._2 == 0.0, row)
  }

  it should "give a real pole the ratio ±1, and an undamped pair 0" in
  {
    val real = dampRows(run("damp(1/((s + 1)*(s + 3)), s)"))
    assert(real.map(_.map(_._1)) == Vector(Vector(-3.0, 1.0, 3.0), Vector(-1.0, 1.0, 1.0)), real)
    val unstable = dampRows(run("damp(1/(s - 2), s)"))
    assert(unstable.map(_.map(_._1)) == Vector(Vector(2.0, -1.0, 2.0)), unstable)
    val undamped = dampRows(run("damp(1/(s^2 + 1), s)"))
    assert(undamped.forall(r => close(r(1)._1, 0) && close(r(2)._1, 1)), undamped)
  }

  it should "answer false for no poles, and read bound parameters as tfpoles does" in
  {
    assert(run("damp(s + 1, s)") == Right(_Bool(false)))
    val bound = dampRows(run("damp(1/(s + a), s)", env.withBinding("a", _Number(2))))
    assert(bound.map(_.map(_._1)) == Vector(Vector(-2.0, 1.0, 2.0)), bound)
  }

  it should "decline a pole at the origin, whose ratio is 0/0, and a non-rational G, saying why" in
  {
    val origin = parse("damp(1/(s*(s + 1)), s)")
    assert(origin.eval(env) == Left(origin))
    assert(origin.asInstanceOf[_Damp].declineReason(env).exists(_.contains("origin")))
    val delay = parse("damp(exp(-2*s)/(s + 1), s)")
    assert(delay.eval(env) == Left(delay))
    assert(delay.asInstanceOf[_Damp].declineReason(env).isDefined)
    assert(_Damp(parse("1/(s + 1)"), s).declineReason(env).isEmpty)
  }

  "re, im, arg and abs" should "read a row of poles element by element (F_0501)" in
  {
    def cells(src: String): Vector[Double] = run(src) match
      case Right(m: _MatrixValue) => m.toVector
      case Left(m: _Matrix)       => m.elems.map { case _Number(d) => d; case o => fail(s"$src: $o") }
      case other                  => fail(s"$src: $other")
    val p = "tfpoles(1/(s^2 + 2*s + 5), s)"
    assert(cells(s"re($p)").forall(close(_, -1)))
    assert(cells(s"im($p)").map(math.round) == Vector(-2L, 2L))
    assert(cells(s"abs($p)").forall(close(_, math.sqrt(5))))
    val args = cells(s"arg($p)")   // -1 - 2i, then -1 + 2i
    assert(args.size == 2 && close(args(0), math.atan2(-2, -1)) && close(args(1), math.atan2(2, -1)), args)
  }

  "the new productions" should "round-trip, reserve their names, and leave the method words free" in
  {
    for src <- Seq("tfpoles(G, s)", "tfzeros(G, s)", "isStable(G, s)", "isStableDiscrete(G, z)",
                   "c2d(G, s, z, 0.1, zoh)", "c2d(G, s, z, 0.1, tustin)", "damp(G, s)") do
      val e = parse(src)
      assert(parse(e.toString) == e, s"$src -> $e")
    for w <- Seq("tfpoles", "tfzeros", "isStable", "isStableDiscrete", "stateSpace", "c2d", "damp") do
      assert(Parser.ReservedWords.contains(w), w)
    for w <- Seq("zoh", "tustin") do
      assert(!Parser.ReservedWords.contains(w), s"$w is a slot word")
      assert(parse(w) == _Variable(w))
  }
