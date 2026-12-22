package it.grypho.scala.leonardo
package matrix

import core.*
import scalar.{Sum, Product, Ratio, Power}


/** Marker trait for matrix-valued AST nodes.
 *
 *  Evaluation is two-path: when both operands reduce to dense `_MatrixValue`s the
 *  dense kernels in `_MatrixValue` are used (fast path); otherwise, matrix literals
 *  combine element-wise via the `sumOf`/`productOf` helpers, and the resulting
 *  [[_Matrix]] collapses to a dense value when every element folded, or stays
 *  symbolic otherwise.
 *
 *  Dimension mismatches and non-finite results are domain errors and stay symbolic,
 *  exactly like `x/0` in `scalar.Ratio`.
 *
 *  Not every matrix-related node extends `_MatrixOperation`: [[Determinant]] and
 *  [[_MatrixIndex]] produce scalar results, so they extend `_Expression` directly
 *  to prevent the parser from treating `2 * det(A)` as a matrix scale.
 */
trait _MatrixOperation extends _Expression


/** Returns the [[_Matrix]] view of an already-evaluated operand, or `None`. */
private def asLiteral(r: Either[_Expression, _Value]): Option[_Matrix] = r match
  case Left(m: _Matrix)       => Some(m)
  case Right(v: _MatrixValue) => Some(_Matrix.fromValue(v))
  case _                      => None

/** Folds two already-reduced operands with `+`, avoiding a redundant eval pass.
 *
 *  The exact case comes first because `_Number` is a widening extractor; without it every
 *  element-wise matrix sum would drop out of the exact tier.  The
 *  reduction policy is the benchmarked default rather than the environment's, since these
 *  helpers take no `Environment` — the policy is a cost knob, never a semantic one.
 */
private def sumOf(a: _Expression, b: _Expression): _Expression = (exactly(a), exactly(b)) match
  case (x: _Rational, y: _Rational) => x.add(y, _Rational.DefaultPolicy)
  // F_0231: a surd cell, exact over one radical; otherwise left as a sum, which the matrix's own
  // evaluation answers at the working precision (no environment here to read it).
  // F_0502: an exact complex cell, exact beside an exact partner, else the `Double` complex route.
  case (x: _Value, y: _Value) if _ExactComplex.involves(x, y) =>
    _ExactComplex.add(x, y, _Rational.DefaultPolicy).orElse(_Complex.add(x, y)).getOrElse(Sum(a, b))
  case (x: _Value, y: _Value) if _Surd.involves(x, y) => _Surd.add(x, y).getOrElse(Sum(a, b))
  case (_Number(x), _Number(y))     => _Number(x + y)
  case (x: _Value, y: _Value) if isComplexPair(x, y) => _Complex.add(x, y).getOrElse(Sum(a, b))
  case _                            => Sum(a, b)

/** Whether a cell pair is complex arithmetic the `_Complex` kernels fold (F_0200): without it
 *  `i * [[1, 2]]` kept `(i * 1.0)` in every cell. */
private def isComplexPair(x: _Value, y: _Value): Boolean =
  (x.isInstanceOf[_Complex] || y.isInstanceOf[_Complex]) &&
    _Complex.parts(x).isDefined && _Complex.parts(y).isDefined

/** Folds two already-reduced operands with `*`, applying the zero short-circuit. */
private[matrix] def productOf(a: _Expression, b: _Expression): _Expression = (exactly(a), exactly(b)) match
  // An exact zero stays exact: it is the additive identity of the sums this feeds, so
  // demoting it here would make one zero entry infect a whole exact row.
  case (z: _Rational, _) if z.isZero          => z
  case (_, z: _Rational) if z.isZero          => z
  case (x: _Rational, y: _Rational)           => x.multiply(y, _Rational.DefaultPolicy)
  case (x: _Value, y: _Value) if _ExactComplex.involves(x, y) =>   // F_0502
    _ExactComplex.multiply(x, y, _Rational.DefaultPolicy).orElse(_Complex.mul(x, y)).getOrElse(Product(a, b))
  case (x: _Value, y: _Value) if _Surd.involves(x, y) => _Surd.multiply(x, y).getOrElse(Product(a, b))
  case (_Number(0.0), _) | (_, _Number(0.0))  => _Number(0)
  case (_Number(x), _Number(y))               => _Number(x * y)
  case (x: _Value, y: _Value) if isComplexPair(x, y) => _Complex.mul(x, y).getOrElse(Product(a, b))
  case _                                      => Product(a, b)

/** An exact based integer as its integer (F_0346): every cell operation of a matrix product, scale or
 *  sum folds its operands here, so `0b11 * [[1, 2]]` is exact as `0b11 * 1` already was (F_0323).  The
 *  per-site arms F_0336 added could not reach this path, which builds its cells with no `eval`. */
private def exactly(e: _Expression): _Expression = e match
  case v: _Value => _Based.unwrapExact(v)
  case other     => other

/** Collapses a combined [[_Matrix]] literal to a dense value if all elements are `_Number`s.
 *
 *  Exact elements block the collapse, for the reason given in `matrix.Exact`: the dense
 *  carrier is an `Array[Double]`, so collapsing an exact matrix would silently throw the
 *  exactness away.  Same rule as `_Matrix.eval`.
 */
private def collapse(m: _Matrix, orElse: _Expression): Either[_Expression, _Value] =
  val numbers = m.elems.collect { case _Number(d) => d }
  if m.elems.exists(_Surd.isExact) then Left(m)   // a surd blocks the collapse too (F_0231)
  else if numbers.size == m.elems.size then _MatrixValue(m.rows, m.cols, numbers.toArray).guarded(orElse)
  else Left(m)

/** Whether an unevaluated scale factor may stand for a matrix (F_0089).
 *
 *  [[MatScale]] distributes a symbolic factor over the cells — right for a free scalar such as
 *  `x * [[1, 2]]`, a **wrong answer** for an unreduced `Product` of two matrices, which an exact
 *  matrix substituted for a name used to produce: `A * B * transpose(B)` came back as B with
 *  `(A*B)` in its cells. A factor is matrix-valued when a matrix node sits in an arithmetic
 *  position; a function, `det` or `at` of one is scalar and stops the search. A free name is
 *  **not** treated as a matrix here: scaling by it is the documented reading (issue 1.2).
 */
private def mayBeMatrix(e: _Expression): Boolean = e match
  case _: _MatrixShaped | _: _MatrixOperation | _: _MatrixValue => true
  case Sum(a, b)     => mayBeMatrix(a) || mayBeMatrix(b)
  case Product(a, b) => mayBeMatrix(a) || mayBeMatrix(b)
  case Ratio(a, b)   => mayBeMatrix(a) || mayBeMatrix(b)
  case p: Power      => p.children.headOption.exists(mayBeMatrix)   // the base
  case _             => false

/** Whether an evaluated operand is a real scalar — a `_Number` **or** an exact `_Rational`.
 *
 *  A type test on `_Number` alone would miss the exact case and leave `2 * A` symbolic in
 *  exact mode; the widening extractor covers both.
 */
private def isScalarValue(r: Either[_Expression, _Value]): Boolean =
  r.exists { case _Number(_) => true; case _ => false }


/** The largest dense dimension any limit can allow: past it `rows * cols` overflows an `Int`,
 *  the array's own size type, so a raised [[core.Limit.MaxDenseDim]] is honoured up to here. */
private val DenseDimCeiling = 46340

/** Returns `true` when `d` is a valid dense dimension for `eye`/`zeros`/`ones`: a positive
 *  integer at most the environment's [[core.Limit.MaxDenseDim]] (default 4096, whose square of
 *  doubles is ~128 MB) and at most [[DenseDimCeiling]]. Above it a constructor stays symbolic. */
private def validDenseDim(d: Double, env: Environment): Boolean =
  d >= 1.0 && d == d.toLong && d <= math.min(env.limits(Limit.MaxDenseDim), DenseDimCeiling.toLong)

/** A constructor's matrix, its cells in the tier of its dimensions (F_0163).
 *
 *  The cells are constants the constructor invents, so the numeric tier rule applies: from exact
 *  dimensions — exact mode — they are exact, the symbolic carrier exact matrices already use, and
 *  `A - 2*eye(3)` no longer demotes an exact `A`.  Past the environment's `Limit.MaxMatrixCells`
 *  the dense carrier is used instead, since a million rationals is a cost nobody asked for to
 *  spell zeros.  Inexact dimensions give the dense carrier exactly as before.
 *
 *  @param rows  the row count
 *  @param cols  the column count
 *  @param exact whether a dimension was exact
 *  @param env   supplies the cell budget
 *  @param cell  the integer at `(i, j)`
 *  @return the matrix, exact or dense
 */
private def constructed(rows: Int, cols: Int, exact: Boolean, env: Environment)
                       (cell: (Int, Int) => Int): Either[_Expression, _Value] =
  if exact && rows.toLong * cols <= env.limits(Limit.MaxMatrixCells) then
    Left(_Matrix(rows, cols, Vector.tabulate(rows * cols)(i => _Rational(cell(i / cols, i % cols)): _Expression)))
  else Right(_MatrixValue(rows, cols, Array.tabulate(rows * cols)(i => cell(i / cols, i % cols).toDouble)))

/** Returns the `(rows-1) x (cols-1)` minor of `m` with row `si` and column `sj` removed. */
private def minorOf(m: _Matrix, si: Int, sj: Int): _Matrix =
  val elems =
    for i <- 0 until m.rows if i != si; j <- 0 until m.cols if j != sj yield m(i, j)
  _Matrix(m.rows - 1, m.cols - 1, elems.toVector)

/** Returns the determinant of a symbolic square matrix by Laplace expansion along the first row.
 *  Concrete element pairs are folded immediately via `sumOf`/`productOf`.
 *  The 1x1 base case returns the single element directly.  The cofactor sign is built in the
 *  tier of the whole matrix (F_0169), decided once: a minor need not hold the exact cell.
 */
private def symbolicDet(m: _Matrix): _Expression = symbolicDetSigned(m, _Rational.literalLike(-1, m))

/** [[symbolicDet]] with the sign `minusOne` fixed by the caller. */
private def symbolicDetSigned(m: _Matrix, minusOne: _Expression): _Expression =
  if m.rows == 1 then m(0, 0)
  else
    (0 until m.cols).map { j =>
      val term = productOf(m(0, j), symbolicDetSigned(minorOf(m, 0, j), minusOne))
      if j % 2 == 0 then term else productOf(minusOne, term)
    }.reduce(sumOf)

/** Returns the inverse of a symbolic square matrix as `adjugate / determinant`, or `None`.
 *  The 1x1 case is special-cased (a 0x0 minor is not a valid [[_Matrix]]).
 *  Returns `None` when the matrix is non-square or above `maxDim`, the environment's
 *  [[core.Limit.MaxSymbolicDim]] (default 6: the expansion has `n!` terms).
 */
private def symbolicInverse(m: _Matrix, maxDim: Long): Option[_Matrix] =
  val minusOne = _Rational.literalLike(-1, m)
  if m.rows != m.cols || m.rows > maxDim then None
  else if m.rows == 1 then Some(_Matrix(1, 1, Vector(Ratio(_Rational.literalLike(1, m), m(0, 0)))))
  else
    val d = symbolicDetSigned(m, minusOne)
    val elems =
      for i <- 0 until m.rows; j <- 0 until m.cols yield
        val cof  = symbolicDetSigned(minorOf(m, j, i), minusOne)
        val signed = if (i + j) % 2 == 0 then cof else productOf(minusOne, cof)
        Ratio(signed, d)
    Some(_Matrix(m.rows, m.cols, elems.toVector))


/** Shared product reduction used by both [[MatProduct]] and [[MatScale]].
 *
 *  Parse-time dispatch cannot always distinguish scalars from matrices (a bare
 *  variable may be bound to a `_MatrixValue` only at eval time), so both nodes
 *  route through here: matrix-matrix multiplies, a `_Number` on either side
 *  scales, and anything else stays symbolic as a [[MatProduct]].
 *
 *  @param ra     the already-evaluated left operand
 *  @param rb     the already-evaluated right operand
 *  @param orElse the fallback symbolic node when no rule fires
 *  @return the reduced result, or `Left(orElse)` on dimension mismatch / unknown types
 */
private def reduceProduct(ra: Either[_Expression, _Value], rb: Either[_Expression, _Value],
                          orElse: _Expression): Either[_Expression, _Value] =
  (ra, rb) match
    case (Right(x: _MatrixValue), Right(y: _MatrixValue)) =>
      if x.cols == y.rows then x.multiply(y).guarded(orElse) else Left(orElse)
    case (Right(_Number(s)), Right(mv: _MatrixValue)) => mv.scale(s).guarded(orElse)
    case (Right(mv: _MatrixValue), Right(_Number(s))) => mv.scale(s).guarded(orElse)
    // A named constant under `exact on` (F_0408): a dense matrix is scaled by its `Double`, as it is inexact anyway.
    case (r, Right(mv: _MatrixValue)) if closedConstant(r).isDefined =>
      realReading(r).map(s => mv.scale(s).guarded(orElse)).getOrElse(Left(orElse))
    case (Right(mv: _MatrixValue), r) if closedConstant(r).isDefined =>
      realReading(r).map(s => mv.scale(s).guarded(orElse)).getOrElse(Left(orElse))
    case _ => (asLiteral(ra), asLiteral(rb)) match
      case (Some(x), Some(y)) if x.cols == y.rows =>
        val elems =
          for i <- 0 until x.rows; j <- 0 until y.cols yield
            (0 until x.cols).map(k => productOf(x(i, k), y(k, j))).reduce(sumOf)
        collapse(_Matrix(x.rows, y.cols, elems.toVector), orElse)
      case (Some(_), Some(_)) => Left(orElse)   // dimension mismatch
      case (Some(lit), None) if isScalarValue(rb) || closedConstant(rb).isDefined =>   // the symbol kept, F_0408
        collapse(_Matrix(lit.rows, lit.cols, lit.elems.map(productOf(_, rb.toExpression))), orElse)
      case (None, Some(lit)) if isScalarValue(ra) || closedConstant(ra).isDefined =>
        collapse(_Matrix(lit.rows, lit.cols, lit.elems.map(productOf(ra.toExpression, _))), orElse)
      case _ => Left(MatProduct(ra.toExpression, rb.toExpression))


/** Scale-relative tolerance for the Jordan invertibility test. */
private val JordanRelTol = 1e-8

/** Returns the product of the Euclidean norms of the columns of `m` (Hadamard bound factor).
 *
 *  Used as the scale reference in [[isJordanInvertible]]: dividing `|det(m)|` by this
 *  value gives a scale-independent ratio in `[0, 1]`.
 *
 *  @param m the matrix whose column norm product to compute
 *  @return product of `||col_j||_2` over all columns `j`
 */
private def columnNormProduct(m: _MatrixValue): Double =
  (0 until m.cols).foldLeft(1.0) { (prod, j) =>
    prod * math.sqrt((0 until m.rows).foldLeft(0.0)((s, i) => s + m(i, j) * m(i, j)))
  }

/** Scale-relative invertibility test for the Jordan eigenvector matrix.
 *
 *  Tests `|det(v)| > JordanRelTol * product-of-column-norms` rather than an absolute
 *  threshold, making the test independent of the eigenvectors' overall magnitude.
 *  An absolute `|det| < tol` test would wrongly flag a well-conditioned but
 *  small-magnitude `V` as singular (and pass a badly scaled one).
 *
 *  @param v the candidate eigenvector matrix (must be square)
 *  @return `true` when `v` passes the scale-relative invertibility test
 */
private[matrix] def isJordanInvertible(v: _MatrixValue): Boolean =
  v.determinant match
    case Some(det) => math.abs(det) > JordanRelTol * columnNormProduct(v)
    case None      => false   // non-square -- cannot be an invertible P

/** Builds the `(V, D)` pair from `_MatrixValue.spectralDecompose` output.
 *
 *  `V` is `n x n` with column `j` = eigenvector `j` (column-major layout stored
 *  row-major).  `D` is `n x n` diagonal with eigenvalue `j` on the diagonal.
 *  Both use [[_Matrix]] so they can hold `_Complex` elements.
 *
 *  @param mv the square dense matrix to decompose
 *  @return `Some((V, D))` on success; `None` when `spectralDecompose` fails
 */
private def buildVD(mv: _MatrixValue): Option[(_Matrix, _Matrix)] =
  mv.spectralDecompose.map { case (cols, eigs) =>
    val n = mv.rows
    // V[i,j] = cols(j)(i)
    val vElems = for i <- 0 until n; j <- 0 until n yield cols(j)(i)
    val vMat   = _Matrix(n, n, vElems.toVector)
    // D[i,j] = eigs(i) when i==j else _Number(0)
    val dElems = for i <- 0 until n; j <- 0 until n yield
      if i == j then eigs(i): _Expression else _Number(0.0)
    val dMat   = _Matrix(n, n, dElems.toVector)
    (vMat, dMat)
  }

/** `|det(v)| / ∏‖colⱼ‖` of a square matrix of real or complex cells, by Gaussian elimination
 *  with partial pivoting over the complex numbers: the scale-free ratio [[isJordanInvertible]]
 *  tests, for a `V` with complex eigenvectors.
 *
 *  @param v the square matrix, every cell a `_Number` or a `_Complex`
 *  @return the ratio in `[0, 1]`, or `None` when a cell is neither
 */
private def complexDetRatio(v: _Matrix): Option[Double] =
  val n = v.rows
  val parts = v.elems.map {
    case c: _Complex   => Some((c.re, c.im))
    case c: _ExactComplex => _Complex.parts(c)   // F_0502: read as a Double, as the kernel is
    case _Number(d)    => Some((d, 0.0))
    case _             => None
  }
  Option.when(parts.forall(_.isDefined) && n == v.cols) {
    val re = parts.map(_.fold(0.0)(_._1)).toArray
    val im = parts.map(_.fold(0.0)(_._2)).toArray
    val norms = (0 until n).map(j => math.sqrt((0 until n).map(i => re(i*n+j)*re(i*n+j) + im(i*n+j)*im(i*n+j)).sum))
    var logDet = 0.0
    var singular = false
    var c = 0
    while c < n && !singular do
      val p = (c until n).maxBy(r => math.hypot(re(r*n+c), im(r*n+c)))
      val pm = math.hypot(re(p*n+c), im(p*n+c))
      if pm == 0.0 then singular = true
      else
        if p != c then
          for k <- 0 until n do
            val (tr, ti) = (re(c*n+k), im(c*n+k))
            re(c*n+k) = re(p*n+k); im(c*n+k) = im(p*n+k); re(p*n+k) = tr; im(p*n+k) = ti
        logDet += math.log(pm)
        val (pr, pi) = (re(c*n+c), im(c*n+c))
        for r <- c + 1 until n do
          // f = a(r, c) / pivot
          val (ar, ai) = (re(r*n+c), im(r*n+c))
          val fr = (ar*pr + ai*pi) / (pm*pm)
          val fi = (ai*pr - ar*pi) / (pm*pm)
          for k <- c until n do
            re(r*n+k) -= fr*re(c*n+k) - fi*im(c*n+k)
            im(r*n+k) -= fr*im(c*n+k) + fi*re(c*n+k)
        c += 1
    val scale = norms.map(math.log).sum
    if singular || norms.contains(0.0) then 0.0 else math.exp(logDet - scale)
  }

/** [[buildVD]] kept only when `V` is a basis: the one test `eig` and `jordan` share.
 *
 *  A **defective** matrix has fewer independent eigenvectors than columns, and the null-space
 *  step then returns one direction twice: `eig([[1, 1], [-1, 3]])` answered a `V` with two equal
 *  columns, for which `A V = V D` holds and which is no decomposition (found by LA 06).  A
 *  defective root may also come out of the QR iteration as a complex pair `λ ± 3·10⁻⁸i`, with
 *  nearly equal complex eigenvectors, so a complex `V` is tested too: the relative determinant
 *  is `5.3·10⁻⁹` for Austin's defective 3×3 of Activity 4.2.18(d), against `5·10⁻⁷` for the
 *  diagonalizable `[[1, 2], [0, 1.000001]]`, either side of `JordanRelTol`.
 *
 *  @param mv the square dense matrix to decompose
 *  @return `Some((V, D))` with `V` invertible; `None` when the decomposition fails or is defective
 */
private def diagonalisingVD(mv: _MatrixValue): Option[(_Matrix, _Matrix)] =
  buildVD(mv).filter { case (v, _) =>
    val reals = v.elems.collect { case _Number(d) => d }
    if reals.size == v.elems.size then isJordanInvertible(_MatrixValue(v.rows, v.cols, reals.toArray))
    else complexDetRatio(v).exists(_ > JordanRelTol)
  }.map(sortedVD)

/** `V` and `D` with the eigenvalues in `core.rootOrder` and `V`'s columns permuted alongside
 *  (F_0230), so `eig`, `jordan` and `eigen` list one matrix's eigenvalues the same way.  A
 *  diagonal entry that is not a value keeps its place at the end. */
private def sortedVD(vd: (_Matrix, _Matrix)): (_Matrix, _Matrix) =
  val (v, d) = vd
  val n      = d.rows
  val order  = (0 until n).sortBy(i => d(i, i) match
    case x: _Value => rootOrder(x)
    case _         => (Double.MaxValue, Double.MaxValue))
  val vs     = Vector.tabulate(v.rows, v.cols)((i, j) => v(i, order(j))).flatten
  // Off the diagonal every cell is the same zero, so it stays where it is.
  val ds     = Vector.tabulate(n, n)((i, j) => if i == j then d(order(i), order(i)) else d(i, j)).flatten
  (_Matrix(v.rows, v.cols, vs), _Matrix(n, n, ds))


/** Element-wise matrix addition: `(A + B)_ij = A_ij + B_ij`.
 *
 *  Marked `_ElementWise` because addition is linear: `d/dx (A + B) = dA/dx + dB/dx`.
 *  [[MatProduct]] and [[MatScale]] are NOT marked -- they need product rules.
 *
 *  @param a left matrix operand
 *  @param b right matrix operand
 */
case class MatSum(a: _Expression, b: _Expression) extends _MatrixOperation, _ElementWise, _MatrixSumShaped:
  override def left: _Expression  = a
  override def right: _Expression = b
  override def toString: String = s"($a + $b)"
  override def children: List[_Expression] = List(a, b)
  override def rebuild(c: List[_Expression]): _Expression = MatSum(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (a.eval(env), b.eval(env)) match
      case (Right(x: _MatrixValue), Right(y: _MatrixValue)) =>
        if x.rows == y.rows && x.cols == y.cols then x.add(y).guarded(this) else Left(this)
      case (ra, rb) => (asLiteral(ra), asLiteral(rb)) match
        case (Some(x), Some(y)) if x.rows == y.rows && x.cols == y.cols =>
          collapse(_Matrix(x.rows, x.cols, x.elems.zip(y.elems).map((p, q) => sumOf(p, q))), this)
        case (Some(_), Some(_)) => Left(this)   // dimension mismatch
        case _                  => Left(MatSum(ra.toExpression, rb.toExpression))


/** Matrix product: `(A * B)_ij = sum_k A_ik * B_kj`, for `A: r x n` and `B: n x c`.
 *
 *  A `_Number` operand scales instead of multiplying -- the parser builds
 *  `MatProduct(M, y)` for `M * y` with a non-literal `y`, because `y` may be
 *  either a scalar or a matrix at eval time (variable bound to `_MatrixValue`).
 *  Both cases are resolved by [[reduceProduct]] at eval time.
 *
 *  @param a left operand (matrix or scalar)
 *  @param b right operand (matrix or scalar)
 */
case class MatProduct(a: _Expression, b: _Expression) extends _MatrixOperation, _MatrixProductShaped:
  override def left: _Expression  = a
  override def right: _Expression = b
  override def toString: String = s"($a * $b)"
  override def children: List[_Expression] = List(a, b)
  override def rebuild(c: List[_Expression]): _Expression = MatProduct(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    reduceProduct(a.eval(env), b.eval(env), this)


/** Scalar multiple: `(k * A)_ij = k * A_ij`, where `k` is any scalar expression.
 *
 *  When `k` turns out to be matrix-valued at eval time (a variable bound to a
 *  `_MatrixValue`, or a scalar `Product` that reduced to one), the node is really
 *  a matrix product `k * m` and is reduced as such via [[reduceProduct]], preserving
 *  operand order (matrix products are not commutative in general).
 *
 *  @param k the scalar multiplier
 *  @param m the matrix operand
 */
case class MatScale(k: _Expression, m: _Expression) extends _MatrixOperation:
  override def toString: String = s"($k * $m)"
  override def children: List[_Expression] = List(k, m)
  override def rebuild(c: List[_Expression]): _Expression = MatScale(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (k.eval(env), m.eval(env)) match
      case (Right(_Number(s)), Right(mv: _MatrixValue)) => mv.scale(s).guarded(this)
      case (rk, rm) if asLiteral(rk).isDefined          => reduceProduct(rk, rm, this)
      case (rk, rm) if closedConstant(rk).isDefined     => reduceProduct(rk, rm, this)   // F_0408
      case (rk, rm) => asLiteral(rm) match
        case Some(lit) if !mayBeMatrix(rk.toExpression) =>
          collapse(_Matrix(lit.rows, lit.cols, lit.elems.map(productOf(rk.toExpression, _))), this)
        case _ => Left(MatScale(rk.toExpression, rm.toExpression))


/** Matrix transpose: `(A^T)_ij = A_ji`.
 *
 *  Marked `_ElementWise` because transposition is linear and element-independent:
 *  `d/dx (A^T) = (dA/dx)^T`.
 *
 *  @param m the matrix to transpose
 */
case class Transpose(m: _Expression) extends _MatrixOperation, _ElementWise:
  override def toString: String = s"transpose($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = Transpose(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    m.eval(env) match
      case Right(mv: _MatrixValue) => Right(mv.transpose)
      case r => asLiteral(r) match
        case Some(lit) =>
          val elems = for j <- 0 until lit.cols; i <- 0 until lit.rows yield lit(i, j)
          collapse(_Matrix(lit.cols, lit.rows, elems.toVector), this)
        case None => Left(Transpose(r.toExpression))


/** Determinant of a matrix: `det(A)` -- a SCALAR result.
 *
 *  Deliberately does NOT extend `_MatrixOperation` (and `isMatrixShaped` must not
 *  match it), so `2 * det(A)` builds a scalar `Product`, not a matrix scale --
 *  the same design as [[_MatrixIndex]].
 *
 *  `eval` reduces the operand: a dense value uses the O(n^3) `_MatrixValue.determinant`
 *  kernel; a symbolic square matrix expands by cofactors (capped at `MaxSymbolicDim`);
 *  non-square or over-cap operands stay symbolic.
 *
 *  @param m the matrix expression whose determinant to compute
 */
case class Determinant(m: _Expression) extends _Expression:
  override def toString: String = s"det($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = Determinant(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    m.eval(env) match
      case Right(mv: _MatrixValue) =>
        mv.determinant.map(d => _Number(d)).toRight(this)
      case r => asLiteral(r) match
        // Exact entries go to Gaussian elimination, not the cofactor expansion: O(n^3)
        // rather than O(n!), so this path carries no dimension cap.
        // F_0231 Decision B: over Q, or over Q(√d) when the surds share one radical.
        case Some(lit) if lit.rows == lit.cols && lit.elems.forall(_Surd.isExact) =>
          overExactField(lit.elems, env.workingPrecision, env.rationalPolicy, ExactBudget.of(env.limits))(
            [T] => (f: ExactField[T], c: Vector[T]) => f.toValue(fieldDeterminant(f, c, lit.rows))
          ).toRight(this)
        case Some(lit) if lit.rows == lit.cols && lit.rows <= env.limits(Limit.MaxSymbolicDim) =>
          symbolicDet(lit).eval(env)
        case Some(_) => Left(this)   // non-square or over the cofactor cap
        case None    => Left(Determinant(r.toExpression))


/** Matrix inverse: `inv(A)`.
 *
 *  Result is a matrix, so this extends `_MatrixOperation` and `isMatrixShaped`
 *  matches it.  `eval` reduces the operand: a dense value uses the Gauss-Jordan
 *  `_MatrixValue.inverse` kernel (`None` -> singular or non-square -> stays symbolic,
 *  like `x/0` in scalar division); a symbolic square matrix builds adjugate/det
 *  (capped at `MaxSymbolicDim`) and reduces element-wise.
 *
 *  @param m the matrix expression to invert
 */
case class Inverse(m: _Expression) extends _MatrixOperation:
  override def toString: String = s"inv($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = Inverse(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    m.eval(env) match
      case Right(mv: _MatrixValue) =>
        mv.inverse.map(_.guarded(this)).getOrElse(Left(this))
      case r => asLiteral(r) match
        // Exact entries: Gauss-Jordan over the rationals, uncapped, singular -> symbolic
        // (the same rule the dense kernel follows).
        case Some(lit) if lit.rows == lit.cols && lit.elems.forall(_Surd.isExact) =>
          overExactField(lit.elems, env.workingPrecision, env.rationalPolicy, ExactBudget.of(env.limits))(
            [T] => (f: ExactField[T], c: Vector[T]) => fieldInverse(f, c, lit.rows).map(_.map(f.toValue))
          ).flatten match
            case Some(inv) => Left(_Matrix(lit.rows, lit.cols, inv.map(x => x: _Expression)))
            case None      => Left(Inverse(r.toExpression))
        case Some(lit) => symbolicInverse(lit, env.limits(Limit.MaxSymbolicDim)) match
          case Some(inv) => inv.eval(env)
          case None      => Left(Inverse(r.toExpression))
        case None => Left(Inverse(r.toExpression))


/** Identity matrix: `eye(n)` -- an `n x n` matrix with `1`s on the diagonal.
 *
 *  Extends `_MatrixOperation` so `isMatrixShaped` picks it up and the parser routes
 *  `eye(3) + M` to [[MatSum]] rather than `Sum`.  Non-integer, non-positive, or
 *  over-`MaxDenseDim` arguments stay symbolic.
 *
 *  @param n the dimension expression (must reduce to a positive integer at most `MaxDenseDim`)
 */
case class IdentityMatrix(n: _Expression) extends _MatrixOperation:
  override def toString: String = s"eye($n)"
  override def children: List[_Expression] = List(n)
  override def rebuild(c: List[_Expression]): _Expression = IdentityMatrix(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    n.eval(env) match
      // a dimension is whole, or the reading of a whole one (F_0394: `eye(2 + 1/10^20)` was the identity)
      case Right(v @ _Number(_)) => wholeValue(n, v, env).filter(validDenseDim(_, env)) match
        case Some(d) => constructed(d.toInt, d.toInt, v.isInstanceOf[_Rational], env)((i, j) => if i == j then 1 else 0)
        case None    => Left(this)    // non-integer, non-positive, or over MaxDenseDim
      case Left(expr) => Left(IdentityMatrix(expr))
      case _          => Left(this)


/** Zero matrix: `zeros(rows, cols)` -- a `rows x cols` matrix of zeros.
 *
 *  `zeros(n)` in the grammar is shorthand for `zeros(n, n)` (square zero matrix);
 *  the parser handles the one-argument form.  Non-integer, non-positive, or
 *  over-`MaxDenseDim` arguments stay symbolic.
 *
 *  @param nRows number-of-rows expression
 *  @param nCols number-of-columns expression
 */
case class ZeroMatrix(nRows: _Expression, nCols: _Expression) extends _MatrixOperation:
  override def toString: String = s"zeros($nRows, $nCols)"
  override def children: List[_Expression] = List(nRows, nCols)
  override def rebuild(c: List[_Expression]): _Expression = ZeroMatrix(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (nRows.eval(env), nCols.eval(env)) match
      case (Right(a @ _Number(_)), Right(b @ _Number(_)))
        if wholeValue(nRows, a, env).exists(validDenseDim(_, env)) && wholeValue(nCols, b, env).exists(validDenseDim(_, env)) =>
        val (r, c) = (wholeValue(nRows, a, env).getOrElse(0.0), wholeValue(nCols, b, env).getOrElse(0.0))
        constructed(r.toInt, c.toInt, a.isInstanceOf[_Rational] || b.isInstanceOf[_Rational], env)((_, _) => 0)
      case (rr, rc) => Left(ZeroMatrix(rr.toExpression, rc.toExpression))


/** All-ones matrix: `ones(rows, cols)`, and `ones(n)` for the square one (F_0055).
 *
 *  The [[ZeroMatrix]] template exactly, so the two constructors cannot disagree about what a
 *  valid dimension is: non-integer, non-positive or over-`MaxDenseDim` arguments stay symbolic.
 *
 *  @param nRows number-of-rows expression
 *  @param nCols number-of-columns expression
 */
case class _Ones(nRows: _Expression, nCols: _Expression) extends _MatrixOperation:
  override def toString: String = s"ones($nRows, $nCols)"
  override def children: List[_Expression] = List(nRows, nCols)
  override def rebuild(c: List[_Expression]): _Expression = _Ones(c.head, c(1))

  override def eval(env: Environment): Either[_Expression, _Value] =
    (nRows.eval(env), nCols.eval(env)) match
      case (Right(a @ _Number(_)), Right(b @ _Number(_)))
        if wholeValue(nRows, a, env).exists(validDenseDim(_, env)) && wholeValue(nCols, b, env).exists(validDenseDim(_, env)) =>
        val (r, c) = (wholeValue(nRows, a, env).getOrElse(0.0), wholeValue(nCols, b, env).getOrElse(0.0))
        constructed(r.toInt, c.toInt, a.isInstanceOf[_Rational] || b.isInstanceOf[_Rational], env)((_, _) => 1)
      case (rr, rc) => Left(_Ones(rr.toExpression, rc.toExpression))


/** The operand of a decomposition as a **dense** matrix, demoting exact entries.
 *
 *  `lu`, `qr`, `eigen`, `eig` and `jordan` are iterative `Double` algorithms — QR iteration,
 *  Gram–Schmidt — so they cannot be exact whatever their input.  An
 *  exactly-written matrix stays a symbolic `_Matrix` rather than collapsing, which would
 *  otherwise make every one of them silently stop working in exact mode.  Demoting here
 *  keeps the feature and is honest about what these kernels can deliver.
 *
 *  @param r the evaluated operand
 *  @return the dense matrix, or `None` when the operand is not a matrix of real numbers
 */
private def denseOperand(r: Either[_Expression, _Value]): Option[_MatrixValue] = r match
  case Right(mv: _MatrixValue) => Some(mv)
  case Left(lit: _Matrix)      => denseOf(lit)
  case _                       => None

/** A decomposition node's evaluation: `answer` on the dense operand; else the node rebuilt over
 *  the operand when it stayed symbolic, or `self`.  The operand is read **once** (F_0212): six
 *  nodes called [[denseOperand]] in a guard and again in the body, demoting an exact matrix
 *  twice.
 *  @param r       the evaluated operand
 *  @param self    the node, for a refusal
 *  @param rebuild the node over a symbolic operand
 *  @param answer  the kernel's answer on the dense operand
 *  @return the evaluation */
private def withDense(r: Either[_Expression, _Value], self: _Expression, rebuild: _Expression => _Expression)
                     (answer: _MatrixValue => Option[Either[_Expression, _Value]]): Either[_Expression, _Value] =
  denseOperand(r) match
    case Some(mv) => answer(mv).getOrElse(Left(self))
    case None => r match
      case Left(expr) => Left(rebuild(expr))
      case _          => Left(self)

/** Why a decomposition's evaluated operand cannot be read as a real matrix (F_0405): it is a value
 *  that is not a matrix, it is not square when `square` is asked for, or a cell is complex or did
 *  not evaluate to a number (the first, by position; a closed cell holding a named constant, which
 *  stays a symbol under `exact on`, is a number here, as `cellsOf` reads it, F_0404).  `None` when it can be read, and when it is not yet known to be a
 *  matrix at all -- a free name may still be bound to one (issue 1.2).
 *
 *  @param r      the evaluated operand
 *  @param square whether the decomposition needs a square matrix
 *  @return the reason */
private def operandDecline(r: Either[_Expression, _Value], square: Boolean): Option[String] =
  def notSquare(rows: Int, cols: Int) = Option.when(square && rows != cols)(s"a $rows×$cols matrix is not square")
  r match
    case Right(mv: _MatrixValue) => notSquare(mv.rows, mv.cols)
    case Left(lit: _Matrix) =>
      notSquare(lit.rows, lit.cols).orElse {
        // A closed cell holding a named constant is a number to every reader (F_0404).
        val k = lit.elems.indexWhere { case _Number(_) => false; case c => doubleReading(c).isEmpty }
        Option.when(k >= 0) {
          val at = s"entry (${k / lit.cols + 1}, ${k % lit.cols + 1})"
          lit.elems(k) match
            case c @ (_: _Complex | _: _ExactComplex) => s"$at, $c, is complex: the decomposition is over the real numbers"
            case c           => s"$at, $c, did not evaluate to a number"
        }
      }
    case Right(v) => Some(s"its argument, $v, is not a matrix")
    case Left(_)  => None

/** The eigenvalue kernel's refusal of a square real matrix, in words. */
private def eigenDecline(mv: _MatrixValue): String =
  if !mv.toVector.forall(_.isFinite) then "an entry is not finite"
  else "the QR iteration did not converge (60 iterations for one eigenvalue)"

/** What `eig` and the numeric `jordan` say when the eigenvalues were found but the eigenvectors do
 *  not form a basis. */
private val DefectiveDecline =
  "the eigenvectors do not form a basis: the matrix is defective (or nearly so), so it has no A·V = V·D"


/** LU decomposition: `lu(A)` -- returns `[[L, U, P]]` where `P * A = L * U`.
 *
 *  `L` is unit lower triangular, `U` is upper triangular, `P` is the permutation
 *  matrix.  An **exact** square operand is factored over its field, singular included (F_0226,
 *  F_0231); a dense one by the `Double` kernel, which declines a singular matrix (a zero pivot).
 *  A non-square or symbolic operand stays unevaluated, and [[declineReason]] says why (F_0405).
 *
 *  The result is `Left(_Matrix(1, 3, ...))` because a matrix of matrices is not a
 *  `_Value`; individual factors are accessible via `at(result, 1, k)`.
 *
 *  @param m the matrix expression to decompose
 */
case class _LUDecomposition(m: _Expression) extends _Expression:
  override def toString: String = s"lu($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _LUDecomposition(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val r = m.eval(env)
    r match
      case Left(lit: _Matrix) if exactSquare(lit) =>
        Left(exactLu(lit, env).getOrElse(this))
      // F_0404 Decision A1: a matrix holding a named constant is factored symbolically, π kept on
      // the page; past MaxSymbolicDim its reading is factored numerically below, as exact off does.
      case Left(lit: _Matrix) if closedSymbolic(lit) && lit.rows <= env.limits(Limit.MaxSymbolicDim) =>
        Left(closedLu(lit, env))
      case _ =>
        withDense(r, this, _LUDecomposition(_))(
          _.luDecompose.map((l, u, p) => Left(_Matrix(1, 3, Vector(l, u, p)))))

  /** Why `lu` stays unevaluated, or `None` when it answers or its operand is not yet a matrix (F_0405).
   *
   *  Not square, a cell that is not a real number, an exact factorisation stopped by the exact
   *  budgets, or a singular dense matrix -- which the `Double` kernel declines (a zero pivot, pinned
   *  by `MatrixDecompositionTest`) while the same matrix written exactly is factored.  The exact case
   *  runs the factorisation again, on the decline path only (the `minimize` arrangement).
   *
   *  @param env the bindings
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    val r = m.eval(env)
    operandDecline(r, square = true).orElse(r match
      case Left(lit: _Matrix) if exactSquare(lit) =>
        Option.when(exactLu(lit, env).isEmpty)(
          "the exact factorisation passed the exact-arithmetic budgets (Limit.MaxExactOperandBits / MaxExactReductionWork)")
      case _ =>
        denseOperand(r).filter(_.luDecompose.isEmpty).map(_ =>
          "the matrix is singular (a zero pivot), which the floating-point factorisation does not handle; " +
            "a matrix written with exact on is factored exactly, singular or not"))

  /** A square literal of exact cells: the operand the exact factorisation takes. */
  private def exactSquare(lit: _Matrix): Boolean = lit.rows == lit.cols && lit.elems.forall(_Surd.isExact)

  /** F_0226: an exact square operand factored over the rationals, singular included; F_0231 Decision B:
   *  over Q(√d) as over Q.  `None` past the exact budgets (F_0264). */
  private def exactLu(lit: _Matrix, env: Environment): Option[_Matrix] =
    val n = lit.rows
    def mat(c: Vector[_Value]) = _Matrix(n, n, c.map(x => x: _Expression))
    overExactField(lit.elems, env.workingPrecision, env.rationalPolicy, ExactBudget.of(env.limits))(
      [T] => (f: ExactField[T], c: Vector[T]) =>
        val (l, u, p) = fieldLu(f, c, n)
        (l.map(f.toValue), u.map(f.toValue), p.map(f.toValue))
    ).map((l, u, p) => _Matrix(1, 3, Vector(mat(l), mat(u), mat(p))))


/** Matrix exponential: `expm(A)`.
 *
 *  Evaluates when `A` reduces to a square dense `_MatrixValue`, via the
 *  [[core._MatrixValue.expm]] kernel (scaling and squaring with a degree-13 Padé
 *  approximant); stays symbolic for a non-square or symbolic operand.
 *
 *  **Extends `_MatrixOperation`, unlike the decompositions beside it**, because its result is
 *  a single matrix rather than a row of them -- so `isMatrixShaped` picks it up and
 *  `expm(A) * B` dispatches as a matrix product rather than a scalar one.
 *
 *  Distinct from `A^n`: that is repeated multiplication by binary exponentiation,
 *  this is the exponential series, and the two share no machinery.
 *
 *  @param m the matrix expression to exponentiate
 */
case class _MatrixExponential(m: _Expression) extends _MatrixOperation:
  override def toString: String = s"expm($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _MatrixExponential(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    withDense(m.eval(env), this, _MatrixExponential(_))(_.expm.map(Right(_)))


/** Cholesky factorisation: `chol(A)` -- the lower-triangular `L` with `A = L·Lᵀ` (F_0054).
 *
 *  A dense operand uses [[core._MatrixValue.cholesky]]; an **exact** one is factored over the
 *  rationals by [[exactCholesky]] and stays a symbolic [[_Matrix]] of exact cells, the
 *  `inv`/`det` precedent; a literal mixing exact and inexact cells demotes to the dense kernel.
 *  A matrix that is not square, not symmetric, or not positive definite **stays unevaluated**
 *  — that refusal is the convexity test the QP tier (F_0053) builds on — and so does a
 *  symbolic one.
 *
 *  Extends `_MatrixOperation`, like [[_MatrixExponential]], because its result is a single
 *  matrix: `chol(A) * x` then dispatches as a matrix product.
 *
 *  @param m the matrix expression to factor
 */
case class _Cholesky(m: _Expression) extends _MatrixOperation:
  override def toString: String = s"chol($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _Cholesky(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    m.eval(env) match
      case Right(mv: _MatrixValue) => mv.cholesky.toRight(this)
      case r => asLiteral(r) match
        // F_0231: the factor's cells are exact surds, one radical per column (see
        // `exactCholeskyValues`); a surd operand is read at the working precision first.
        case Some(lit) if lit.rows == lit.cols && lit.elems.forall(_Surd.isExact) =>
          val cells = lit.elems.flatMap(_Surd.exactOf(_, env.workingPrecision))
          exactCholeskyValues(cells, lit.rows, env.rationalPolicy, env.workingPrecision) match
            case Some(l) => Left(_Matrix(lit.rows, lit.cols, l.map(x => x: _Expression)))
            case None    => Left(_Cholesky(r.toExpression))
        // F_0404 Decision A1: a matrix holding a named constant, symbolically (`lu`'s arm).
        case Some(lit) if closedSymbolic(lit) && lit.rows <= env.limits(Limit.MaxSymbolicDim) =>
          Left(closedCholesky(lit, env).getOrElse(_Cholesky(r.toExpression)))
        case Some(lit) => denseOf(lit).flatMap(_.cholesky).toRight(_Cholesky(r.toExpression))
        case None      => Left(_Cholesky(r.toExpression))


/** QR decomposition: `qr(A)` -- returns `[[Q, R]]` where `A = Q * R`.
 *
 *  `Q` is orthogonal (`m x n`, orthonormal columns), `R` is upper triangular
 *  (`n x n`).  Requires `rows >= cols`; rank-deficient matrices give no result.
 *  Evaluates when `A` reduces to a dense `_MatrixValue`; stays symbolic otherwise.
 *
 *  The result is `Left(_Matrix(1, 2, ...))` because a matrix of matrices is not a
 *  `_Value`; individual factors are accessible via `at(result, 1, k)`.
 *
 *  @param m the matrix expression to decompose
 */
case class _QRDecomposition(m: _Expression) extends _Expression:
  override def toString: String = s"qr($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _QRDecomposition(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    withDense(m.eval(env), this, _QRDecomposition(_))(
      _.qrDecompose.map((q, r) => Left(_Matrix(1, 2, Vector(q, r)))))

  /** Why a numeric operand has no QR here, or `None` when it has one or is not numeric (F_0232).
   *
   *  `qrDecompose` declines rank-deficient input by design: that refusal *is* the rank test
   *  `regress` and `controllable` rely on (2.11), so a QR with a singular `R` would need a second
   *  kernel, and is not built.  The note says so instead of echoing the call.
   *
   *  @param env the bindings
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    val r = m.eval(env)
    // F_0405: a cell that is not a real number, or an argument that is not a matrix, first.
    operandDecline(r, square = false).orElse(denseOperand(r).filter(_.qrDecompose.isEmpty).map { mv =>
      if mv.rows < mv.cols then s"a ${mv.rows}×${mv.cols} matrix has more columns than rows, so its columns are linearly dependent"
      else if !mv.toVector.forall(_.isFinite) then "an entry is not finite"
      else "the columns are linearly dependent, so R would be singular; rank and nullspace show the dependence"
    })


/** Eigenvalue decomposition: `eigen(A)` -- returns `[[lambda_1, lambda_2, ..., lambda_n]]`.
 *
 *  Eigenvalues are `_Number` for real results and `_Complex` for complex conjugate
 *  pairs.  Evaluates when `A` reduces to a square dense `_MatrixValue` via the QR
 *  iteration kernel; stays symbolic for non-square operands or when the iteration
 *  does not converge.
 *
 *  Does NOT extend `_MatrixOperation` because the result is not a matrix of `Double`s
 *  (eigenvalues can be complex): it stays as `Left(_Matrix(1, n, ...))` rather than
 *  collapsing to a single `_MatrixValue`.
 *
 *  @param m the square matrix expression whose eigenvalues to compute
 */
case class _EigenDecomposition(m: _Expression) extends _Expression:
  override def toString: String = s"eigen($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _EigenDecomposition(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    // Sorted by `core.rootOrder` (F_0230), not left in the QR iteration's order.
    withDense(m.eval(env), this, _EigenDecomposition(_))(
      _.eigenDecompose.map(eigs => Left(_Matrix(1, eigs.size, eigs.sortBy(rootOrder)))))

  /** Why `eigen` stays unevaluated -- not square, a cell that is not a real number, a non-finite
   *  entry, no convergence -- or `None` when it answers or its operand is not yet a matrix (F_0405).
   *  @param env the bindings
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    val r = m.eval(env)
    operandDecline(r, square = true).orElse(denseOperand(r).filter(_.eigenDecompose.isEmpty).map(eigenDecline))


/** Eigenvalue/eigenvector decomposition: `eig(A)` -- returns `[[V, D]]` where `A * V = V * D`.
 *
 *  `V` columns are right eigenvectors; `D` is diagonal with the eigenvalues.
 *  Evaluates when `A` reduces to a dense square `_MatrixValue`; stays symbolic
 *  for non-convergent or defective-detected cases (when the eigenvector matrix `V`
 *  fails [[isJordanInvertible]]).
 *
 *  The result is `Left(_Matrix(1, 2, ...))` because a matrix of matrices is not a
 *  `_Value`; individual components are accessible via `at(result, 1, k)`.
 *
 *  @param m the square matrix expression to decompose
 */
case class _EigDecomposition(m: _Expression) extends _Expression:
  override def toString: String = s"eig($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _EigDecomposition(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    withDense(m.eval(env), this, _EigDecomposition(_))(
      diagonalisingVD(_).map((v, d) => Left(_Matrix(1, 2, Vector(v, d)))))

  /** Why `eig` stays unevaluated -- the operand, the eigenvalues, or eigenvectors that are no basis
   *  (a defective matrix) -- or `None` when it answers or its operand is not yet a matrix (F_0405).
   *  @param env the bindings
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    val r = m.eval(env)
    operandDecline(r, square = true).orElse(denseOperand(r).filter(diagonalisingVD(_).isEmpty).map(mv =>
      if mv.eigenDecompose.isEmpty then eigenDecline(mv)
      else s"$DefectiveDecline; jordan gives the Jordan form of a matrix written with exact on whose eigenvalues are rational"))


/** Jordan decomposition: `jordan(A)` -- returns `[[P, J]]` where `A = P * J * P^(-1)`.
 *
 *  **An exact matrix whose eigenvalues are all rational** gets its exact Jordan form, Jordan
 *  blocks included ([[exactJordan]], F_0176): eigenvalues ascending, blocks by decreasing size,
 *  the `1`s above the diagonal, `P` and `J` exact and certified by `AP = PJ`.  Otherwise, for a
 *  diagonalizable matrix `J` is diagonal (identical to `D` in `eig(A)`) and `P = V`; a
 *  non-diagonalizable numeric matrix, or one whose eigenvalues are irrational or complex, stays
 *  symbolic, since in floating point a Jordan block is not computable.
 *
 *  The result is `Left(_Matrix(1, 2, ...))` because a matrix of matrices is not a `_Value`.
 *
 *  @param m the square matrix expression to decompose
 */
case class _JordanDecomposition(m: _Expression) extends _Expression:
  override def toString: String = s"jordan($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _JordanDecomposition(c.head)

  override def eval(env: Environment): Either[_Expression, _Value] =
    val r = m.eval(env)
    exactJordanOf(r, env).getOrElse(numericJordan(r))

  /** The exact Jordan form of an exact square literal whose eigenvalues are rational (F_0176). */
  private def exactJordanOf(r: Either[_Expression, _Value], env: Environment): Option[Either[_Expression, _Value]] =
    r match
      case Left(lit: _Matrix) if lit.rows == lit.cols =>
        for
          cells  <- exactCells(lit)
          (p, j) <- exactJordan(cells, lit.rows, env.limits(Limit.MaxJordanOrder).toInt)
        yield Left(_Matrix(1, 2, Vector(_Matrix(lit.rows, lit.cols, p), _Matrix(lit.rows, lit.cols, j))))
      case _ => None

  /** The numeric case: the eigen-decomposition when `P` is a basis, unevaluated otherwise. */
  private def numericJordan(r0: Either[_Expression, _Value]): Either[_Expression, _Value] =
    // P must be invertible for P*J*P^-1 = A to hold; diagonalisingVD is the test eig shares.
    withDense(r0, this, _JordanDecomposition(_))(
      diagonalisingVD(_).map((p, j) => Left(_Matrix(1, 2, Vector(p, j)))))

  /** Why `jordan` stays unevaluated, or `None` when it answers or its operand is not yet a matrix
   *  (F_0405): the operand, the eigenvalues, or a defective matrix -- with the rule of the exact
   *  form beside it, since that is the way to a Jordan block (its eigenvalues rational, its order
   *  within `Limit.MaxJordanOrder`).
   *  @param env the bindings
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    val r = m.eval(env)
    if exactJordanOf(r, env).isDefined then None
    else operandDecline(r, square = true).orElse(denseOperand(r).filter(diagonalisingVD(_).isEmpty).map { mv =>
      val why = if mv.eigenDecompose.isEmpty then eigenDecline(mv) else DefectiveDecline
      val exactRule = r match
        case Left(lit: _Matrix) if exactCells(lit).isDefined =>
          val cap = env.limits(Limit.MaxJordanOrder)
          if lit.rows > cap then s"the exact Jordan form is held to Limit.MaxJordanOrder = $cap rows"
          else "the exact Jordan form is built only when every eigenvalue is rational"
        case _ => "a Jordan block is not computable in floating point; written with exact on, " +
          "a matrix whose eigenvalues are rational gets its exact Jordan form"
      s"$why; $exactRule"
    })


/** Element access: `at(A, i, j)` returns the element at 1-based row `i`, column `j`.
 *
 *  Does NOT extend `_MatrixOperation` because the result is a scalar, not a matrix --
 *  `isMatrixShaped` must not match it or the REPL would dispatch it as a matrix op.
 *  When the matrix is still symbolic but the indices are concrete, the element is
 *  extracted directly from the [[_Matrix]] literal so that `at([[x, 2]], 1, 2) -> 2.0`
 *  without requiring the whole matrix to be dense.
 *
 *  @param matrix the matrix expression to index into
 *  @param row    the row index expression (1-based)
 *  @param col    the column index expression (1-based)
 */
case class _MatrixIndex(matrix: _Expression, row: _Expression, col: _Expression) extends _Expression:
  override def toString: String = s"at($matrix, $row, $col)"
  override def children: List[_Expression] = List(matrix, row, col)
  override def rebuild(c: List[_Expression]): _Expression = _MatrixIndex(c.head, c(1), c(2))

  override def eval(env: Environment): Either[_Expression, _Value] =
    val rm = matrix.eval(env)
    val rr = row.eval(env)
    val rc = col.eval(env)
    (rr, rc) match
      // A non-whole index is refused, not rounded (F_0205: `at(A, 1.6, 1)` read row 2), and an exact index is whole
      // when it is an integer or the reading of one (F_0394: `3 - 1/10^20` read column 3 through Double).
      case (Right(vr @ _Number(_)), Right(vc @ _Number(_)))
        if wholeValue(row, vr, env).isDefined && wholeValue(col, vc, env).isDefined =>
        val i = wholeValue(row, vr, env).flatMap(Whole.asInt).getOrElse(0) - 1   // 1-based -> 0-based; out of range stays symbolic
        val j = wholeValue(col, vc, env).flatMap(Whole.asInt).getOrElse(0) - 1
        rm match
          case Right(mv: _MatrixValue) if i >= 0 && i < mv.rows && j >= 0 && j < mv.cols =>
            Right(_Number(mv(i, j)))
          case Left(m: _Matrix) if i >= 0 && i < m.rows && j >= 0 && j < m.cols =>
            m(i, j).eval(env)
          case _ => Left(this)
      case (Right(_Number(_)), Right(_Number(_))) => Left(this)
      case _ => Left(_MatrixIndex(rm.toExpression, rr.toExpression, rc.toExpression))
