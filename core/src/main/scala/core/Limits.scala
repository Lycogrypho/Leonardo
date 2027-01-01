package it.grypho.scala.leonardo
package core


/** One configurable work or size budget (F_0124): a cap on how much one call may compute before
 *  it declines rather than answer.
 *
 *  **A budget, never a tolerance.** Each bounds time or memory: a basis's size, an iteration
 *  count, a problem's dimension. None decides what counts as numerically zero, so raising one
 *  can only let a slow case finish, never make an answer less certain: every answer it guards
 *  is still certified by its own method. The tolerances stay fixed and relative; the one a
 *  caller legitimately sets, the certificate's, comes from [[Environment.precision]].
 *
 *  The default is the value the library has always used, measured for the browser REPL where a
 *  frozen tab cannot be interrupted (the inventory is in `DesignNotes.md`, F_0124). A library
 *  caller with time to spare raises it through [[Environment.withLimit]]. Each case is named
 *  after the published constant it backs (`optimize.MaxQpVariables` is
 *  `Limit.MaxQpVariables.default`), so the two cannot disagree.
 *
 *  @param default the value used unless an [[Environment]] overrides it
 */
enum Limit(val default: Long):

  // ── optimize ──

  /** Iterations of either QP method before it declines. */
  case MaxQpIterations extends Limit(2000)
  /** Variables a QP may have. */
  case MaxQpVariables extends Limit(500)
  /** Constraint rows, bounds included, a QP may have. */
  case MaxQpConstraints extends Limit(2000)
  /** Variables of an exact linear program. */
  case MaxLpVariables extends Limit(40)
  /** Constraints of an exact linear program. */
  case MaxLpConstraints extends Limit(80)
  /** Simplex pivots before an LP declines. */
  case MaxLpPivots extends Limit(20000)
  /** The widest coefficient, in bits, an exact simplex pivot may write. */
  case MaxLpBits extends Limit(2048)
  /** The arithmetic an exact linear program may do, in the units `optimize.MaxLpWork` defines (F_0115). */
  case MaxLpWork extends Limit(125000000)
  /** Iterations of `minimize`. */
  case MaxMinimizeIterations extends Limit(2000)
  /** SQP iterations of `nlp`. */
  case MaxNlpIterations extends Limit(200)
  /** Augmented-Lagrangian rounds of `nlp`. */
  case MaxAugLagRounds extends Limit(50)
  /** Inner iterations of one augmented-Lagrangian round. */
  case MaxAugLagInnerIterations extends Limit(500)
  /** Variables of a nonlinear program. */
  case MaxNlpVariables extends Limit(100)
  /** Levenberg–Marquardt iterations of `lsqfit`. */
  case MaxLsqIterations extends Limit(100)
  /** `m·n²` of a least-squares fit: its residuals times its parameters squared. */
  case MaxLsqWork extends Limit(400000)
  /** Variables `convex` examines (it checks `2ⁿ` principal minors). */
  case MaxConvexityVariables extends Limit(6)
  /** Inequalities `kktPoints` enumerates active sets over (`2ᵐ` of them). */
  case MaxKKTInequalities extends Limit(10)
  /** Steps, case splits included, of `eliminate`. */
  case MaxEliminationSteps extends Limit(4000)
  /** Elements a Gröbner basis may reach. */
  case MaxGroebnerBasis extends Limit(24)
  /** Total degree a Gröbner basis element may reach. */
  case MaxGroebnerDegree extends Limit(24)
  /** The widest coefficient, in bits, a Gröbner reduction may write. */
  case MaxGroebnerCoefficientBits extends Limit(4096)
  /** S-polynomial reductions of one Gröbner basis. */
  case MaxGroebnerReductions extends Limit(2000)

  // ── matrix, control, ode, probability (F_0124 phase B) ──

  /** Cells an assembled matrix may have: block operations, `mpcMatrices`, `dlsim`'s outputs. */
  case MaxMatrixCells extends Limit(1000000)
  /** `max(m, n)·min(m, n)²` of one singular value decomposition. */
  case MaxSvdWork extends Limit(10000000)
  /** One dimension of `eye`, `zeros` and `ones`. */
  case MaxDenseDim extends Limit(4096)
  /** The order of a symbolic matrix whose `det` and `inv` expand by cofactors (`n!` terms). */
  case MaxSymbolicDim extends Limit(6)
  /** Multiply-adds of one `dlsim`. */
  case MaxDlsimWork extends Limit(100000000)
  /** The prediction horizon of `mpcMatrices`. */
  case MaxMpcHorizon extends Limit(1000)
  /** The state (and output) dimension of the Riccati family. */
  case MaxRiccatiOrder extends Limit(200)
  /** Runge–Kutta steps of one ODE solve, scalar or vector. */
  case MaxOdeSteps extends Limit(1000000)
  /** Rows of one `odeSolve` trajectory. */
  case MaxTrajectoryRows extends Limit(100000)
  /** Draws of one `draw`. */
  case MaxDrawCount extends Limit(100000)
  /** Terms of one `prbs`. */
  case MaxPrbsLength extends Limit(1000000)

  // ── scalar, logic, equation, intervals (F_0124 phase C) ──

  /** Term pairs one multiplication inside `expand` may form. */
  case MaxExpandWork extends Limit(250000)
  /** The largest integer power `expand` multiplies out. */
  case MaxExpandPower extends Limit(20)
  /** The order of a Taylor, Laurent or Padé expansion (`m + n` for the last two). */
  case MaxTaylorOrder extends Limit(20)
  /** The order of a Fourier series. */
  case MaxFourierOrder extends Limit(20)
  /** Nodes one derivative may have on the series engine's fallback path. */
  case MaxDerivativeNodes extends Limit(50000)
  /** The largest `n` whose factorial or multifactorial is computed exactly. */
  case MaxExactFactorial extends Limit(10000)
  /** The largest index of an exact sequence term: `fib`, `binom`, `catalan`, `harmonic`. */
  case MaxExactSequenceIndex extends Limit(10000)
  /** Bits an exact rational power's operand may reach, estimated before it is computed. */
  case MaxExactPowerBits extends Limit(1048576)
  /** Terms of one `tabulate`, `sum` or `product`. */
  case MaxTabulateTerms extends Limit(1000)
  /** The largest integer exponent an interval is raised to. */
  case MaxIntervalPower extends Limit(100000)
  /** Variables of a boolean truth table (`2ⁿ` rows). */
  case MaxTruthTableVars extends Limit(16)
  /** Variables of a three-valued truth table (`3ⁿ` rows). */
  case MaxKleeneTableVars extends Limit(10)
  /** Clauses a CNF or DNF may reach while distributing. */
  case MaxNormalFormClauses extends Limit(1024)
  /** L'Hôpital steps a limit may take. */
  case MaxHopitalSteps extends Limit(5)
  /** Roots `solve`'s numeric fallback keeps. */
  case MaxNumericRoots extends Limit(8)
  /** The vectorised dimension of a linear matrix equation `solve` reduces by Kronecker products. */
  case MaxVectorizedSize extends Limit(400)

  // ── transforms (F_0137) ──

  /** The length of a `dft`/`idft`, by the direct `N²` sum; `DftTest` bounds the time at it.
   *  Measured at the cap (F_0179): Node alone 1.52–1.68 s, Node under the full `sbt test`
   *  2.87–7.56 s, the JVM under the full run 0.58–1.30 s. */
  case MaxDftLength extends Limit(8192)
  /** The products `n·m` a floating-point `conv` may form (F_0144), set by **Node**: at the cap,
   *  5000 × 5000, 0.78 s there against 32 ms on the JVM; `10⁸` took 4.1 s on Node and 194 ms on
   *  the JVM.  The output's own size is `MaxMatrixCells`. */
  case MaxConvWork extends Limit(25000000)
  /** The products `n·m` an exact `conv` may form (F_0144): sums of fractions grow their
   *  denominators, so the cost per product grows with the length.  Measured on distinct
   *  denominators: at the cap, 200 × 200, 0.42 s on Node and 92 ms on the JVM; 300 × 300, 1.9 s and
   *  0.70 s; 1000 × 1000, 170 s and 29 s. */
  case MaxConvExactWork extends Limit(40000)

  // ── matrices, continued (F_0176) ──

  /** The order of a matrix whose exact Jordan form `jordan` computes over the rationals (F_0176);
   *  past it an exact matrix takes the numeric path.  Measured on dense integer matrices `LJL⁻¹`
   *  with entries up to ±9 and several blocks: Node 67 ms at 16, 0.74 s at 20, 2.45 s at 24 and
   *  17.8 s at 32; the JVM 0.67 s at 20 and 4.4 s at 32. */
  case MaxJordanOrder extends Limit(20)
  /** The vectorised dimension `p·q` of a linear matrix equation `solve` reduces over the rationals
   *  (F_0178): Gauss–Jordan on the Kronecker system fills in large fractions.  Measured on dense
   *  integer `k×k` Sylvester equations: at 36 (`k = 6`) 0.62 s on the JVM and 1.0 s on Node, at 64
   *  2.0 s and 7.0 s, at 100 10.5 s and 55.6 s.  Past it an exact equation stays unevaluated. */
  case MaxExactVectorizedSize extends Limit(36)

  // ── optimize, continued (F_0216) ──

  /** Variables of a `minimize` (F_0216), the `nlp` cap: BFGS keeps an `n×n` matrix and every
   *  iteration evaluates `n` gradient trees, Newton `n²` Hessian cells.  Measured on
   *  `Σ(xᵢ − cᵢ)² + ¼Σxᵢxᵢ₊₁` from 0 (13–44 iterations), JVM / Node: at 100, `pbfgs` 82 / 329 ms,
   *  `gd` 52 / 305 ms, `newton` 0.32 / 1.7 s; at 200, `pbfgs` 0.34 / 1.4 s; at 400, 2.5 / 8.9 s. */
  case MaxMinimizeVariables extends Limit(100)

  // ── the exact tier's arithmetic (F_0248) ──

  /** The bits an exact `+ − × ÷` result may reach, estimated from the unreduced numerator and
   *  denominator the operation builds (`core.exactResultBits`, F_0256) before the `BigInt` work
   *  (F_0248; `pow` has its own, [[MaxExactPowerBits]]).  A share link could double
   *  an operand per line, `b := a*a`, `c := b*b`, and nothing held it.  Measured on integers, JVM /
   *  Node: two 2¹⁹-bit operands multiply in 0.24 / 0.78 s, two 2²⁰-bit ones in 1.0 / 2.8 s. */
  case MaxExactOperandBits extends Limit(1048576)
  /** The gcd reduction an exact fraction's result may cost, estimated as `bits(n)·bits(d)` of the
   *  unreduced `n/d` the operation builds (F_0248, per operation since F_0256: a quotient's
   *  denominator holds the divisor's numerator); a kernel over an exact field (`variance`, `det`,
   *  `inv`, ...) is held to it for **all** its operations together (F_0264).  **The reduction, not
   *  the product, is what costs**: measured, JVM / Node, a product or sum of two fractions with
   *  2¹⁴-bit parts takes 0.04–0.10 / 0.23–0.28 s, 2¹⁵-bit parts (the cap) 0.15–0.29 / 0.88–1.13 s,
   *  2¹⁶-bit parts 0.55 / 3.6 s and 2¹⁸-bit parts 8.3 / 64 s, where two 2¹⁸-bit integers take
   *  0.03 / 0.15 s.  An integer's denominator is one bit, so integers are held by size alone. */
  case MaxExactReductionWork extends Limit(4294967296L)

  // ── the definite integral (F_0281) ──

  /** Integrand evaluations a definite integral's adaptive Simpson may spend before it declines
   *  (F_0281): a pole the domain analysis cannot see (`sec(x)^2` across `π/2`) never certifies, and
   *  this is what stops it, shared by every integral nested in the outermost one and spent by both
   *  certifying runs.  A tree-evaluated sample is charged 40 and a nested integral's setup 200
   *  (`scalar.QuadratureWork`).  Measured at the cap, JVM / Node, the slowest declines: an expensive
   *  tree-evaluated integrand (a 50-term `sum` per sample) 0.46 / 0.67 s, compiled `abs(sin(1000x))`
   *  over `[0, 100]` 0.40 / 0.11 s, a nested integral 0.02 / 0.06 s; a pole stops at its panels'
   *  rounding first (< 0.05 s).  At a charge of 1 per tree sample the first took 2.1 / 22 s. */
  case MaxQuadratureEvaluations extends Limit(200000)

  // ── identification (F_0301) ──

  /** The work an ARX order search may spend (F_0301): the sum over the grid of each candidate's
   *  `r·c²` for its `r×c` regressor matrix, checked before any fit.  Measured on 2000 samples and the
   *  grid `0..8 × 1..8 × 0..2` (216 candidates, `3.6·10⁷`), JVM / Node: noisy data 0.9–4.0 / 3.3–3.8 s,
   *  noise-free data (75 candidates exactly dependent) 0.5–0.7 / 2.3 s; so the cap, about half of
   *  it, is ~2 s on Node. */
  case MaxArxOrderWork extends Limit(20000000)

  // ── optimize, continued (F_0302) ──

  /** Objective evaluations `minimizeDerivativeFree` may spend (F_0302): a **count**, not a time, since
   *  each evaluation is the caller's cost (a closed-loop simulation, say) and the method's own work per
   *  evaluation is a few arithmetic operations per variable. */
  case MaxDerivativeFreeEvaluations extends Limit(100000)

  // ── optimize, continued (F_0319) ──

  /** Dogleg steps `nsolve` may take, rejected ones included (F_0319).  Measured on the suite: the
   *  hydraulics and Broyden's tridiagonal system converge in 4, the circle in 5, Powell's badly scaled
   *  function in 43 from `(0, 1)` at precision 10; 200 is between four and five times the slowest. */
  case MaxNsolveIterations extends Limit(200)

  // ── logic, continued (F_0325) ──

  /** Atoms a minimal two-level form (`mindnf`/`mincnf`) may range over (F_0325): the table has `2ⁿ` rows
   *  and Quine–McCluskey's prime implicants number up to about `3ⁿ/n`.  **Capped at 15 whatever the
   *  value**: a cube packs into one `Int` as `mask << n | value`.  The default is that maximum because the
   *  work budget, not the atom count, is what bounds the time: measured on the JVM and Node at 6, 8, 10,
   *  12, 14 and 15 atoms, for a random function (densities 0.2, 0.5, 0.8), parity, majority and
   *  weight-mod-3, a run at 15 atoms either finished or declined within the default work budget in 0.2–1.6 s
   *  on Node (JVM 0.2–1.0 s); a parity function of 15 atoms (16 384 primes, no merging) takes 0.2 s. */
  case MaxMinimiseVars extends Limit(15)

  /** Work a minimal-form search may spend (F_0325): the formula's evaluation (one pass per row), merge
   *  checks (`n` per cube per level), the cells of the cover table, the canonical sort, and branch-and-bound
   *  nodes weighted by the rows they still hold and the candidates they scan.  Choosing a minimum cover of
   *  the primes is NP-hard, so this is what stops a cyclic core.  **Measured, a unit costs 30–100 ns on
   *  the JVM and 100–300 ns on Node**: ten million units took 0.3–1.0 s on the JVM and 0.4–3.0 s on Node
   *  across those shapes, the worst a random 8-atom function (about 3 s on Node, and not finished: its
   *  1103 minimal covers need 3·10⁷ units on the JVM, 2.2 s there).  The cap, half of ten million, is
   *  about 1.5 s on Node at worst; parity, majority and weight-mod-3 functions of 15 atoms finish well
   *  inside it, and a random function of 6 atoms uses under 10⁵. */
  case MaxMinimiseWork extends Limit(5000000)

  /** Pieces a definite integral of a staircase is split into at the jumps of its integer parts
   *  (F_0340): each piece is a definite integral of its own.  Measured cold (a fresh variable per
   *  case, so no memo table helps) over `[0, 999]`, 999 pieces, JVM / Node: `floor(x)` 0.36 / 0.12 s,
   *  `exp(-x/100)*floor(x)` 0.85 / 0.33 s, `exp(-x/100)*mod(x, 1)` 0.37 / 0.44 s, the exact
   *  `x^2*floor(x)` 0.48 / 0.61 s. */
  case MaxStaircasePieces extends Limit(1000)

  /** Work the exact tier's real-root isolation may spend on one polynomial (F_0343), in word products:
   *  every `BigInt` product of the Sturm sequence's construction and of its evaluation at a dyadic point
   *  is charged the product of its operands' sizes in 64-bit words.  Measured (2026-11-12) at 2–25 ns a
   *  unit on the JVM and **60–165 ns on Node**, so the cap is about 0.8 s there at worst and 0.1 s on
   *  the JVM.  Inside it: a dense polynomial of degree 12 with 30-bit coefficients (4.3·10⁶), twelve
   *  linear factors `x − k/7ᵏ` (1.3·10⁶), six cubics multiplied out (2.1·10⁶), three roots `10⁻²⁰` apart
   *  (5.6·10⁴).  Past it: a dense degree 16 (5.4·10⁷, 4.1 s on Node), 24 linear factors (1.5·10⁷, 1.7 s). */
  case MaxExactRootWork extends Limit(5000000)

  /** Points a Gaussian process may be conditioned on (F_0331): each fit is one Cholesky factorisation,
   *  `n³/3` multiply-adds, and `n²` covariances.  Measured (2026-12-06, two inputs): a fit on 1000 points
   *  0.21–0.35 s on the JVM and 0.54–0.81 s on Node, on 500 points 0.05–0.28 s.  A hyperparameter search on
   *  that many points is held by [[MaxGpHyperWork]] instead. */
  case MaxGpPoints extends Limit(1000)

  /** Work one hyperparameter search may spend (F_0331), in units of `n³/3 + 10·n²·(d + 1)` per likelihood
   *  evaluation on `n` points of dimension `d` (the factorisation, and the covariances, whose exponentials
   *  outweigh it at 50 points): the search's evaluation budget is this divided by that, shared by its
   *  starts.  Measured (2026-12-06, two inputs): a search on 25–200 points 0.05–0.18 s on the JVM and
   *  0.07–0.35 s on Node.  Past about 100 points a search spends the budget before it converges and keeps
   *  the best point reached (an uncertified answer either way); a program with time raises this. */
  case MaxGpHyperWork extends Limit(100000000)

  /** Evaluations of the objective a Bayesian-optimisation run may make (F_0331); each one refits the
   *  process on every point so far.  Measured (2026-12-06), the run's own work beside the evaluations: 50
   *  evaluations 0.45 s on Node for two variables and 1.5 s for five (JVM 0.56 and 1.4 s); 100 took 2.3 and
   *  4.3 s on Node, past the browser's budget. */
  case MaxBayesianEvaluations extends Limit(50)

  /** The work of an autocovariance least-squares estimate (F_0414), the weighted sum
   *  `control.AlsFailure.TooLarge` spells out: the filter, the autocovariances, the doubling, the model's
   *  columns and the fit.  Measured on six shapes, each dominated by a different term: a unit costs 1–7 ns
   *  on the JVM and 3–20 ns on Node, the slowest a rank-deficient fit's SVD, so the default stops a call
   *  after about 2 s on Node at worst. */
  case MaxAlsWork extends Limit(100000000)

  /** The work of one step of a fuzzy controller (F_0415), checked when it is built: each rule costs its
   *  antecedent's size plus, for a Mamdani controller, the samples of its output's grid.  A budget on the
   *  work, not on the rule count (the F_0144 lesson), since a few rules on a fine grid cost as much as many
   *  on a coarse one.  Measured (2026-12-09, `FuzzyControllerTest`, every rule firing): 200 000 units took
   *  2.6 ms a step on the JVM and 15.6 ms on Node; at the default, 72 rules on the default 201-point grid,
   *  0.38 ms on the JVM and 0.63 ms on Node: a controller runs every sample. */
  case MaxFuzzyWork extends Limit(15000)

  /** The work of one ANFIS fit (F_0419), charged as it is done: per training sample, `p²` for each least
   *  squares of the consequents (`p = rules·(inputs + 1)` columns), `rules·leaves` for each forward pass and
   *  `rules·leaves²` for each gradient, and `rules·leaves` per held-out sample scored.  A fit that would pass
   *  it keeps the best parameters so far; one whose first evaluation would pass it declines.  Measured
   *  (2026-12-12, `AnfisTest`: two inputs, nine rules, `p = 27`, 320 training samples, a loaded machine): 10⁸
   *  units took 4.3 s on the JVM and 5.7 s on Node; the default, spent, took 1.7 s on the JVM and 3.0 s on Node. */
  case MaxAnfisWork extends Limit(40000000)

  /** The decimals `decimal(x, n)` may write (F_0473): it reads `x`'s irrationals afresh at `n + 10` working digits,
   *  so this is the exact tier's working-precision ceiling, `Session.MaxWorkingPrecision`, whose cost was measured
   *  there (F_0041: one `pi*e` 0.1 s at 100 digits, 2 s at 1000); the ten guard digits past it cost no more. */
  case MaxDecimalPlaces extends Limit(1000)

  /** The rational products one exact matrix kernel may form (F_0498): `kalmanStep`'s exact step, `arx`'s exact
   *  least squares and `qp`'s exact KKT solve (F_0499), each charged for its products before it starts.  Past it the
   *  `Double` route answers.  The unit is [[MaxConvExactWork]]'s, a product of rationals whose denominators
   *  grow, and so is the default.  Measured (2026-12-18) at the cap on dense random fractions, operands' evaluation
   *  included: a 21-state step 1.6 s on Node and 1.1–1.2 s on the JVM; `arx` with 4 coefficients over 2478
   *  equations 1.6 s on Node and 0.5–0.8 s on the JVM. */
  case MaxExactMatrixWork extends Limit(40000)

  /** The states an ARX realisation may reach (F_0512): `p·max(na, nk + nb − 1)` for `arx2tf` and `arx2ss`
   *  (`p = 1` for one output), `p·max(na, 1) + m·(nk + nb − 2)` for `arx2nmss` (`+ p` incremental).  The order
   *  comes from the delay, which no data bounds, so without it a large `nk` built a polynomial or an `n×n`
   *  matrix of any size.  The default keeps `arx2ss`'s `A` within [[MaxMatrixCells]].  Measured (2026-12-20) at the
   *  cap, Node / JVM: `arx2ss` with two inputs 0.19 / 0.03 s, six outputs 0.04 / 0.13 s, `arx2nmss` 0.07 / 0.21 s.
   *  `arx2tf` is held tighter by [[MaxExpressionDepth]], a term per power (degree about 196): its costliest, six
   *  outputs at `n = 32`, 1.4 / 1.1 s. */
  case MaxArxModelOrder extends Limit(1000)

  /** The work of an exact transfer function in lowest terms (F_0512): `arx2tf`'s exact route charges `(n + 1)⁴` per
   *  input for its order `n`, the Euclidean gcd over the rationals whose coefficients grow (measured growth about
   *  `n^4.6`).  Past it the `Double` route answers.  Measured (2026-12-20) on dense fractions, one input: Node 0.56 s
   *  at `n = 20` and 3.7 s at 30, the JVM 0.18 s and 0.69 s; cost is linear in the inputs.  At the cap, Node / JVM:
   *  one input at `n = 24` 1.3 / 1.6 s, two at `n = 20` 0.7 / 0.1 s; one past it answers in decimals. */
  case MaxExactTfWork extends Limit(400000)

  /** The work of `ss2tf`'s exact route (F_0526), in word products: each product of two rationals is charged the
   *  product of their sizes in 64-bit words, through the resolvent `adj(sI − A)`, the combination `C·adj·B` and each
   *  cell's lowest terms.  A `Double` model enters by its cells' binary values, so its entries are large and it
   *  is charged for them.  Uncharged, a dense 16-state decimal model took 64 s on Node.  Measured (2026-12-22) on
   *  Node, dense random models with one input and one output: decimal cells, `n = 7` 1.3·10⁵ in 0.38 s and `n = 8`
   *  2.3·10⁵ in 0.65 s (past the cap); fractions `±k/l` with one digit each, `n = 10` 5.3·10⁴ in 0.20 s and
   *  `n = 12` 1.1·10⁵ in 1.1 s.  The lowest terms, a gcd over the rationals, dominate past `n = 6`. */
  case MaxExactResolventWork extends Limit(200000)

  /** The work of one exact distribution query (F_0537), in 64-bit-word operations: each step of a kernel's sum is
   *  charged the words of the integers it updates, and a lowest terms the product of the words of the numerator
   *  and the denominator, weighted for a gcd's cost on Node.  A quantile's search shares one budget across its
   *  steps.  Past it the query answers through the `Double` view.  Uncharged, `cdf(poisson(2), 9999)` under
   *  `exact on` ran for minutes on the JVM.  Measured (2026-12-24) on Node at the cap: `cdf(poisson(7/3), 3000)`
   *  0.42 s exact, `cdf(poisson(2), 9999)` 0.42 s to decline, `quantile(binomial(10000, 1/3), 1/2)` 0.35 s,
   *  `cdf(binomial(10000, 1/3), 5000)` 0.28 s, `cdf(geometric(1/1000), 20000)` 0.21 s to decline; the JVM at most
   *  0.31 s.  At twice the cap Node took 1.1 s. */
  case MaxExactDistributionWork extends Limit(10000000)

  /** The integer bits an exact `exp`, `sinh` or `cosh` may have (F_0551): about `|x|/ln 2`, so the default reaches
   *  `exp(13862)`, a number of 6021 digits.  Past it the `Double` route answers, which overflows there, so the call
   *  stays as written.  Each bit is a bit of every product the kernel forms, and spire's own `exp` had no bound:
   *  `exp(5000)` took 3.4 s and `tanh(5000)` 45 s on the JVM.  Measured (2027-01-01) on Node, 30 digits: 0.11 s at
   *  `exp(5000)`, 0.5 to 0.8 s at the cap, 2.1 s at twice it; the JVM 0.1 to 0.2 s at `exp(15000)`.
   *
   *  A fractional or surd power `b^e` is held to it too, by the bits `e*log2 b` (F_0554): `2^(10^8/3)` ran without end.
   *  On Node `2^(59999/3)`, at the cap, took 0.6 to 1.4 s, `3^(8900*2^(1/2))` 1.6 s, and a surd base or an interval,
   *  which reads two endpoints, 2.5 s. */
  case MaxExactExpBits extends Limit(20000)

  /** The work of one number-theory call, in 32-bit-word operations: a product or remainder is charged the square of
   *  its words, a sum its words, and each call to `BigInt` a fixed cost besides.  It is what ends the factorisation
   *  of a product of two large primes.
   *
   *  A unit takes about 10 ns on Node, and less on the JVM, so a call stops within about a second.  That factors the
   *  product of two 10-digit primes, not of two 13-digit ones. */
  case MaxNumberTheoryWork extends Limit(100000000)

  /** The largest `x` whose primes `primepi(x)` counts, in time `x^(3/4)` and memory `x^(1/2)`: at the default, 0.7 s
   *  on Node and 0.2 s on the JVM. */
  case MaxPrimeCount extends Limit(100000000000L)


/** The budgets an evaluation runs under (F_0124): each [[Limit]]'s default, unless overridden.
 *
 *  Carried by [[Environment]], so every node reaches it through `eval` and every library
 *  function through its `env`. **Not a case class**, on purpose: a record with a field per
 *  budget could not gain one without a binary break, while a new [[Limit]] case is additive.
 */
final class Limits private (private val overrides: Map[Limit, Long]):

  /** The value of `limit` here.
   *  @param limit the budget
   *  @return its override, or its default */
  def apply(limit: Limit): Long = overrides.getOrElse(limit, limit.default)

  /** The value of `limit` as an `Int`, saturating at `Int.MaxValue`.
   *  @param limit the budget
   *  @return its value, for a site that counts in `Int` */
  def count(limit: Limit): Int = math.min(apply(limit), Int.MaxValue.toLong).toInt

  /** These limits with `limit` set to `value`.
   *  @param limit the budget
   *  @param value its new value, at least 1
   *  @return the updated limits
   *  @throws IllegalArgumentException when `value < 1`: a budget of nothing would refuse every
   *          call, which no caller means */
  def withLimit(limit: Limit, value: Long): Limits =
    require(value >= 1, s"$limit must be at least 1, not $value")
    new Limits(if value == limit.default then overrides - limit else overrides.updated(limit, value))

  /** The budgets set away from their defaults.
   *  @return each overridden limit with its value */
  def overridden: Map[Limit, Long] = overrides

  override def equals(that: Any): Boolean = that match
    case l: Limits => l.overrides == overrides
    case _         => false

  override def hashCode: Int = overrides.hashCode

  override def toString: String =
    if overrides.isEmpty then "Limits(defaults)"
    else overrides.toList.sortBy(_._1.ordinal).map((l, v) => s"$l = $v").mkString("Limits(", ", ", ")")

/** The default budgets. */
object Limits:
  /** Every [[Limit]] at its default. */
  val Default: Limits = new Limits(Map.empty)
