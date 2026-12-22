---
title: Control Systems
nav_order: 10
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Control Systems
<div style="clear:both"></div>

A [transfer function](https://en.wikipedia.org/wiki/Transfer_function) in Leonardo is **an
ordinary expression** — a `Ratio` of polynomials in a variable you name. There is no
`TransferFunction` type, no model object, and nothing to construct: `1/(s+1)` is one, and so
is anything the rest of the library produces that happens to be rational.

That is a deliberate decision, and it has a visible consequence in every signature on this
page: **the frequency variable is always an explicit argument**, because a plain `Ratio`
carries no type to dispatch on. You write `poles(g, s)`, never `g.poles`.

```scala mdoc:silent
import it.grypho.scala.leonardo.core.*
import it.grypho.scala.leonardo.control.*
import it.grypho.scala.leonardo.parser.Parser

val env = new Environment()
val s   = _Variable("s")
val t   = _Variable("t")
val z   = _Variable("z")

def tf(src: String): _Expression = Parser.parse(src).get
```

```scala mdoc:invisible
// BUILD-TIME SCAFFOLDING: executes the REPL transcripts below, so they are the REPL's own output.
import it.grypho.scala.leonardo.docs.Lesson
val lesson = Lesson()
```

## Why there is no carrier

The argument for a dedicated type is real: it would let the frequency variable be implicit and
would give `G * H` a meaning. The argument against it won, on three counts.

A carrier would be a **wall**. `simplify`, `derive`, `integrate`, `substitute`, the exact
tier and the parser all operate on expressions; a transfer function that is not one would need
each of them taught about it, or would be cut off from all of them. As an expression, a
transfer function is differentiable, simplifiable, exactly representable and printable for free.

A transfer function here is a standard bolt rather than a custom one. A bolt with an ornate head
of its own would need a special spanner for every job; a plain hexagonal one fits every spanner
already on the wall. As an ordinary `Ratio`, a transfer function fits every tool the library
already has.

![A single-panel cartoon in a garage workshop with a pegboard of ordinary spanners on the back wall. On the left a smiling customer in a suit holds up a gleaming bolt with an ornate, star-shaped head that no spanner on the wall could turn; on the right a cheerful mechanic in blue overalls holds up a plain hexagonal bolt between his fingers. The caption reads: "A standard bolt. Every spanner on the wall already fits it."](art/control-comic.jpg)

The one thing a carrier genuinely buys — a result that is a single tidy fraction rather than a
nested one — is supplied here instead: every interconnection returns `N(s)/D(s)` in **lowest
terms**.

And the cost of the decision is paid in documentation, which is what this page is.

## From a model to a transfer function

A model usually starts as a differential equation: a mass on a spring with damping, driven by a force `u`, is
`m·y'' + c·y' + k·y = u`.  **`laplace` transforms it when the unknown functions are named**: `y` and `u` here,
in a row.  Inside that call, and only there, `y'` and `y''` are the derivatives of `y`.  The last argument gives
the initial values; `0` sets them all to zero, which is what a transfer function assumes.  The answer is an
equation in `Y` and `U`, and `solve` reads it for `Y`:

```scala mdoc:passthrough
lesson.show("laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0)",
            "solve(laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0), Y)")
```

So the transfer function is `Y/U = 1/(m·s² + c·s + k)`.  Left out, the initial values are the symbols `y0`, `dy0`,
`d2y0`, …, and a row `[[y(0), y'(0)]]` gives one unknown's.  The model must be linear with constant coefficients:
`y*y'` or `t*y'` stays as written, with a note saying which coefficient is not constant.

## Interconnection

Three connections, each returning one normalised rational.

```scala mdoc
series(tf("1/(s+1)"), tf("2/(s+3)"), s).toString
parallel(tf("1/(s+1)"), tf("1/(s+2)"), s).toString
```

`feedback` is **negative feedback**, `G/(1 + G·H)`:

```scala mdoc
feedback(tf("1/(s*(s+2))"), _Number(1), s).toString
```

The same loop at the prompt, with the answer typeset under the transcript:

```scala mdoc:passthrough
lesson.math("feedback(1/(s*(s + 2)), 1, s)")
```

**The sign convention is stated because it cannot be inferred.** Negative feedback is the
control convention and what a unity-feedback loop means by default, but a substantial part of
the literature writes the positive form `G/(1 − G·H)`. For positive feedback, negate `h`.
This is the same care the spherical polar angle convention needed: choosing silently would
make every closed-loop result wrong for half its readers.

Notice what the closed loop above returned: `1/(s² + 2s + 1)`, not
`(s² + 2s)/((s² + 2s)(s² + 2s + 1))`. The common factor is divided out, because otherwise the
poles would come back as `{0, −2, −1, −1}` — a confident answer to a different question.

## Poles, zeros and stability

```scala mdoc
poles(tf("(s+2)/((s+1)*(s+3))"), s).map(_.mkString(", "))
zeros(tf("(s+2)/((s+1)*(s+3))"), s).map(_.mkString(", "))
dcgain(tf("5/(s+2)"), s)
```

[Poles and zeros](https://en.wikipedia.org/wiki/Zeros_and_poles) are `_Value`s, not `Double`s,
because **a complex pole is the interesting case** — an oscillatory mode is a conjugate pair, and reducing the result to reals would silently drop
exactly the systems control theory is about.

```scala mdoc
poles(tf("1/(s^2 + 1)"), s).map(_.mkString(", "))
```

Stability — [BIBO stability](https://en.wikipedia.org/wiki/BIBO_stability) of a proper rational
function, every pole strictly in the left half-plane — is decided **from the poles**, strictly:

```scala mdoc
isStable(tf("1/(s^2 + 3*s + 2)"), s)
isStable(tf("1/(s - 1)"), s)
isStable(tf("1/(s^2 + 1)"), s)
```

The last one is the marginal case, and it is `false`. An oscillator that never decays is not a
stable system. A [Routh array](https://en.wikipedia.org/wiki/Routh%E2%80%93Hurwitz_stability_criterion)
is available as `routhTable(g, s)` for inspecting a margin by hand, at the prompt too, under
that name (`routh` stays an ordinary variable name, since it shipped unreserved) — but
`isStable` does not consult it: Routh's degenerate cases (a zero in the first column, an identically zero row) each
need their own repair, and a mishandled one yields a wrong verdict rather than a refusal. Root
location has neither failure mode.

## Time response

```scala mdoc
stepResponse(tf("1/(s+1)"), s, t).toString
impulseResponse(tf("2/(s+3)"), s, t).toString
```

These are the inverse [Laplace transform](https://en.wikipedia.org/wiki/Laplace_transform) of
`G(s)/s` and of `G(s)` — the [step response](https://en.wikipedia.org/wiki/Step_response) and
the [impulse response](https://en.wikipedia.org/wiki/Impulse_response), almost entirely a
re-spelling of machinery that already existed. The response variable `t` is free in the result,
so it can be evaluated, plotted with `sample`, or differentiated like any other expression.

## Frequency response

```scala mdoc
bode(tf("1/(s+1)"), s, 1.0)
nyquist(tf("1/(s+1)"), s, 1.0)
```

`(magnitude, phase-in-radians)` — the data of a
[Bode plot](https://en.wikipedia.org/wiki/Bode_plot) — and `(real, imaginary)` — the data of
a [Nyquist plot](https://en.wikipedia.org/wiki/Nyquist_stability_criterion) — one
computation presented two ways, the
[frequency response](https://en.wikipedia.org/wiki/Frequency_response) at one `ω`.
At the corner frequency of a first-order lag the magnitude is `1/√2` (−3 dB) and the phase
−45°, as it should be. The whole of the frequency response is a single substitution `s → iω`
riding the existing complex closure; no new arithmetic was written for it.

An integrator has no finite response at `ω = 0`, and that is reported as absence rather than a
fabricated infinity:

```scala mdoc
bode(tf("1/s"), s, 0.0)
```

### Sweeping a band

`bode` and `nyquist` answer for **one** frequency. A diagram needs a vector, and it needs two
things that a plain `sample` cannot give it:

```scala mdoc
frequencyResponse(tf("1/(s+1)"), s, 0.1, 10.0, 5, new Environment())
```

`(ω, magnitude in dB, phase in degrees)` — dB and degrees because that is what a Bode plot
*is*; the raw pair stays available from `bode` itself.

**The grid is geometric, not linear.** A frequency response is read across decades, so a
linear grid of 200 points over `0.01 .. 100` would put 199 of them in the last decade and none
near a corner at `0.1` — the interesting part of the curve is exactly the part it fails to
resolve.

**The phase is unwrapped**, and this is the substance. `atan2` has principal value `(−π, π]`,
so a swept curve jumps a full turn wherever it crosses the branch cut. That jump is an artefact
of the arctangent, not of the plant. A third-order lag tends to −270°:

```scala mdoc
frequencyResponse(tf("1/(s+1)^3"), s, 1.0, 100.0, 3, new Environment()).map(_._3)
```

A raw sweep would report the last of those as `+90`. One caveat worth stating: unwrapping
cannot tell a genuine half-turn step from a grid too coarse to resolve a fast one, so a sparse
sweep across a lightly damped resonance can unwrap the wrong way — the remedy is points.

`nyquistSweep` reads the same grid and returns `(real, imaginary)`, the one sweep presented
two ways that `bode` and `nyquist` already are.

Both take an `Environment`, so a plant carrying a bound parameter folds — which is what lets
the [browser REPL](https://lycogrypho.github.io/Leonardo/app/) draw a diagram from a session
where you wrote `K := 10` first. There, `bode G s 0.01 100` and `nyquist G s 0.01 100` draw
them.

## State space

A [state-space model](https://en.wikipedia.org/wiki/State-space_representation) is a `1×4`
row of matrices — the same shape `lu`, `qr` and `eig` return — so `at(m, 1, k)` indexes it
and a session `:save` round-trips it with no new machinery.
[Controllability](https://en.wikipedia.org/wiki/Controllability) asks whether the input can
steer every state; [observability](https://en.wikipedia.org/wiki/Observability) whether the
output can distinguish them:

```scala mdoc
controllable(tf("[[0, 1], [-2, -3]]"), tf("[[0], [1]]"))
controllable(tf("[[1, 0], [0, 2]]"), tf("[[1], [0]]"))
```

Observability is *defined* as controllability of the dual pair `(Aᵀ, Cᵀ)` rather than restated,
so the two can never disagree. At the prompt both also take the model row (`controllable(sys)`),
and `ctrb(A, B)` / `obsv(A, C)` return the controllability and observability matrices themselves,
a number read as a `1×1` matrix.

Both answers are **independent of the units the model is written in**, which is less obvious
than it sounds. Rank is decided by QR of the transposed controllability matrix, not by
`det(M·Mᵀ)` against a threshold: a determinant scales like `‖M‖^(2n)`, so with the older test
the same plant with `B` in millivolts rather than volts came back *uncontrollable*. Scaling
`B` cannot change which states the input can reach, and the tests pin that it does not.

**Between a model and its transfer function.**  `ss2tf(sys, s)` gives `G(s) = C·(sI − A)⁻¹·B + D` for a
model row `sys`.  It answers one expression for one input and one output, so `step(ss2tf(sys, s), s, t)`
composes; otherwise it answers a matrix, a row per output.  The resolvent is computed over the rationals, by the
[Faddeev–LeVerrier](https://en.wikipedia.org/wiki/Faddeev%E2%80%93LeVerrier_algorithm) recurrence, and each
cell is reduced exactly.  So a mode the input cannot reach, or the output cannot see, cancels with no threshold.
An exact model gets the exact fraction, from the highest power down, and a decimal one a monic denominator.
Exact arithmetic grows with the order, and faster for decimal cells, which enter by their binary values: past
`Limit.MaxExactResolventWork` `ss2tf` declines with a note (about eight states of decimals, twelve of small fractions).
`tf2ss(G, s)` goes the other way, to the
[controllable canonical form](https://en.wikipedia.org/wiki/State-space_representation#Canonical_realizations).
`A` is the companion matrix with `−a₀ … −aₙ₋₁` in its last row, `B = [0 … 0 1]ᵀ`, and `D` is the direct term of a
biproper `G`.  Since `G` is reduced first, the realisation is minimal.  MATLAB's `tf2ss` numbers the states the
other way round; the transfer function is the same.  An improper `G`, a constant one (it has no state) and a
non-rational one decline with a note.

```
> sys := stateSpace([[0, 1], [-2, -3]], [[0], [1]], [[1, 0]], [[0]])
> ss2tf(sys, s)                              (under exact on: 1/(s^2 + 3*s + 2))
> tf2ss((s + 3)/(s^2 + 3*s + 2), s)          (under exact on: [[[[0, 1], [-2, -3]], [[0], [1]], [[3, 1]], [[0]]]])
> expm([[0, 1], [-2, -3]]*t)                 (the state transition matrix, in closed form)
```

**`expm(A*t)`** with a free `t` is the state transition matrix in closed form: each cell is the inverse Laplace
transform of the same cell of `(sI − A)⁻¹`, exact for an exact `A`, with `cos` and `sin` for a complex pair.  See
[Matrices](matrix.md) for what the operand may be.

## Pole placement and the root locus

`acker(A, B, poles)` is [pole placement](https://en.wikipedia.org/wiki/Full_state_feedback) for a
single-input plant by [Ackermann's formula](https://en.wikipedia.org/wiki/Ackermann%27s_formula),
`K = eₙᵀ·C⁻¹·φ(A)`, in the **`u = −K·x`** convention `dlqr` uses below, so `A − B·K` has the
requested eigenvalues. The poles are `(re, im)` pairs, closed under conjugation. The double
integrator with its closed-loop poles at `−1 ± i`:

```scala mdoc
acker(_MatrixValue(2, 2, Array(0.0, 1.0, 0.0, 0.0)), _MatrixValue(2, 1, Array(0.0, 1.0)),
      Vector((-1.0, 1.0), (-1.0, -1.0)))
```

The formula is badly conditioned as the order grows, so the gain is **certified** before it is
returned: the eigenvalues of `A − B·K` are computed and each must match a requested pole within
`10⁻⁶` of the problem's own scale (the larger of `‖A‖` and the poles' moduli). A gain that misses
is `None`, and so are a plant with several inputs or one that is not controllable, and poles not
closed under conjugation. At the prompt the poles are a row: `acker(A, B, [[-1 + i, -1 - i]])`.

`rootLocus(G, s, gains)` is the [root locus](https://en.wikipedia.org/wiki/Root_locus_analysis):
the closed-loop poles of `K·G` under unity negative feedback — the roots of `den + K·num` — at
each gain, as **continuous branches**, one per pole:

```scala mdoc
rootLocus(tf("1/(s*(s+2))"), s, Vector(0.5, 1.0, 2.0)).map(_.size)
rootLocus(tf("1/(s*(s+2))"), s, Vector(2.0))
```

The matching is the substance. A root finder returns its roots in no particular order, and the
order changes wherever two roots meet — at every breakaway point, here at `K = 1` — so joining
the `i`-th root of one gain to the `i`-th of the next would cross-connect the branches. Each gain's
roots are matched to the previous gain's by nearest continuation, the closest pair first. A gain
where the degree drops, or the roots do not resolve, is dropped from **every** branch at once, so
no later point pairs with the wrong partner. `rootLocusSweep` builds the gain grid (geometric when
it starts above zero, since a locus is read across decades of gain) and adds the open-loop poles
and zeros, which is what the [browser REPL](https://lycogrypho.github.io/Leonardo/app/) draws with
`rlocus G s kMin kMax [n]`. An improper `G` is declined.

## Linearising a nonlinear model

A grey-box plant `x' = F(x, u)`, `y = G(x, u)` reaches the linear machinery above through its
[linearisation](https://en.wikipedia.org/wiki/Linearization) at an operating point.
`linearize(F, G, x, u, x0, u0)` returns the state-space row `[[A, B, C, D]]` with
`A = ∂F/∂x`, `B = ∂F/∂u`, `C = ∂G/∂x` and `D = ∂G/∂u` at `(x0, u0)`, so
`A, B, C, D := linearize(…)` binds the four. Here the pendulum at rest:

```scala mdoc
tf("linearize([[x2], [-sin(x1) + u]], [[x1]], [[x1], [x2]], u, [[0], [0]], 0)").eval(env).toExpression.toString
```

The state and input names are an **ordered tuple** — a column of names, or one bare name — and
the column order of `A` is the order given, never inferred. At a point that is not an
equilibrium the model needs its offsets too: `linearize(…, affine)` appends `F0 = F(x0, u0)` and
`G0 = G(x0, u0)`, giving `[[A, B, C, D, F0, G0]]` for `x' ≈ A·δx + B·δu + F0`. A point with a free
parameter gives a symbolic linearisation, and exact input stays exact.

It **declines rather than linearising where the model is not defined**: a point outside the
domain of `F` or `G` (`ln` of a negative), and a value or derivative that is not a real number
there (`abs(x)` has no derivative at `0`), each with the entry named.

## Prediction matrices for MPC

A [model-predictive controller](https://en.wikipedia.org/wiki/Model_predictive_control) writes
the outputs over a prediction horizon `Np` as `Y = Φ·x + Γ·U`, where `U` holds the next `Nc`
input moves. `mpcMatrices(A, B, C, Np, Nc)` returns the row `[[Phi, Gamma]]` — the `lu`/`stateSpace`
shape, so `Phi, G := mpcMatrices(…)` binds both at the prompt:

```scala mdoc
tf("mpcMatrices(0.5, 1, 1, 3, 2)").eval(env).toExpression.toString
```

`Φ` stacks `C·Aⁱ` for `i = 1..Np`; `Γ`'s block `(i, j)` is `C·Aⁱ⁻ʲ·B` below the diagonal and zero
above it. **The last column accumulates**: past `Nc` the last move is *held*, so that column is
`Σ C·Aᵏ·B` — the `1.5` above is `1 + 0.5`. That is stated because the other common convention,
moves beyond `Nc` set to zero, gives a different `Γ` for the same plant. A number is read as a
`1×1` matrix, as here; a name with no value yet is never guessed to be one. The matrices are
built from ordinary products and the block-matrix words (`hcat`, `vcat`, `blkdiag`, `kron`,
`submatrix` — see [Matrices](matrix.md)), so exact input gives exact `Φ` and `Γ`.

### From a program: the MPC building blocks

A controller running in a loop needs numbers, not expressions, so the library also offers the
pieces of an MPC step as Scala functions (no prompt form):

- `mpcPrediction(A, B, C, Np, Nc, limits)` gives `Φ` and `Γ` as dense matrices, in the convention
  above; `mpcIncrementalPrediction` the `Δu` form `y = Φ·x + Ψ·u(k−1) + Θ·Δu`, in which the input
  weight acts on the moves and a constant reference is tracked without offset.
- `mpcQp(prediction, Q, R, reference, x, uPrev, bounds, limits)` assembles the
  [quadratic programme](https://en.wikipedia.org/wiki/Quadratic_programming) `½ zᵀHz + fᵀz`,
  `H = 2(ΓᵀQ̄Γ + R̄)` before any terminal or slack terms, with bounds on `u`, `Δu` and `y` (an `MpcBounds`, `±∞` for an entry with
  none, and an infinite bound is no row at all); output bounds may be **soft**, one slack per output
  with a linear and a quadratic penalty `ρ₁·s + ρ₂·s²`, so a disturbance that makes them
  unreachable relaxes them instead of leaving no answer, and once `ρ₁` exceeds the bound's
  multiplier no slack is used while the hard problem is feasible. `solve(warm, env)` solves it
  through the certified `qpSolve` of [Optimization](optimization.md#quadratic-programming) and
  returns the input to apply now, the moves and the slacks; its `qp.active` is the **warm start** of
  the next cycle, which changes the iteration count and never the answer.
- In a control loop, **prepare once per model and tuning**: `mpcQpPrepared(prediction, weights, bounds,
  limits)` builds the Hessian, the constraint rows and the QP's factor of `H`, and its
  `at(reference, x, uPrev, bounds)` forms each cycle's programme from the linear term and the
  right-hand sides alone — the programme `mpcQp` builds, solving to the same bits, for less work and
  far less allocation. The bounds given to `mpcQpPrepared` fix the **shape**: which of `u`, `Δu` and
  `y` are bounded, which entries are finite, and the soft outputs; `at` takes new finite values and
  refuses another shape, since a bound turning finite adds a row and makes another programme. `at`
  also takes this cycle's **targets** — `inputTarget`, `positionTarget`, `terminalTarget` — each
  replacing the prepared one: a target enters only the linear term, so a steady state that moves
  every cycle (the target layer's below) needs no new preparation. A target whose cost the prepared
  weights do not carry is refused.
- `augmentDisturbance(A, B, C, Bd, Cd, env)` — or `inputDisturbanceModel` / `outputDisturbanceModel`
  — adds integrating disturbances, declining an augmentation the outputs cannot observe (an output
  disturbance on a plant with an integrator, say): `(A, C)` must be detectable and
  `[[A − I, Bd], [C, Cd]]` of full column rank, both decided by singular values, never a
  determinant. `disturbanceObserver` gives its [Kalman filter](https://en.wikipedia.org/wiki/Kalman_filter) gain, and
  `steadyStateTarget` the `(x_s, u_s)` that brings the outputs to the setpoint given the disturbance
  estimate, or the closest reachable one under input bounds. Together they remove the steady-state
  offset a mismatched model leaves.
- With **more inputs than setpoints**, many steady states meet the setpoints, and `steadyStateTargets`
  is the **target layer** that chooses one: `steadyStateTargets(model, spec, uBounds, u, env)` takes a
  state-space model (`StateSpaceSteadyState`, the disturbance estimate included) or a steady-state gain
  (`GainSteadyState(G, y0, u0)`, `y_s = y0 + G·(u_s − u0)`), and a `TargetSpec` of **priority levels**,
  each a group of `Setpoint`s and **output bounds** (`OutputBound`, such as a pressure drop at most
  1.8) with weights inside the level. The first level is met as closely as the input bounds allow, each
  later one without giving up anything an earlier one achieved; then the inputs' **resting values**
  (`RestingValues(u_rest, S)`); last the smallest move from the current input `u`, so the target is
  unique and does not jump between equivalent points from cycle to cycle. `TargetSpec.of` puts every
  output bound first. The answer `TargetLayer(x, u, y, unmet)` names every goal it could not meet — a
  setpoint a fouled filter cannot hold, say — which is a report, not a failure. `steadyStateTarget` is
  its one-level case. Each level is one certified `qpSolve`, and what it achieved is **held** by two
  inequalities within the rounding of the output's own terms — never by a tolerance on a squared
  cost, which would be a claim about its units.
- A target layer asked every cycle is **prepared once**: `steadyStateTargetsPrepared(model, spec,
  uBounds, env)` fixes the model's matrices, each goal's kind, output and weight, the resting weight
  and which input bounds are finite, and its `at(model, spec, uBounds, u, env, from)` answers a cycle
  exactly as `steadyStateTargets` does, to the bit, reusing each level's prepared QP. With `from` the
  previous cycle's target the first level starts there when it is still feasible — cheaper, and
  certified to the same tolerance, but dependent on the previous answer inside the held band; with
  `from = None` (the default) the answer depends on this cycle's data alone.
- `mpcQp` also takes an `MpcWeights` record: a weight per step or one for all, a **terminal cost** on
  `x(k+Np)` (its prediction from `mpcTerminalPrediction`) and, in the absolute form, an **input target**
  `u_s`. Without `u_s` the absolute form's `R` pulls every input towards zero, so a plant that needs a
  non-zero steady input is tracked with an offset. The stage cost already counts `y(k+Np)`, so the
  terminal weight that turns an unconstrained MPC into the LQR law is `P − CᵀQC`, `P` from `dlqr`.
- `arx2nmss(model, nk)` realises an ARX model with the **measured** state `[y(k), …, u(k−1), …]`, and
  `arx2nmssIncremental` the same in increments with `y(k)` appended, so a controller on either needs no
  observer (`nk = 0` is declined: `y(k+1)` would need `u(k+1)`); `minreal(A, B, C, D, env)` reduces
  any [realisation](https://en.wikipedia.org/wiki/Realization_%28systems%29) to the states that reach its
  input-output map, by the [Kalman decomposition](https://en.wikipedia.org/wiki/Kalman_decomposition)
  over orthonormal bases of the controllable and observable subspaces. It is **certified**: the
  reduced model's Markov parameters `C·Aᵏ·B` must agree with the original's against the largest of
  them, or the call declines with the disagreement; a transfer function that is `D` alone has no
  state to keep and is declined too. It is exact reduction, not balanced truncation, which
  approximates.
- **Relay autotuning** ([Åström–Hägglund](https://en.wikipedia.org/wiki/Relay_feedback)):
  `relayStep(e, state, d, hysteresis)` is one sample of a relay, `±d` with a band of half-width `ε` in
  which it holds its side, state in and new state out. Put in the loop in place of the controller, it
  drives the plant into a limit cycle, and `relayAnalyze(t, y, d, hysteresis)` reads the recorded output:
  the period `Pu` and `Ku = 4d/(π·a)` from the amplitude `a`, over the last three complete cycles, so a
  settling transient before them is ignored. It **declines** a record with fewer cycles, cycles whose
  periods or amplitudes differ by more than 5 % (an oscillation still growing or decaying is not a limit
  cycle), and a hysteresis as wide as the oscillation. **With hysteresis the cycle is not at the phase
  crossover**: the relay's describing function puts it where `G` has phase `−π + arcsin(ε/a)`, which the
  answer reports beside `Ku` — the ultimate point is the `ε = 0` case. The describing function is an
  approximation: on `1/(s+1)³` the loop reads `Ku = 7.71`, `Pu = 3.70` against the true `8` and `3.628`.
- **A discrete PID** ([PID controller](https://en.wikipedia.org/wiki/PID_controller)), state in and new
  state out: `pid(PidParams(kp, ki, kd, tf, ts, method, …))` validates the parameters, in the
  **parallel** form `Kp·(b·r − y) + Ki·∫(r − y) + Kd·s/(1 + tf·s)·(c·r − y)`, and
  `PidParams.ideal(kp, ti, td, n, ts, method)` / `PidParams.series(kc, ti, td, n, ts, method)` convert
  from the other two (the ideal form cannot hold a pure integral controller, which is why the stored form
  is the parallel one). The discretisation is always named — forward Euler, backward Euler or Tustin —
  and with no limit active the controller **is** `c2d` of the continuous PID by that method. Setpoint
  weights `b` and `c` (`c = 0` is derivative on the measurement), output limits, a rate limit,
  anti-windup by clamping or back-calculation (which treats the rate limit as a limit too), and a
  positional or velocity form; the velocity form stores no integral, cannot wind up, and takes no
  anti-windup. `pidStep(P, state, r, y)` is one sample; `pidInit(P, u0, r, y)` is the state from which the
  next step outputs exactly `u0` (a switch to automatic), `pidTrack(P, state, uApplied)` lets the
  integrator follow an output applied from outside, and `pidRetune(P, P', state, r, y)` changes the
  parameters with no jump. Each **declines** what it cannot do rather than jump: a controller with no
  integral action cannot absorb a difference, and forward Euler with `Ts ≥ 2·tf` is refused because it makes
  the derivative filter unstable.
- **A first-order-plus-dead-time model** `K·e^(−θs)/(τs + 1)` from a step test:
  `fopdtFit(t, y, u, method)` reads the step from the input record `u` and answers `Fopdt(k, tau, theta)`.
  `twoPoint` uses the times the response crosses 35.3 % and 85.3 % of its change, interpolated between
  samples, with Sundaresan–Krishnaswamy's constants **unrounded** (`τ = (t₂ − t₁)/ln(0.647/0.147)`), so
  a true FOPDT is recovered exactly; the printed `0.67` and `1.3`/`0.29` would put `θ` 6 % high.
  `lsq` fits the whole response with `curveFit`, started from the two-point reading. On a plant that is
  no FOPDT the two differ in what they keep: `twoPoint` takes the gain from the final value, `lsq` fits
  it with the curve (on `1/(s+1)³`: `(1, 1.78, 1.33)` against `(1.003, 2.02, 1.12)`). It **declines** a
  record that is not one step, a response that does not change, has not settled or crosses a reading
  level twice, and a negative dead time. `fopdtStep(m, times)` is the model's step response;
  `fopdtDiscrete(m, Ts)` is its zero-order-hold model with a **fractional** dead time (the modified
  z-transform), as the `dlsim` matrices and as the transfer function in `z`. `c2d` cannot give it, a
  dead time being no rational `G`; at `θ = 0` the two agree.
- **A second-order-plus-dead-time model** `K·e^(−θs)/((τ₁s + 1)(τ₂s + 1))`, overdamped:
  `sopdtFit(t, y, u)` reads the record as `fopdtFit` does and fits by least squares. The textbook step
  response cancels as the two time constants meet, so the fit is written in the poles' mean and spread,
  and the critically damped model is fitted beside it: the best SOPDT of `1/(s+1)³` is critically
  damped, `(1.0009, 1.276, 1.276, 0.489)`, not the half rule's `(1, 1.5, 1, 0.5)`.
- **PID tuning rules**: `tunePid(model, rule, n, ts, method)` answers the `PidParams` of a named rule
  — SIMC (a PI on an FOPDT, the series-form PID on an SOPDT, `τc` defaulting to `θ`), IMC (the PID on
  an FOPDT, `λ` defaulting to `θ`), Ziegler–Nichols' reaction curve (on an FOPDT) and ultimate gain, and
  Tyreus–Luyben (on an `UltimatePoint(ku, pu)`, which a relay test gives). `n` is the derivative filter's
  divisor. A rule given a model it does not read **declines** with what it reads, and the reaction
  curve declines a plant outside `0.1 ≤ θ/τ ≤ 1`, the range in the answer.
- **Interaction of a square multivariable plant**, from its steady-state gains `G`: `rga(G, env)` is
  the relative gain array `G ∘ (G⁻¹)ᵀ`, whose rows and columns sum to 1; `niederlinski(G, pairing, env)`
  is Niederlinski's index of a pairing (output `i` with input `pairing(i)`, 0-based); and
  `staticDecoupler(G, pairing, env)` is the `D` that makes `G·D` diagonal with the paired gains on it.
  **For a pairing off the diagonal the index is the determinant of the permuted matrix**, whose sign is
  the permutation's: on the Wood–Berry gains `[[12.8, -18.9], [6.6, -19.4]]` the diagonal reads `0.4977`
  and the anti-diagonal `−0.9907` (unstable, whatever the tuning), where `det(G)/(g₁₂·g₂₁)` would read
  `+0.9907`. Exact on exact gains; a singular `G` (by its singular values, relative to the largest)
  is declined.
- **A multivariable PI** from the gains: `mimoPi(G0, Davison | PenttinenKoivo(CB), ε, δ, env)` gives
  `Kp` and `Ki` of `u = Kp·e + Ki·Σe` — Davison's `Kp = δ·G0⁻¹`, `Ki = ε·G0⁻¹`, or Penttinen and
  Koivo's `Kp = δ·(CB)⁻¹`, `CB` the first Markov parameter (`firstMarkovParameter(B, C, D)`, which
  declines `D ≠ 0`). **`ε` and `δ` must be given**: both scale with the plant's speed, and Davison's
  theorem promises a stable range `0 < ε < ε*` without saying where `ε*` is — find it from the
  closed-loop eigenvalues, or search it.
- A model whose **input is already an increment** — `arx2nmssIncremental`'s, or any model that keeps
  `u(k−1)` in its state — is predicted with `mpcAccumulatedPrediction(A, B, C, Np, Nc, limits)`. Its
  moves are increments, so `mpcQp` reads the `u` bounds as bounds on the actuator **position**
  `u(k−1) + Δu(k) + … + Δu(k+j)` and the `Δu` bounds as bounds on the moves, exactly as in the
  incremental form. **Do not give such a model to `mpcPrediction`**: that holds the last move over the
  rest of the horizon, which for an increment is a ramp of the input, and its `u` bounds would then
  bound the increments while nothing bounds the position.
- In the two forms whose moves are increments, `R` weighs the moves and nothing weighs where the
  actuator sits. `MpcWeights.positionTarget` adds `Σ ‖u(k+j) − u_s‖²_S` on the positions, which settles
  a plant with more inputs than setpoints: one input as low as possible, say, and the others left to
  hold the outputs.

One cycle of a controller on the plant `x⁺ = 0.5·x + u`, `y = x`, with `|u| ≤ 0.8`, starting at
rest and asked for `y = 1`, whose steady input is `u_s = 0.5`: prepared once, then formed with this
cycle's state and target and solved. Reaching the setpoint at once needs a first move near `1`, so
it stops at its bound, which the active set reports — the set to hand the next cycle as its warm start:

```scala mdoc
val box   = MpcBounds(u = Some((Vector(-0.8), Vector(0.8))))
val cycle = for
  pred <- mpcPrediction(_MatrixValue(1, 1, Array(0.5)), _MatrixValue(1, 1, Array(1.0)),
                        _MatrixValue(1, 1, Array(1.0)), 10, 3, env.limits)
  prep <- mpcQpPrepared(pred, MpcWeights(Vector(_MatrixValue(1, 1, Array(1.0))),
                                         Vector(_MatrixValue(1, 1, Array(0.1)))), box, env.limits)
  qp   <- prep.at(Vector(1.0), Vector(0.0), Vector(0.0), box, inputTarget = Some(Vector(0.5)))
  sol  <- qp.solve(Set.empty, env)
yield (sol.input, sol.qp.active)
```

The target layer, with a priority it cannot fully satisfy: one input, a pressure drop `y₁ = 2u`
kept at most `1.8`, and a flow `y₂ = u` asked to reach `1`. The bound comes first, so the flow
stops at `0.9`, and the setpoint it could not meet is named rather than hidden:

```scala mdoc
steadyStateTargets(
  GainSteadyState(_MatrixValue(2, 1, Array(2.0, 1.0)), Vector(0.0, 0.0), Vector(0.0)),
  TargetSpec(Vector(Vector(TargetGoal.OutputBound(0, Double.NegativeInfinity, 1.8)),
                    Vector(TargetGoal.Setpoint(1, 1.0)))),
  None, Vector(0.0), env
).map(t => (t.u.map(v => math.rint(v * 1e6) / 1e6 + 0.0), t.unmet))
```


## Identifying a model from data (ARX)

A black-box model can be learned from recorded inputs and outputs —
[system identification](https://en.wikipedia.org/wiki/System_identification). An
[ARX model](https://en.wikipedia.org/wiki/Autoregressive_model#Variants) is written here in the
**predictor form**

`y[k] = a₁·y[k−1] + … + a_na·y[k−na] + b₁·u[k−nk] + … + b_nb·u[k−nk−nb+1]`

and **the sign of `a` is stated because it cannot be inferred**: MATLAB's `arx` writes
`A(q) = 1 + a₁q⁻¹ + …`, so its coefficients are the negatives of these (`a_MATLAB = −a`). The
predictor sign is the one every recurrence and regression in this library already uses.
`arx(u, y, na, nb, nk)` fits `[[a, b]]` by [least squares](https://en.wikipedia.org/wiki/Least_squares)
(QR of the regressor matrix, never the normal equations); here noise-free data from
`y[k] = 0.8·y[k−1] + 0.5·u[k−1]`:

```scala mdoc:silent
val u = Vector.tabulate(40)(k => math.sin(0.7 * k) + ((k * 7919) % 11 - 5) / 5.0)
val y = u.indices.foldLeft(Vector.empty[Double]) { (acc, k) =>
  acc :+ (if k == 0 then 0.0 else 0.8 * acc(k - 1) + 0.5 * u(k - 1))
}
```

```scala mdoc
arx(_MatrixValue(1, 40, u.toArray), _MatrixValue(1, 40, y.toArray), 1, 1, 1, env)
```

`u` is `m×N` (a row per input) or `N×m`, so a plant with several inputs fits in one call and
`b` comes back `nb×m`, a column per input. **The delay
`nk` is an argument of the converters**, visible where it acts, so `b` holds exactly what was
estimated: `arx2tf(a, b, nk, z)` gives the discrete transfer function, whose pole is the `0.8`
above, and `arx2ss(a, b, nk)` a state-space row `[[A, B, C, D]]` (the observer canonical form).

```scala mdoc
arx2tf(Vector(0.8), Vector(Vector(0.5)), 1, z).map(_.map(_.toString))
arx2tf(Vector(0.8), Vector(Vector(0.5)), 1, z).toOption.flatMap(gs => poles(gs.head, z))
```

**It declines data that does not excite the model** rather than fitting it. The regressor
matrix must have full numerical rank at the session precision — the relative tolerance `rank`
uses — before least squares is asked: QR alone answers a barely varying input with numbers
that describe rounding, not the plant. A series too short for the orders declines too, and the
REPL says which. With `na = 0` there is no `a`, and `arx` returns `0` in its place, the
absent-group convention of `qp`.

**Several outputs are one model, not one call each.** With `y` `p×N` (a row per output; the
samples run along the longer side, so a row or a column is still one output) each output is
regressed on the past of *every* output, and the model is
`y[k] = A₁·y[k−1] + … + B₁·u[k−nk] + …` with `p×p` blocks `Aᵢ` coupling the outputs — what a set
of single-output fits cannot see. `arx` then returns the blocks **stacked**: `a` is `(na·p)×p` =
`[A₁; A₂; …]` and `b` is `(nb·p)×m` = `[B₁; B₂; …]`, which at one output are exactly the shapes
above; with `na = 0`, `a` is `zeros(p, p)`, since a bare `0` would read as one output. The
converters recognise a model with several outputs by its `a`: `arx2tf` gives the `p×m` transfer
matrix `A(z)⁻¹B(z)` (up to six outputs, by cofactor expansion), and `arx2ss` the **block observer
form**, `p·max(na, nb + nk − 1)` states. That realisation is **not minimal** — it is exact and
simple, simulates identically, and `controllable` / `observable` show what is redundant. In
Scala the model is `arxMimo(u, y, na, nb, nk, env)`, an `ArxMimoModel` of blocks, which `arx2tf`
and `arx2ss` also take.

**The order `max(na, nk + nb − 1)` comes from the delay, which no data bounds**, so the converters
hold it: a realisation to `Limit.MaxArxModelOrder` (1000 states), and `arx2tf` to a fraction within
the expression depth limit, one level per power of `z` (degree about 196, or the determinant's
`p·n` for several outputs). Past them the call declines and says why; `arx2ss` realises what
`arx2tf` cannot write.

**Choosing the orders.** `arxOrderSelection(u, y, nas, nbs, nks, criterion, validation, env)` (Scala
only) fits every `(na, nb, nk)` of a grid and ranks them by the
[Akaike](https://en.wikipedia.org/wiki/Akaike_information_criterion) or
[Bayesian](https://en.wikipedia.org/wiki/Bayesian_information_criterion) information criterion or
Akaike's final prediction error — `AIC` (`N·ln V + 2d`), `BIC` (`N·ln V + d·ln N`) or `FPE`
(`V(1 + d/N)/(1 − d/N)`), `V` the determinant of the residual covariance and `d` the number of
coefficients — always named by the caller; given validation data, the loss is measured there. Every candidate is scored on the same
samples, so the losses compare; a candidate the data does not excite is skipped and listed with its
reason; and an exact fit beats any other, the fewest coefficients winning a tie, so noise-free data
from an ARX model returns its true orders. The grid is held to a work budget,
`Limit.MaxArxOrderWork`. A recursive estimate updated each cycle is `rlsUpdate` over numbers, one
step of [recursive least squares](https://en.wikipedia.org/wiki/Recursive_least_squares_filter)
with forgetting, state in and state out, which answers with the reason when it declines (`rls(…)`
at the prompt; see the [feature list](features.md)).

**Scoring a model on new data.** `arxPredictionError(model, nk, u, y, env)` (Scala only) gives each
output's root-mean-square **one-step** error and the residual series on any window, the model's own or
one it was not fitted on: every sample is predicted from the *measured* samples before it, which is the
loss the fit minimises and the order selection ranks by. `arxSimulationError` is the **free run**: only
the first samples are measured and every later output is the model's own, fed back, so an error the
one-step prediction forgets at each sample accumulates. That is the stricter test, and the relevant one
for a model that will predict over a horizon; a free run that leaves the finite numbers is declined.


## Simulating a discrete model

`dlsim(sys, u, x0)` runs `x[k+1] = A·x[k] + B·u[k]`, `y[k] = C·x[k] + D·u[k]` over the inputs
`u` (`m×N`, column `k` is `u[k]`) from `x[0] = x0`, and returns the outputs `p×N` — the
prediction-error metric a learned model is judged by. `sys` is the `[[A, B, C, D]]` row that
`stateSpace`, `linearize` and `arx2ss` all build; `x0 = 0` starts from rest, and `D = 0` means no
feedthrough. With the word `states` it returns `[[Y, X]]`, and `X` runs from `x[0]` to **`x[N]`**:
the final state is the one a simulation continues from, so a long run splits into calls with no
gap — where MATLAB's and scipy's `dlsim` stop at `x[N−1]`.

The identity that ties the two halves of this page together: a plant discretised by the
zero-order hold and driven by a unit step reproduces the continuous step response at the sample
instants.

```scala mdoc
c2dExact(tf("[[0, 1], [-2, -3]]"), tf("[[0], [1]]"), 0.1).flatMap { (ad, bd) =>
  dlsim(ad, bd, _MatrixValue(1, 2, Array(1.0, 0.0)), _MatrixValue(1, 1, Array(0.0)),
        _MatrixValue(1, 5, Array.fill(5)(1.0)), _MatrixValue(2, 1, Array(0.0, 0.0))).toOption
}.map(_._1.toVector)
stepResponse(tf("1/(s^2 + 3*s + 2)"), s, t).eval(env.withBinding("t", _Number(0.4))).toExpression.toString
```

An unstable model run long enough leaves the finite numbers; `dlsim` then declines and names the
step, rather than answering with a matrix of `Infinity`.

## LQR and the Kalman filter

`dare(A, B, Q, R)` solves the
[discrete algebraic Riccati equation](https://en.wikipedia.org/wiki/Algebraic_Riccati_equation)
`AᵀPA − P − AᵀPB(R + BᵀPB)⁻¹BᵀPA + Q = 0` for its **stabilising** solution, and
`dlqr(A, B, Q, R)` returns `[[K, P]]`, the gain of the
[linear–quadratic regulator](https://en.wikipedia.org/wiki/Linear%E2%80%93quadratic_regulator)
**`u = −K·x`** that minimises `Σ xᵀQx + uᵀRu`. The sign is stated because the literature also writes `u = K·x`. The scalar
case `A = B = Q = R = 1` gives the [golden ratio](https://en.wikipedia.org/wiki/Golden_ratio):

```scala mdoc
tf("dlqr(1, 1, 1, 1)").eval(env).toExpression.toString
```

The solver is structure-preserving doubling, which needs only products and inverses. Its answer is
**certified** twice: the equation's residual against the `=` tolerance, and the closed loop `A − B·K`
proved stable. So a problem with no stabilising solution is refused, never answered with one that
does not stabilise: `(A, B)` not stabilisable, or an unstable mode `Q` does not penalise. `R` must be
symmetric positive definite and `Q` symmetric positive semidefinite. `dlyap(A, Q)` solves the Stein
equation `A·X·Aᵀ − X + Q = 0`, the discrete
[Lyapunov equation](https://en.wikipedia.org/wiki/Lyapunov_equation), for a stable `A`, by the same
doubling. The problem is held to `Limit.MaxRiccatiOrder` (200 states).

**Under `exact on` a rational solution is answered exactly.**  A Riccati solution is algebraic in general, so no
exact kernel computes it, but a rational one can be recognised.  When all four operands of `dare` or `dlqr` are
exact, each cell of the decimal `P` is proposed as the simplest fraction within `10⁻⁹` of `P`'s size.  The
proposal is then proved in the rationals:
- the residual of the equation is exactly zero;
- `A − B·K` is stable by the exact Schur–Cohn test on its characteristic polynomial.

The stabilising solution is unique, so a proposal that passes is it, and one that fails is never answered: the
decimal answer stands.  LT's double integrator,
`dlqr([[1, 1/10], [0, 1]], [[1/200], [1/10]], [[1, 0], [0, 0]], [[1/10000]])`, answers `K = [[50, 10]]` and
`P = [[2, 1/10], [1/10, 3/200]]`.  The golden-ratio case above stays a decimal, since its solution is irrational.

The [Kalman filter](https://en.wikipedia.org/wiki/Kalman_filter) is the same equation in its dual
form. `kalmanGain(A, C, Qw, Rv)` returns
`[[M, P]]`: the steady-state measurement-update gain and the a priori error covariance. The model is
`x[k+1] = A·x + B·u + w`, `y = C·x + D·u + v`, with process noise `w ~ N(0, Qw)` and measurement noise
`v ~ N(0, Rv)`. Its refusal is the dual one, and the note says so in the filter's terms: `(A, C)` not detectable (a
mode the sensors never see, and that does not decay), or an unstable mode `Qw` does not excite.
`kalmanStep(xhat, P, u, y, sys, Qw, Rv)` takes one **update, then predict** step on the
model row and returns `[[xhat', P']]`, the prior for the next step, so its output is its next
input. Here a constant state, believed to be `0` with variance `100`, is measured as `2.9` with
unit noise; one step moves the estimate almost all the way to the measurement and shrinks
the variance below one:

```scala mdoc
val one = tf("kalmanStep(0, 100, 0, 2.9, stateSpace(1, 0, 1, 0), 0, 1)").eval(env).toExpression
one.toString
```

The covariance update is the Joseph form, which stays symmetric positive semidefinite under
rounding where the textbook `(I − M·C)·P` does not.

When `Qw` and `Rv` are not known, a program can estimate them from a record:
`alsEstimate(A, B, C, D, G, M, u, y, lags, burnIn, qwStructure, rvStructure, env)`, by
autocovariance least squares (Odelson, Rajamani and Rawlings). The record is run
through any stable filter gain `M` (the gain `kalmanGain` answers will do). The innovations'
autocovariances up to `lags` are linear in the unknowns, so their sample estimates are fitted by least
squares. Each covariance is `Scaled(M₀)` (one non-negative factor), `Diagonal` (each entry non-negative)
or `Full`. A full estimate that is not positive semidefinite is replaced by the least squares over the
positive semidefinite matrices, certified by its optimality conditions; when that cannot be certified within
the budget, the call is declined and the decline carries the unconstrained estimate. Unknowns the record
cannot tell apart are declined too. The answer is a statistical estimate
with its residual, not a certified one, and the work is held to `Limit.MaxAlsWork`.

## Discrete time

[Discretisation](https://en.wikipedia.org/wiki/Discretization) always names its method — the
[zero-order hold](https://en.wikipedia.org/wiki/Zero-order_hold) `Zoh` or the
[bilinear (Tustin) transform](https://en.wikipedia.org/wiki/Bilinear_transform) `Tustin`.
The same plant discretised the two ways has **different** discrete poles, so a silent
default would make two correct-looking answers disagree with no way to see why.

```scala mdoc
c2d(tf("1/(s+1)"), s, z, 0.1, Tustin).map(_.toString)
```

Tustin is exactly invertible, which is what makes the round trip return to where it started.
The result below is `2/(s+3)` with a factor of `-0.2` left in both numerator and denominator —
Leonardo does not cancel a common *numeric* factor out of a fraction, so read the value, not
the spelling:

```scala mdoc:silent
val back = c2d(tf("2/(s+3)"), s, z, 0.05, Tustin).flatMap(d2c(_, z, s, 0.05, Tustin))
```

```scala mdoc
back.map(_.toString)
back.map(_.eval(env.withBinding("s", _Number(1.0))))    // 2/(1+3) = 0.5
```

Five more methods cover the rest of the usual menu — the
[first-order hold](https://en.wikipedia.org/wiki/First-order_hold),
[impulse invariance](https://en.wikipedia.org/wiki/Impulse_invariance), the
[matched pole-zero method](https://en.wikipedia.org/wiki/Matched_Z-transform_method) and the
forward and backward [Euler](https://en.wikipedia.org/wiki/Euler_method) substitutions — each with
its convention stated:

| Method | Rule | Note |
|---|---|---|
| `Foh` | `(z − 1)²/(Ts·z) · Z{L⁻¹[G/s²]}`, the triangle hold | keeps the DC gain |
| `ImpulseInvariant` | `Ts · Z{g(n·Ts)}` | **aliases**: faithful only well below `π/Ts`; needs no direct feedthrough |
| `MatchedPoleZero` | roots mapped by `e^(s·Ts)`, all but one zero at infinity to `z = −1` | gain matched at low frequency, integrators included |
| `ForwardEuler` | `s = (z − 1)/Ts` | **can make a stable plant unstable**: pole `p` goes to `1 + p·Ts` |
| `BackwardEuler` | `s = (z − 1)/(Ts·z)` | keeps a stable plant stable |

Prewarped Tustin is not a method of its own but Tustin with a frequency, `c2dPrewarped(G, s, z,
Ts, w)`. It matches the continuous response *exactly* at `w`, where plain Tustin, which squeezes
the whole frequency axis into the Nyquist band, puts a filter's corner somewhere else. Forward
Euler shows its caveat on a fast pole:

```scala mdoc
c2d(tf("1/(s + 30)"), s, z, 0.1, ForwardEuler).flatMap(isStableDiscrete(_, z))
c2d(tf("1/(s + 30)"), s, z, 0.1, BackwardEuler).flatMap(isStableDiscrete(_, z))
```

`d2c` inverts the three substitutions — Tustin, both Euler methods — and `d2cPrewarped` the
prewarped one; the response equivalences and matched pole-zero would need a logarithm and are
declined.

Discrete stability is the **unit circle**, not the left half-plane — applying the continuous
rule to a z-domain function inverts the answer rather than degrading it:

```scala mdoc
isStableDiscrete(tf("1/(z - 0.5)"), z)
isStableDiscrete(tf("1/(z - 1.5)"), z)
```

Exact state-space discretisation uses the
[matrix exponential](https://en.wikipedia.org/wiki/Matrix_exponential) of the block matrix
`[[A, B], [0, 0]]·Ts`, **not** `B_d = A⁻¹(A_d − I)B`. That is a correctness matter: the block
form is defined for a **singular** `A`, and any system with an integrator has one.

```scala mdoc
c2dExact(tf("[[0, 1], [0, 0]]"), tf("[[0], [1]]"), 0.5)
```

## What it declines

The refusals are as much of the design as the features.

A [dead-time](https://en.wikipedia.org/wiki/Dead_time) term is not rational, so it has no
poles — and it is not silently [Padé](https://en.wikipedia.org/wiki/Pad%C3%A9_approximant)-approximated.
`pade` exists, and reaching for it is the user's decision:

```scala mdoc
poles(tf("exp(-2*s)/(s+1)"), s).map(_.mkString(", "))
```

An improper `G` has a step response containing an impulse at `t = 0` that the
inverse-transform tier does not represent, so it returns unevaluated rather than handing back
only the smooth part:

```scala mdoc
stepResponse(tf("s^2/(s+1)"), s, t).toString
```

A coefficient whose sign cannot be determined leaves stability undecided, rather than guessed:

```scala mdoc
isStable(tf("1/(s^2 + a*s + 1)"), s)
```

The three response equivalences — `zoh`, `foh` and `impulse` — sample the plant's time response
and [z-transform](https://en.wikipedia.org/wiki/Z-transform) it, and the z-transform table has no entry for a damped oscillation
`e^(an)·cos(bn)`.  **`foh` and `impulse` therefore decline a plant with a complex pole pair**, rather than
answer it in part.  `zoh` takes such a plant through state space instead (F_0493).  It realises `G` with `tf2ss`,
discretises `A` and `B` exactly by the exponential of the block matrix, where a complex pair is no harder than a
real pole, and reads `C·(zI − Ad)⁻¹·Bd + D` back with `ss2tf` in `z`.  `tustin`, `matched` and the two Euler
methods are substitutions and take such a plant unchanged.

Also absent, deliberately: `d2c` by zero-order hold (it needs a matrix logarithm), margin
*plots* (the numbers are here), multi-input pole placement (`acker` is Ackermann's single-input
formula), and a discrete [Kronecker delta](https://en.wikipedia.org/wiki/Kronecker_delta), which
`core` has no node for.

## From the REPL

```
> feedback(1/(s*(s+2)), 1, s)
> step(1/(s+1), s, t)
> impulse(1/(s+1), s, t)
> a, b := arx(u, y, 1, 1, 1)
> arx2tf(a, b, 1, z)
> A, B, C, D := arx2ss(a, b, 1)
> a2, b2 := arx(u, Y, 1, 1, 1)                 (Y 2 x N, two outputs: stacked blocks)
> arx2tf(a2, b2, 1, z)                          (the 2 x m transfer matrix)
> tfpoles(1/(s^2 + 3*s + 2), s)
> damp(1/(s^2 + 2*s + 5), s)                    (each pole with its ζ and ωn)
> re(tfpoles(1/(s^2 + 2*s + 5), s))              (re, im, arg, conj, abs: element-wise)
> isStable(1/(s^2 + 3*s + 2), s)
> isStableDiscrete(arx2tf(a, b, 1, z), z)
> c2d(1/(s+1), s, z, 0.1, zoh)
> A, B, C, D := stateSpace([[0, 1], [-2, -3]], [[0], [1]], [[1, 0]], [[0]])
> Y, X := dlsim(arx2ss(a, b, 1), u, 0, states)
> routhTable(1/(s^3 + 2*s^2 + 3*s + 4), s)
> controllable([[0, 1], [0, 0]], [[0], [1]])
> ctrb([[0, 1], [0, 0]], [[0], [1]])
> obsv([[0, 1], [0, 0]], [[1, 0]])
> acker([[0, 1], [0, 0]], [[0], [1]], [[-1 + i, -1 - i]])
> rlocus 1/(s*(s + 2)) s 0.1 10            (browser only: draws the locus)
```

`routhTable` keeps its Scala name at the prompt: `routh` shipped as a free variable name and
stays one.  At the prompt it builds the textbook array.  A row of zeros becomes the derivative of the auxiliary
polynomial from the row above; that polynomial's roots are roots of the denominator too, symmetric about the
origin.  A row that begins with zero is carried on with `eps`, a small positive number, and its first column is
read as `eps -> 0+`.  The name is `eps1` when `G` already uses `eps`.  A plant with one free parameter gives the
array in that parameter, for reading the range of a gain off its first column:

```
> routhTable(1/(s^3 + K*s^2 + 2*s + 1), s)      (first column 1, K, (2K - 1)/K, 1: stable for K > 1/2)
> routhTable(1/(s^3 + s^2 + 2*s + 2), s)        (row s^1 is all zeros: the roots ±i√2 come from s^2 + 2)
```

Each special row is named in a note.  A plant with two free names declines the table, also with a note.  The
Scala function `routhTable(g, s)` is unchanged and still stops at the first zero in the first column.  `controllable`/`observable` also take the model row, `controllable(sys)`, and
`acker` answers the gain of `u = −K·x` only after checking that `A − B·K` really has the
requested eigenvalues — Ackermann's formula is badly conditioned as the order grows.

**Under `exact on` an exact plant gets an exact answer.**  `feedback`, `series` and `parallel` give one
fraction in lowest terms with integer coefficients, written from the highest power down: `feedback(1/(s*(s+2)),
1, s)` is `1/(s^2 + 2*s + 1)`; `arx2tf` of a model with exact coefficients likewise (`arx2tf([[1/2]], [[1/2]], 1, z)` is
`1/(2*z - 1)`), in decimals past `Limit.MaxExactTfWork` (one input to order 24).  `kalmanStep` on an exact model takes an exact step, and `arx` on exact data with one output solves
its least squares exactly, so noise-free data gives back the model that made it; both answer in decimals past
`Limit.MaxExactMatrixWork`.  `routhTable`, `ctrb`, `obsv` and `acker` (with poles whose parts are whole
numbers) answer exact matrices, and Ackermann's formula needs no check when it is exact.  `c2d` by `tustin`,
`forward` or `backward` with an exact period is exact, as are `ztrans` and `invztrans` on exact input with rational
poles.  `zoh`, `foh`, `impulse` and `matched` stay decimal: their coefficients hold `exp(-a*Ts)`.  `step` and
`impulse` of an exact plant whose poles are rational or simple complex pairs are exact too: `step(1/(s^2 + 2*s + 5),
s, t)` is `1/5 - exp(-t)*(cos(2*t)/5 + sin(2*t)/10)`.

The poles and zeros are **`tfpoles`/`tfzeros`** at the prompt, because `zeros(r, c)` already
builds a zero matrix and `zeros(G, s)` could not be told from `zeros(3, n)`; in Scala they keep
the names `poles`/`zeros` used above. The roots come back as a row sorted by real part, then
imaginary part, or `false` when there are provably none. Every analysis word reads `G` with the session's bound
parameters but never with a binding of the frequency variable itself, and stays as written with
a note when it cannot answer. The `c2d` method is a word in that slot only — `zoh`, `tustin`,
`foh`, `impulse`, `matched`, `forward` and `backward` — and all but `impulse` stay free as names
(`impulse` is reserved, since `impulse(G, s, t)` is the impulse response). `tustin` may be followed by a prewarp
frequency: `c2d(G, s, z, Ts, tustin, w)`.

**`damp(G, s)`** answers one row `[p, ζ, ωn]` per pole, in `tfpoles`'s order: the damping ratio
`ζ = −Re(p)/|p|` and the natural frequency `ωn = |p|`, so a real stable pole has `ζ = 1` and an undamped pair
`ζ = 0`.  A pole at the origin declines the call with a note, because its ratio is `0/0`; MATLAB's `−1` there is
an artefact of `−cos(angle(0))`.  The parts of one pole, or of the whole row, are `re`, `im`, `arg`, `conj` and
`abs`, which map element by element: `abs(tfpoles(G, s))` is the natural frequencies.

**Under `exact on` the roots are exact when every one has an exact form.**  With exact coefficients, `tfpoles`,
`tfzeros` and `damp` divide out each rational root as often as it divides, then solve what is left when it is a
quadratic: two surds, or a conjugate pair of Gaussian rationals.  `tfpoles(1/(s^2 + 2*s + 5), s)` is
`[[(-1 - 2i), (-1 + 2i)]]`, and `damp` of it has `ζ = √5/5` and `ωn = √5`.  If even one root has no exact form (a
cubic with no rational root, or a pair whose imaginary part is a surd), the whole row stays in decimals, as with
`exact off`.  An exact complex value carries on through `+`, `-`, `*`, `/` and integer powers; `abs`, `re`, `im` and
`conj` of it stay exact, and so does `arg` on an axis or a diagonal.

The rest of the library's analysis has prompt forms too.  `dcgain(G, s)` reads `G(0)` after cancelling a common
factor, so `dcgain(s/(s*(s + 1)), s)` is `1`; a pole at the origin declines.  `bode(G, s, w)` and `nyquist(G, s,
w)` answer one frequency, as the Scala functions do: `[[magnitude, phase]]` with the phase in radians, and
`[[re, im]]`.  The bracket tells them from the browser's drawing commands.  `d2c(G, z, s, Ts, method)` inverts
`tustin`, `forward` and `backward`.  `c2d(sys, Ts, zoh)` discretises a model row exactly, so
`dlsim(c2d(stateSpace(A, B, C, D), 0.1, zoh), u, x0)` simulates a continuous model.

**`margin(G, s)`** answers the gain and phase margins of the open loop `G` as the row `[[Gm, wpc, Pm, wgc]]`,
MATLAB's order: the gain margin as a ratio, not in dB, at the phase-crossover frequency `wpc`, and the phase
margin in degrees at the gain-crossover frequency `wgc`.  The crossovers are the positive real roots of two
polynomials in `w`, `Im(N(iw)·conj D(iw)) = 0` and `|N(iw)|² = |D(iw)|²`, so no crossover between two grid
points is missed.  With several crossovers, the margin closest to instability is reported.  A margin that does not
exist, because the phase never reaches −180° or `|G|` never reaches 1, is `inf` in both its cells, with a note.
In Scala it is `margin(g, s): Option[Margins]`.

```
> margin(1/(s*(s + 1)*(s + 2)), s)      (Gm = 6 at √2 rad/s, Pm ≈ 53.4° at 0.446 rad/s)
> margin(2/(s + 1), s)                  ([[inf, inf, 120, 1.732]]: the phase never reaches -180°)
```

Note that `step` is **arity-overloaded**: `step(x)` is the
[Heaviside unit step](https://en.wikipedia.org/wiki/Heaviside_step_function), while
`step(G, s, t)` is the [step response](https://en.wikipedia.org/wiki/Step_response) of a
system.
