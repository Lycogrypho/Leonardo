# Changelog

Release-level history: one entry per tag, or per group of tags where the individual ones were
development markers rather than releases, or where a release changed only the documentation or
the presentation (layout, styling, branding) and no behaviour a user of the library or the REPL
could observe. Such a release is folded into the entry it follows and named in it, so it stays
findable without an entry of its own.

The per-issue record — every decision, what was rejected and why — is kept in `Done.md`, which
is maintainer-local and not published. **This file answers "should I upgrade?"; `Done.md`
answers "why is it like this?"**

Versions follow [early-semver](https://www.scala-lang.org/blog/2021/02/16/preventing-version-conflicts-with-versionscheme.html):
from 1.x upward the PATCH component promises binary compatibility and MINOR may break it.
That promise is **enforced** by [MiMa](https://github.com/lightbend-labs/mima) against the
previous release on every build, not merely declared.

**Only 3.7.1 and later reached Maven Central.** Earlier tags exist in the repository but were
never published to any artifact repository, so they are grouped by series rather than listed
one by one.

Each section's body is published verbatim as that tag's GitHub Release, extracted by
`.github/workflows/release.yml`. **Write the section before tagging**, and keep the heading in
the form `## <version>` or `## <version> - <date>` so the extractor finds it.

## 3.9.2 — unreleased

*Gathered for the next release; set its version and date before tagging.  Its number is decided at
release time from MiMa's report.*

**Number theory.**  Fifteen functions over whole numbers of any size, best used under `exact on`: `gcd` and `lcm` of two
or more numbers, `isprime`, `factorint` (rows `[prime, exponent]`, so `factorint(360)` is `[[2, 3], [3, 2], [5, 1]]`),
`totient`, `primepi` (the primes up to a bound, at most 10¹¹), `modinv`, `crt` (the Chinese remainder theorem),
`cfrac` (continued fractions), `farey`, `bernoulli`, `stirling1`, `stirling2`, `bell` and `partitions`.  `isprime` answers
only what is proven: a number above 3.3·10²⁴ that passes the test stays as written, with a note.  Each call runs under the
new budget `MaxNumberTheoryWork`, which stops a hard factorisation within about a second, and `primepi` under
`MaxPrimeCount`.  In Scala they are the package `numbertheory`.
**These fifteen names are now reserved**: a saved session or script that uses one as a variable (`bell := …`, which an
example of the documentation did, or `gcd := …`) no longer loads that line, and needs the variable renamed.

**Faster numeric `ode` and `minimize`.**  The right-hand side of a numeric `ode`, and the objective, gradient and
Hessian of `minimize`, are compiled once instead of being walked as trees at every step.  The answers are the same.  A
scalar `ode` takes about a third of the time, a system named by component 55–70% of it, `minimize` of ten or thirty
variables about half, and of a hundred about a third.

**Faster `derive` and `simplify` of long expressions.**  A sum of 150 terms differentiates about 40 times faster and
simplifies about 6 times faster: the hash their caches look a subexpression up by is computed once, where each node of
a long sum hashed everything below it.  The answers are the same.

**The Gaussian integral for any width.**  `integral(exp(-x^2/2), x, -inf, inf)` is `2.50663` (`√(2π)`), where only
`exp(-x^2)` closed: `exp` of a quadratic whose `x²` coefficient is a negative number integrates through `erf` by
completing the square, so the normal density integrates to `1` over the line and to its cdf over a half-line.  A
coefficient that is not negative, or not a number, leaves the integral as written with a note saying why.

**Exact distributions under `exact on`.**  A distribution whose parameters are exact stays exact:
`B := binomial(10, 1/2)` echoes `binomial(10, 1/2)`, where it was `binomial(10.0, 0.5)`.  The binomial, geometric,
hypergeometric and uniform answer `pdf`, `cdf`, `prob` (both forms), `quantile`, `expect`, `variance` and `median` as
exact fractions: `pdf(B, 3)` is `15/128`, `variance(hypergeometric(20, 7, 5))` is `273/304`, and with `X` bound to
`B`, `prob(X < 3)` is `7/128` and `expect(2*X + 3, X)` is `13`.  The poisson and the exponential answer their closed
forms, `λᵏ/k!·exp(−λ)` and `1 − exp(−λx)`, evaluated as the same expression typed at the prompt is, and have exact
moments.  Every other family, and anything past the exact work budgets, answers in decimals as before.  Each exact
query is charged against the new budget `MaxExactDistributionWork`, so a query far in a tail, such as
`cdf(poisson(2), 9999)`, answers in decimals within a fraction of a second instead of freezing the session.
`stddev` of an exact distribution is the exact root of its variance (`stddev(exponential(2))` is `1/2`), and
`variance(a*C + b, C)` squares a symbolic scale with an exact exponent under `exact on`, where it wrote `a^2.0`.
`expect` of a sum of random variables answers by linearity in every mode: with `X` and `Y` bound to distributions,
`expect(X + Y, X)` is `E[X] + E[Y]`.  A saved session writes an exact distribution under `exact on`.  In Scala the
value is `probability._ExactDistribution`.

**A note on `T[1, 1]` for a matrix `T`.**  `[a, b]` is an interval literal, so `T[1, 1]`, `T*[1, 1]` and
`[1, 1]*T` multiply `T` by the interval from 1 to 1 and answer `T` itself.  The answer is unchanged, but the REPL now
adds a note saying that `[1, 1]` was read as an interval, that an entry is `at(T, 1, 1)` and that a row is `[[1, 1]]`.

**The Laplace transform of a differential equation.**  `laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0)` is
`m·s²·Y + c·s·Y + k·Y = U`: a model in named unknown functions of `t` becomes an equation in their transforms, and
`solve(…, Y)` reads it, so a model reaches its transfer function.  `y'` and `y''` are read inside that call only,
and `'` stays a parse error elsewhere.  The initial values are the symbols `y0`, `dy0`, … unless the last argument
gives them: one value for all, or a row `[[y(0), y'(0)]]`.  A model that is not linear with constant
coefficients stays as written, with a note saying why.  `solve` now also reads a call that answers an equation.

**An exact complex number under `exact on`.**  `i` is exact: a complex value with rational parts stays exact
through `+`, `-`, `*`, `/` and integer powers, so `(1 + 2i)*(3 - i)` is `(5 + 5i)`; `abs`, `re`, `im` and `conj` of it are exact,
and `arg` is on an axis or a diagonal.  `tfpoles`, `tfzeros` and `damp` with exact coefficients answer exact roots when
every one has an exact form: `tfpoles(1/(s^2 + 2*s + 5), s)` is `[[(-1 - 2i), (-1 + 2i)]]`.  Otherwise the row stays in
decimals.  `rationalize` and `dyadic` now convert a complex value part by part, where they declined.  In Scala the
value is `core._ExactComplex`.

**The parts of a complex number, and `damp`.**  `re`, `im`, `arg` and `conj` are new functions, element-wise on a
matrix, so `re(tfpoles(G, s))` reads a row of poles.  On a real they keep its tier: `re(-1/3)` is `-1/3` and
`im` of it an exact `0` under `exact on`.  `arg(0)` stays as written with a note, since the angle of zero is
undefined.  `damp(G, s)` gives each pole with its damping ratio and natural frequency, one row `[p, ζ, ωn]` per
pole; a pole at the origin declines the call with a note.  **`re`, `im`, `arg`, `conj` and `damp` are now reserved
words**: a saved script that used `re` or `im` as a variable must rename it.

**Gain and phase margins.**  `margin(G, s)` gives `[[Gm, wpc, Pm, wgc]]`, MATLAB's order: the gain margin as a
ratio, the phase margin in degrees, and their crossover frequencies.  The crossovers are found as polynomial roots,
so none is missed between grid points.  A margin that does not exist is `inf` in both its cells, with a note.  In
Scala it is `control.margin(g, s): Option[Margins]`.  **`margin` is now a reserved word.**

**`time` at the prompt.**  `time <line>` runs an expression, an assignment or a command and adds its elapsed
wall-clock time as a note; the answer is the one the line gives alone.  The figure varies between runs.  **`time`
is now a reserved word**: a saved script that used it as a variable must rename it.

**An exact Riccati solution under `exact on`.**  `dare` and `dlqr` with exact operands answered a rational solution in decimals.  They now recognise it and prove it in the rationals: an exact zero residual, and `A − B·K` stable by an exact Schur–Cohn test.  Then they answer `P`, and `K`, exactly.  An irrational solution, or one that fails the proof, keeps the decimal answer.

**`c2d` by `zoh` for a complex pole pair.**  `c2d(1/(s^2 + 2*s + 5), s, z, 0.1, zoh)` declined, because the
sampled step response has no z-table entry.  It now goes through state space: `tf2ss`, the exact exponential of
the block matrix, then `ss2tf` in `z`.  The discrete step response equals the continuous one at every sample.
`foh` and `impulse` still decline such a plant.

**A model and its transfer function, and `expm(A*t)` in closed form.**  `ss2tf(sys, s)` gives the transfer
function `C·(sI − A)⁻¹·B + D` of a model row, in lowest terms: a mode the input cannot reach cancels exactly.
Its exact arithmetic is held to the new `Limit.MaxExactResolventWork` (about eight states of decimal cells, twelve
of small fractions); past it `ss2tf` declines with a note.
`tf2ss(G, s)` gives the controllable canonical realisation of `G` as a model row.  `expm(A*t)` with a free `t`
and a constant numeric `A` (at most 6×6) now answers the state transition matrix in closed form, exact for an exact
`A`, where it stayed as written.  Each declines with a note saying why.  In Scala they are `control.ss2tf`,
`control.tf2ss` and `transform.expmAt`.  **`ss2tf` and `tf2ss` are now reserved words.**

**The textbook Routh array.**  `routhTable(G, s)` now completes the two special cases.  A row of zeros is replaced
by the derivative of the auxiliary polynomial above it, and a row that begins with zero is carried on with `eps`, a
small positive number.  A note names each special row.  A plant with one free parameter, such as a gain `K`, gives a
symbolic array whose cells are rational functions of `K`.  Two free parameters decline the table, with a note.  A
regular table answers as before.

**The rest of the control analysis at the prompt.**  `dcgain(G, s)`, `bode(G, s, w)` and `nyquist(G, s, w)` at one
frequency, and `d2c(G, z, s, Ts, method)`, each over the Scala function of the same name.  `c2d(sys, Ts, zoh)`
discretises a state-space model row, the shape `dlsim` reads.  Each says why when it declines.  **`dcgain`, `d2c`,
`bode` and `nyquist` are now reserved**; the browser's drawing commands `bode G s lo hi` and `nyquist G s lo hi`
are unchanged.

**The ARX converters hold the model order.**  The order `max(na, nk + nb − 1)` comes from the delay, which no
data bounds:
- A delay near the largest integer wrapped and gave a wrong transfer function; it now declines.
- A large delay built a polynomial, or a matrix, of any size.  `arx2ss` and `arx2nmss` now stop at
  `Limit.MaxArxModelOrder` (1000 states).
- `arx2tf` stops at a fraction within the expression depth limit, a term per power (degree about 196).  Past that
  it overflowed the stack; it now declines and names `arx2ss`.
- Under `exact on`, `arx2tf` answers in decimals past `Limit.MaxExactTfWork` (one input to order 24), where a dense
  model of high order ran for hours.

The Scala converters gain `limits` overloads; the existing signatures keep the defaults.

**`kalmanGain` says why in the filter's terms.**  An estimator with no stabilising solution is now declined with
"(A, C) is not detectable, or (A, Qw^1/2) has an uncontrollable mode on the unit circle", where it was given the
regulator's reason about `(A, B)`.  `dlyap` says only that `A` is not stable, or that its stability could not be
proved.  When `A` is proved stable but the solution is past the `Double` range (`dlyap([[0.5]], [[1.5e308]])`),
`dlyap` now says so, with the new `RiccatiFailure.Overflow`, where it called `A` unstable.

**Exact control answers under `exact on`.**  An exact plant gets an exact answer: `feedback(1/(s*(s+2)), 1, s)`
is `1/(s^2 + 2*s + 1)`, where it was `1.0/(1.0 + 2.0*s + s^2.0)` with an offer to rationalize.  `feedback`,
`series`, `parallel` and `arx2tf` (of a model with exact coefficients) give one fraction in lowest terms with integer
coefficients; `kalmanStep` on an exact model takes an exact step; `arx` on exact single-output data solves its least
squares exactly; `qp` on exact data with a positive definite `H` answers the exact minimiser, its active set's KKT
system solved and certified over the rationals (a new budget, `Limit.MaxExactMatrixWork`, holds all three); `routhTable`, `ctrb`, `obsv`
and `acker` give exact matrices; `c2d` by `tustin`, `forward` or `backward` with an exact period, `ztrans` and
`invztrans` with rational poles answer exactly.  **A transfer function a control command builds is now written
from the highest power down**, in every mode.  `limit` reads a `c2d` call as its rational, so
`limit(c2d(G, s, z, 1/5, zoh), z, 1)` is the DC gain.

**`ztrans` reads every spelling of a geometric sequence.**  `ztrans(1/2^n, n, z)` and `ztrans(2^(-n), n, z)` are
`z/(z - 1/2)`, as `(1/2)^n` was, and an exponent linear in the index is read too (`2^(n + 1)` is `2*z/(z - 2)`).  A
sequence no rule reads still stays unevaluated, now with a note saying so.

**An exact step response through a complex pole pair.**  Under `exact on`, `step(1/(s^2 + 2*s + 5), s, t)` is
`1/5 - exp(-t)*(cos(2*t)/5 + sin(2*t)/10)`, where it was a decimal approximation holding `exp(0.0*t)`; an irrational
frequency stays a surd.  `invlaplace` answers any exact rational with rational poles and simple complex pole pairs
exactly; a quadratic whose roots are real but irrational keeps the decimal route's real exponentials.  Outside exact mode a pole at the origin no longer leaves `exp(0.0*t)` in the answer.

**A control call inside another expression.**  `limit((1 - feedback(G, 1, s))/s, s, 0)` is `2`: a `feedback`,
`series`, `parallel`, `step` or `impulse` call in a limit's body is read as the rational it evaluates to, where it
was refused as "outside its real domain" at the limit point.  A gain bound to a number before the call
(`feedback((Kp + Ki/s)*G, 1, s)`) folds into one rational, as the literal gains did.

**A `Double`'s exact binary value.**  `dyadic(x)` replaces every decimal of `x` with the fraction it is stored as:
outside exact mode `dyadic(0.1)` is `3602879701896397/36028797018963968`, which a line that is the call shows in
full, past the usual twelve-digit limit.  A matrix's cells and a symbolic expression's leaves likewise; a complex
value or an interval declines with a reason.  `dyadic` is now a reserved word.

**An exact answer read as a decimal, and its size.**  `decimal(x, n)` writes `x` to `n` decimals (at most 1000) as a
value for reading, its irrationals read afresh at `n` plus ten digits whatever the working precision:
`decimal(exp(1), 50)` gives fifty correct decimals under `exact on`.  Outside exact mode it writes a `Double`'s own
binary value, and the REPL says so in a note.  `digits(x)` is the number of decimal digits of an exact answer's
longer term (`digits(harmonic(10))` is `4`), `17` for a `Double`: a measure of a computation's cost that is the same
on every machine.  `decimal` and `digits` are now reserved words.

**A matrix from a formula of its indices.**  `tabulate(e, r, c, m, n)` is the `m×n` matrix whose cell in row `r`
and column `c` is `e`, both indices from 1: `tabulate(1/(r + c - 1), r, c, 3, 3)` is the Hilbert matrix, exact on
exact input.  It is the five-argument form of `tabulate`, so no new name is reserved.

**A small non-zero number no longer prints as `0.0`.**  A `Double` that rounds to zero at the display precision now
shows in significant digits, as an exact value already did: at `precision 5`, `1e-8` prints `1.0E-8`, and at
`precision 15`, `0.1 + 0.2 - 0.3` prints `5.55111512312578E-17`.  This holds for a matrix's cells and inside a
larger expression too, so a rounding residual that printed `0.0` now shows (`regress` on an exact line gives an
intercept of `2.8866E-15`).  A complex number shows this way only when the whole value would print `0.0`, and then a
part negligible beside the larger one is dropped, so `1e-10 * exp(i * pi)` is `-1.0E-10` as `exp(i * pi)` is
`-1.0`.  Display only: `:save` writes the full
value, as before.

**A stiff `ode` answers its value.**  `ode(-1000*(y - cos(t)), y, t, 0, 1, 1)` answered an expression holding
`exp(1000.0)` and `inf`: the closed form's integrating factor overflows a `Double`.  A closed form that overflows now
gives way to the numeric solver, which answers `0.54114`.

**An interval contains the decimals typed.**  An interval literal's end that is not exactly a `Double` is rounded
outward: `[2.95, 3.05]` stored the nearest `Double`s, one above `2.95` and one below `3.05`, so it excluded both; it
now contains them, and displays `[2.94999, 3.05001]`.  `:save` writes an interval's ends exactly, so a reload
reads back the same bounds.

**A definite integral far from zero keeps its digits.**  Where `F(b) − F(a)` cancelled, the answer printed the
digits the subtraction left: `integral(u, u, 1e9, 1e9 + 12)` was `1.2000000064E10`.  It is now `1.2000000072E10`:
the difference is taken exactly where the antiderivative allows (any polynomial), else by the certified
quadrature, else the integral stays unevaluated.

**An application script: finance.**  The project's new `examples/` folder holds REPL scripts for one field each.
`:load examples/finance.leo` defines `fv`, `pv`, `annuity`, `pmt`, `effective`, `continuous`, `npv` and `irr` as
user functions, so `pmt(10000, 0.05, 10)` is the payment on a loan and `irr([[-100, 60, 60]])` the rate that zeroes
a row of cash flows.  The new lesson R11 walks through it.  The scripts are examples, not part of any artefact.

**Exact improper integrals from a closed constant.**  Under `exact on`, an integral with one infinite limit takes
the limit of the antiderivative there exactly and keeps the other limit as written: `integral(1/x^2, x, pi, inf)`
is `1/pi`, where it answered a decimal reading.

**Tidier vector calculus and fractions over one denominator.**  `curl`, `div` and `grad` answer their entries
tidied as `derive` does, so a zero entry reads `0` (`curl` answered `2*y - 2*y`).  `simplify`, and a `derive`
answer, add terms over one denominator when their numerators cancel or collect:
`simplify ((y - x)/(x + y) + (x - y)/(x + y))` is `0`.

**Library-only: a full ALS covariance held positive semidefinite.**  `alsEstimate` with a `Full` structure no
longer declines an estimate that comes out indefinite: it answers the least squares over the positive
semidefinite matrices, by an accelerated projected gradient certified by its optimality conditions, and declines
(with the unconstrained estimate) only when that is not certified within `MaxAlsWork`.  Signatures unchanged.

**Fuzzy inference systems at the prompt.**  `fis(inputs, outputs, rules, inference)` writes 3.9.1's fuzzy
controller at the prompt, with the rules as quoted strings (`"if service is poor then tip is low"`), and
`evalfis(system, x)` steps it; Mamdani and Sugeno, the hedges and rule weights.  A system binds with `:=` and
saves as typed; one that does not build says why.  `fis` and `evalfis` are now reserved words; the rule words
are read only inside the quotes and are not.

**Library-only: interval type-2 fuzzy controllers.**  `type2Controller` builds the fuzzy controller over sets
whose membership is a band between an upper and a lower curve, with the same rules, type-reduces each output to
an interval by the Karnik–Mendel centroid (`typeReduced`), and steps to its midpoint (`step`).  When the band
closes it answers as the type-1 controller does.

**Library-only: ANFIS.**  `anfis` learns a first-order Sugeno fuzzy controller from samples by the hybrid rule:
least squares for the consequents, a gradient step for the Gaussian premises, the epoch with the least error on a
held-out fraction kept (the later on a tie).  It fits the same in any units of the inputs, `1e-170` to `1e170`.
The answer, an `AnfisFit`, is uncertified by its type.  A new budget,
`Limit.MaxAnfisWork`, holds a fit.

**Rounding modes and decimals.**  `round(x, mode)` breaks a tie `away` from zero (still the default), to the
`even` neighbour, `up` or `down`, or truncates towards `zero`; `round(x, n)` rounds to `n` decimals, a negative
`n` to tens and hundreds, and a mode may follow (`round(0.125, 2, even)` is `0.12`).  Exact on exact input; a
`Double` is rounded as the binary number it holds, so `round(2.675, 2)` is `2.67`.  Derivatives, limits at the
jumps, staircase integrals and LaTeX follow.  The mode words are read only in that slot and are not reserved.
New in the library: `RoundMode`, `RoundBy`, `RoundTo`, and `Requirement.NotNonZeroInteger`.

**Fixed: work budgets charged less than the work done.**  An improper integral, and a definite integral at
named-constant limits, charge their setup (the antiderivative, the domain analysis, the limits) to the shared
quadrature budget, so a nested one is held to it; an ANFIS fit computes each epoch's gradient once instead of on
every step halving; the positive-semidefinite ALS fit charges its set-up and its checks, and checks its last iterate
before declining.

**Fixed: fuzzy systems.**  A rule nested thousands of brackets or `not`s deep is a parse error instead of a stack
overflow that ended the session; an interval type-2 controller charges its nesting check to the fuzzy budget before
running it, so a very fine output grid is refused at once; a Sugeno rule whose conclusion is not finite at the input
(`y = 1e308*x`) is declined instead of answering `inf` or `NaN`.  `fis(...)` takes the output grid's size after the
defuzzification word (`mamdani, centroid, 401`), so every system prints as text that reads back as itself, and a
rule must be written on one line.

**Fixed: an exact number read as an integer through its decimal.**  Under `exact on`, the algebra's rules
(`simplify`, `derive`, `expand`, series, integration, a matrix power) read an exact number as `1` or whole through its
`Double`, so `x^(1 + 1/10^20)` simplified to `x`, `integral(1/(x^2 + 1)^(1/2 + 2/10^20), x)` answered `asinh(x)` and
`[[1, 2], [3, 4]]^(2 + 2/10^20)` the square.  They now decide at the working precision, as `==` does: a number is a
non-zero integer when it agrees with one to the working precision (a carried `ln(8)/ln(2)` is `3`, so
`x^(ln(8)/ln(2)) == x^3` is `true`), and zero only when it is zero.

**Fixed: an exact exponent read as its decimal.**  Under `exact on`, `expand`, `simplify`, a `derive` answer and
`==` compared exponents by their `Double`, so a power a hair from a whole number was taken for it:
`expand(x^(2 + 2/10^20))` answered `x^2`, `x^2 == x^(2 + 2/10^20)` answered `true`, `(x^2)^(1 + 1/10^20)` merged
into one power (which is complex at negative `x` where the original is real), and cancelling `x^(1/3)` left
`x^1.85E-17` in each term.  Exponents are now compared, merged and cancelled exactly.

**Fixed: a transform inside another call.**  A call that answers in a variable of its own, such as
`invlaplace(F, s, t)` in `t`, was read as a constant by the call around it:
`laplace(invlaplace(1/(s + 1), s, t), t, s)` answered `exp(-t)/s`, `integral(integral(1, t), t)` answered `t^2`, and
`ztrans`, `taylor` and `integral` of a transform were wrong the same way.  The outer call now reads the function the
inner one answers, so these are `1/(s + 1)` and `t^2/2`.  In Scala, `freeVars` of such a node includes that variable
(the new trait `core._AnswersIn`).

**Fixed: the integral of a root of a product.**  `(x*x)^(1/2)` was read as `x`, where it is `|x|`, so
`integral(1/(x*x)^(1/2), x, -2, -1)` answered `-0.69315`; it is `0.69315`.  Where no antiderivative holds on both sides
of zero, the indefinite integral now stays as written.

**Fixed: a root divided by zero under `exact on`.**  `2^(1/2)/0` ended in `evaluation error: reciprocal called on 0/1`,
an exception in a Scala program.  It stays as written, as `1/0` does.

**Fixed: `exp` and the hyperbolic functions of a large number under `exact on`.**  `tanh(5000)` ran for 45 seconds and
`exp(5000)` for three; both now answer at once.  `exp`, `sinh` and `cosh` are held to the new budget
`MaxExactExpBits` (up to about `exp(13862)`, a number of 6021 digits), and past it the call stays as written.

**Fixed: a fractional power with a large exponent under `exact on`.**  `2^(10^8/3)`, `(10001/10000)^(10^6/3)` and
`3^(10^5*2^(1/2))` ran without end, and `2^(100001/3)` took eight seconds.  A root or an irrational power now takes the
time its own digits need, and is held to the same budget as `exp`, past which it stays as written.

**Fixed: the display of exact values outside the `Double` range.**  Under `exact on`, `2^(1/2)*10^400` showed `Infinity`,
`2^(1/2)/10^400` showed `0.0` and `[10^400 + 1/3, 10^401 + 1/7]` showed `[inf, inf]`.  They show `1.4142E+400`,
`1.4142E-400` and `[1.0000E+400, 1.0001E+401]`, an interval's ends rounded outward.  The values were always right.

**Fixed: the derivative of `abs(u)` where `u` is complex.**  `derive(abs(x^(1/3)), x)` at `x = -1` answered
`0.16667 - 0.28868i`, and `derive(abs((x - 1)^(1/2)), x)` at `0.6` a slope of the wrong sign.  A fractional power or a
logarithm of a number that may be negative, and a complex constant, now give the slope of the modulus: `-1/3` and
`-0.79057`.  The derivative of `abs` of a real expression keeps its form.

**A note beside the inverse of a singular matrix.**  `inv([[1, 2, 3], [4, 5, 6], [7, 8, 9]])` in decimals answers
entries near `1e15`, because rounding hides that the matrix is singular.  The REPL now says that such an answer, of `inv`,
of a negative power or of a division by the matrix, is rounding noise, and that `exact on` decides it.

**A lesson on logic.**  The new lesson R12 takes one rule through the three kinds of truth value, yes or no, `unknown`
and a degree, and shows a membership curve going into it with no conversion.

**`leonardo-mcp` runs on the MCP Java SDK 2.2.1**, with Jackson 3.2.4 as before and the SDK's own Reactor 3.9.0.

## 3.9.1 — 2026-12-10

A patch release, binary-compatible with 3.9.0: LaTeX for matrix operations, relations and connectives, more exact
and closed answers, four wrong answers fixed, and library-only additions (Gaussian processes and Bayesian
optimisation, relay autotuning, a fuzzy controller, noise covariances from data).

**LaTeX for matrix operations, relations and connectives.**  With `latex on` (and in `ToLatex`) a matrix
sum, product, scaling, `transpose`, `inv` and `det` render as notation (`A \cdot B`, `A^{\mathsf{T}}`,
`A^{-1}`, `\det`), the relations as `=`, `<`, `\le`, `\ge`, `\ne` and `==` as `\stackrel{?}{=}`, and the
connectives as `\lnot`, `\land`, `\oplus`, `\lor`, `\Rightarrow`, `\Leftrightarrow` with the grammar's
precedence; until now these fell back to `\mathrm{…}` of the printed text.  The documentation site
typesets the answers of selected examples on the Calculus, Matrices and Control pages beside their
transcripts, in the reader's browser.  `Session.lastResult` now holds an answer that carries a note too,
as its documentation said (the MCP server's `scala_value` read nothing for such an answer).

**Library-only: Gaussian-process regression and Bayesian optimisation.**  `statistics.gpFit(x, y, kernel,
hyper, env)` conditions a Gaussian process (squared-exponential, Matérn 3/2 or 5/2, a length scale per
input) on data and predicts a mean and a variance anywhere, by one Cholesky factorisation; its variances
are relative to the data's, so the outputs' units do not matter.  `optimize.gpFitHyper` finds the
hyperparameters by maximising the likelihood from seeded starts, and `optimize.bayesianMinimize(f, lo, hi,
evaluations, initial, acquisition, seed, env)` minimises an expensive objective over a box with expected
improvement or a lower confidence bound, seeded and deterministic.  Both searches are uncertified, and the
answer's type, `BayesianMinimum`, says so.  Three new budgets: `MaxGpPoints`, `MaxGpHyperWork`,
`MaxBayesianEvaluations`.  Additive.

**Tidier antiderivatives.**  An `integral(f, x)` answer goes through the same tidying pass as a `derive`
answer: like terms collected, common factors cancelled, and the numbers of a product or quotient folded into
one coefficient, so `integral(x^3*(1 + x^2)^(1/2), x)` no longer carries `(x^2)^1` or `1/2*(…/(5/2))`; the
value is unchanged.  `simplify` folds such numbers too.  In LaTeX an exact negative coefficient reads as a
subtraction (`x - \frac{1}{2} \cdot y`), no longer as `+ \left(-\frac{1}{2}\right)`.

**MCP server: a `latex` tool.**  `latex(line)` runs one REPL line and answers its result as LaTeX source,
without delimiters, the twin of `scala_value`.  Unlike the `LaTeX:` part the other tools add, it answers
a result whose text carries a note too (a first use of a name, a decline reason).

**Library-only, for a PID application**: relay autotuning (Åström–Hägglund).  `relayStep(e, state, d,
hysteresis)` is one sample of a relay with hysteresis, state in and new state out; `relayAnalyze(t, y,
d, hysteresis)` reads the recorded limit cycle as `Ku = 4d/(π·a)` and the period `Pu`, averaged over the
last three complete cycles, and declines a record with fewer, one whose cycles differ by more than 5 %
(a growing or decaying oscillation), or a hysteresis as wide as the oscillation.  **With hysteresis the
cycle is not at the phase crossover**: the result names the phase `−π + arcsin(ε/a)` the gain belongs
to, which is `−π`, the ultimate point, only without it.  Additive.

**Library-only: a discrete PID.**  `pid(PidParams(…))` validates a controller in the parallel form, with
`PidParams.ideal` and `PidParams.series` to convert; `pidStep` is one sample, state in and new state out.
Setpoint weights, output and rate limits, anti-windup by clamping or back-calculation, positional or
velocity form, the discretisation always named; with no limit active it equals `c2d` of the continuous PID
by the same method.  `pidInit`, `pidTrack` and `pidRetune` switch to automatic, follow an applied output
and change parameters without a jump, and decline rather than jump when they cannot (a controller with no
integral action).  Additive.

**Library-only: FOPDT identification.**  `fopdtFit(t, y, u, twoPoint | lsq)` fits `K·e^(−θs)/(τs + 1)` to a
step test: `twoPoint` from the 35.3 % and 85.3 % times with Sundaresan–Krishnaswamy's constants unrounded, so a
true FOPDT is recovered exactly, `lsq` by `curveFit`; a record that is not one step, an unsettled or
non-monotone response and a negative dead time are declined.  `fopdtDiscrete(m, Ts)` is the zero-order-hold
model with a fractional dead time, as `dlsim` matrices and a transfer function in `z`; `fopdtStep` the step
response.  `compile` now reads the unit step `step(x)`, so sampling and integrating it is faster.  Additive.

**Library-only: PID tuning rules and the SOPDT fit.**  `tunePid(model, rule, n, ts, method)` gives the
`PidParams` of SIMC (a PI on an FOPDT, the series PID on an SOPDT), IMC, Ziegler–Nichols (reaction curve or
ultimate gain) or Tyreus–Luyben, declining a model the rule does not read and the reaction curve outside
`0.1 ≤ θ/τ ≤ 1`.  `sopdtFit(t, y, u)` fits an overdamped second-order-plus-dead-time model to a step test,
critically damped plants included.  `compile` reads `sinh`, `cosh` and `tanh`.  Additive.

**Library-only: multivariable interaction and PI design.**  `rga`, `niederlinski` (of any pairing, the
permuted determinant's sign included) and `staticDecoupler` over a square gain matrix, exact on exact gains;
`mimoPi(G0, Davison | PenttinenKoivo(CB), ε, δ)` with `firstMarkovParameter(B, C, D)`.  A singular gain
matrix is declined, read from its singular values relative to the largest.  Additive.

**`lu`, `eigen`, `eig` and `jordan` say why they declined**, as `qr` already did: a matrix that is not
square, the first cell that did not evaluate to a number, a singular `Double` matrix for `lu` (written
with `exact on`, it factors), the exact budgets, no convergence, a defective matrix.  `qr` now names a
non-numeric cell too, and a tuple assignment such as `L, U, P := lu(A)` reports the call's own reason
instead of advising the call it is.  Each node gains an additive `declineReason(env)`.

**Fixed: under `exact on` a matrix holding `pi`, `e` or `eulergamma` lost its answers.**  Since 3.8.3 a named
constant stays a symbol in exact mode, so `qr`, `eigen`, `eig`, `jordan`, `svd`, `rank`, `expm`, `mean`, `dft`,
`dlsim`, `dlyap`, `qp`, `lp`, an `ode` with a column of initial values and the rest of the numeric matrix functions
came back as written where `exact off` answers.  They now answer as `exact off` does, with the note that the result
is a decimal approximation.  `lu` and `chol` factor such a matrix **symbolically**, `π` kept on the page, as `det` and
`inv` already did: `lu([[pi, 1], [1, 2]])` has `U = [[pi, 1], [0, 2 − 1/pi]]`.  **So does a scalar argument holding
a constant**: a distribution's parameters and queries (`cdf(normal(0, 1), pi)`, `mean(normal(pi, 1))`, `draw`), the
numeric arguments of `ttest`, `confint`, `bincounts` and their like, and a matrix scaled by `pi` (`eye(2) * pi`, the
symbol kept in an exact matrix's cells).  `maximum`, `minimum`, `max`, `min` and `clamp` **select** the constant,
comparing readings: `maximum(pi, 3)` is `pi`, `max([[pi, 1, 2]])` is `pi`.

**An exact value shown as a decimal says so.**  A fraction or surd too long to print as one (more than twelve digits
in a term) prints as a decimal, which read exactly like a floating-point answer; under it a note now says *shown as
a decimal: an exact fraction of N digits, correct at least to the working precision*.  The printed value is
unchanged.

**Fixed: an assignment dropped the exact-mode notes its right-hand side gets at the prompt.**  Under `exact on`,
`M := inv(A)` and `L, U, P := lu(A)` of a decimal `A` now carry the `rationalize` offer `inv(A)` and `lu(A)` carry, and
`Q, R := qr(…)` the note that the result is a decimal approximation, once, after the last name.  Not while `:load`
replays a script.

**A matrix with symbolic cells can be raised to a whole power.**  `[[x, 1], [1, 2]]^2` is `[[x^2 + 1, x + 2], [x + 2,
5]]` where it stayed as written, and under `exact on` `[[pi, 1], [1, 2]]^2` keeps `pi`.  Powers `0` to `20` (the
expansion's power cap) of a square matrix of at most six rows, the cells expanded; a negative power stays unevaluated,
written `inv(A)^n` instead.

**`==` decides between two forms of one expression.**  When neither side is a number, `==` answers `true` if the
difference simplifies to zero, as written or expanded: `x^2 + 2*x == x*(x + 2)` is `true`.  Otherwise it stays as
written, never `false`, since a difference that does not simplify to zero proves nothing.  Matrix operands are left
to the element-wise comparison, so `A*B == B*A` is not decided by scalar algebra.  `simplify` takes the expanded form
when that is a number, and `sin(p)^3 + cos(p)^2*sin(p)` simplifies to `sin(p)`.

**More answers stay exact or closed.**  Each was found by the free courses:
- definite integrals with `pi` in a factor or a limit (`integral(6*pi*z^2, z, 1, 2)` is `14*pi`);
- iterated integrals whose inner integrand keeps the outer variable (`integral(x*y, x, 0, 1)` is `y/2`);
- `sin^m·cos^n` integrated on the whole line rather than through `tan(x/2)`;
- `asin`, `acos` and `atan` at the standard values as multiples of `pi`;
- `sec`, `csc` and `cot` exact at multiples of `pi/6` and `pi/4`, with their poles reported by `domain`
  (`domain(csc(x), x)` was `true`);
- `2*pi*4*1` folded to `8*pi`, and `sin(1)*pi` read as one number;
- the powers of a quotient, and geometric sums of a quotient (`sum(1/2^k, k, 1, n)`);
- linear ODEs whose coefficient depends on the variable, exact under `exact on`;
- an inequality over a definition that differentiates (`solve(vel > 0, t)` with `vel := derive(pos, t)`);
- `stationary` and `lagrange` with `pi` in the objective.

Two function-definition fixes: `df(x) := derive(f, x)` is differentiated before the argument replaces `x` (`df(4)`
answered `0`), and a body that names a stored definition uses that definition at the call.

**Fixed: four wrong answers.**  `1/0 == 2/0` answered `true` (the algebra cancelled inside a division by zero, and
likewise inside a divisor that simplifies to zero, such as `y - y`), `(pi - pi)/(pi - pi)` answered `1`, `A*B == B*A`
answered `true` for matrices, and under `exact on` `integral(sin(x), x, pi, inf)` answered `NaN`.  Each now stays
unevaluated.

**Library-only: a fuzzy controller.**  `fuzzyController(inputs, outputs, rules, inference, env)` builds a Mamdani
or Sugeno (order 0 or 1) rule base over the four membership curves, with rule weights, hedges and an optional
default per output.  `step(xs)` answers one value per output, equal to the prompt's `defuzz` of the same rules to
the last bit under each logic semantics and defuzzifier.  New budget `MaxFuzzyWork`.  Additive.

**Library-only: a Kalman filter's noise covariances from data.**  `alsEstimate` estimates `Qw` and `Rv` by
autocovariance least squares from a record run through any stable filter gain, each covariance a scaled matrix, a
diagonal or a full one.  A full estimate that is not positive semidefinite is declined, and the decline carries the
estimate.  New budget `MaxAlsWork`.  Additive.

**Library-only: Bayesian optimisation over integers and noisy objectives.**  `bayesianMinimize` takes the set of
integer variables and an `ObjectiveNoise`; with `Noisy` the answer is the point of smallest predicted mean.
`BayesianMinimum` and `UncertifiedMinimum` share the new trait `UncertifiedOptimum`.  The earlier form is unchanged
bit for bit.  Additive.

**Built with sbt 2.**  The build moved from sbt 1.13 to 2.1; the published artifacts are unchanged (the generated
POMs are identical, MiMa still checks against 3.9.0), so nothing changes for a consumer.  A contributor needs an sbt
launcher that runs sbt 2 (any recent one does).

## 3.9.0 — 2026-12-01

A minor release: a third published module, the MCP server, and a JDK 25 floor for every module — a
class-file version is a break no signature check can see, which is what makes it a minor rather than a
patch.  Beside them, a month of answers made more exact, more complete or honestly declined, and the
library-only MPC building blocks listed at the end.

**Requires JDK 25.**  `leonardo` and `leonardo-repl` are now compiled for Java 25 (class-file major 69);
until this release they ran on Java 8.  A consumer on an older JDK stays on 3.8.x.  The change comes
with the MCP server module, whose SDK needs a modern JDK, and is applied to every published module at
once so they keep one floor.  `scala-parser-combinators` moves from 2.4.0 to 2.5.0, held back until now
only by the old floor.

**New: an MCP server, `it.grypho:leonardo-mcp`** (a third published module, plus a runnable
`leonardo-mcp-<version>.jar` on each GitHub Release).  An AI assistant that speaks the Model Context
Protocol — Claude Desktop, Claude Code and others — can call Leonardo's REPL as a tool: `evaluate(line)`
on a per-connection session, the typed tools `simplify`, `derive`, `integrate`, `solve`, `limit`, and
`scala_value`, which returns a result as Scala source constructing it.  The grammar and the session's
script are served as resources; each request is bounded by the work budgets and a wall-clock timeout,
after which the session continues from its state before the request; while four such abandoned
computations are still running, a new request is refused until one finishes.  See the MCP page of the site.
The library and the REPL do not depend on it.  Additive: `Session.lastResult`.

**Answers that changed** — the same values, written as a reader would write them:

- An integral over a unit slope is no longer divided by one: `integral(exp(x), x)` is `exp(x)` (it
  was `(exp(x) / 1.0)`), likewise `sin`, `cos`, `step` and the `ln`/`atan`/`asin` forms.
- `ztrans(1, n, z)` is `z/(z - 1)`, and the transforms of `n·x[n]` come back reduced:
  `ztrans(n, n, z)` is `z/(z - 1)^2` and `ztrans(n^2, n, z)` `(z^2 + z)/(z - 1)^3`.
- `invztrans` writes a double pole's `binom(n, 1)` as `n`.
- `limit` no longer prints a wrong value as an answer: `limit((x^3 - exp(x - 1))/sin(pi*x), x, 1)` is
  `-0.63662` (it was `0`), `limit(r/(r^2 + 10*r + 25), r, -5)` is `-inf` (it was `NaN`), and
  `limit(sec(x) - tan(x), x, pi/2, -)` is `0.0` in exact mode too.  Limits whose value was lost to
  rounding or that do not exist now stay unevaluated instead of answering: `x^(-2) - (x^(-2) - 1)` and
  `ln(sin(x)/x)/x^2` at `0`, `(sin(x)/x)^(1/x^2)`, `cos(x)^(1/x^2)`, `h^(1/3)/h` at `0+`, `1/sin(x)` at `pi`,
  `tan(x)` at `pi/2`, `(-1)^(n - 1)` at `inf`.  A declined `limit` echoes the call as typed.
- `taylor`/`maclaurin` expand a quotient that is `0/0` at the centre: `maclaurin(ln(sin(x)/x), x, 4)`
  is `-x^2/6 - x^4/180` (it was a series of `0/0` coefficients), exact in exact mode.  A pole or
  `ln(0)` at the centre (`maclaurin(1/x, x, 3)`) now declines with a note instead of answering a
  series of `1/0` terms.
- `differentiable(1/(1 - x^2), x)` excludes `x = 1` again (it read `x <= 1`), and
  `differentiable(x*abs(x), x)` is `true` (it was `abs(x) != 0`).  `domain(x^(2/3), x)` is `x >= 0`
  (it was `true`, though the library answers a complex value for a negative `x`), and
  `domain(x^(-1/3), x)` is `x > 0`.
- In exact mode the hyperbolic and reciprocal functions (`sinh` … `atanh`, `sec`, `csc`, `cot`, `sech`,
  `csch`, `coth`) carry the working precision, so identities through them compare equal:
  `sec(1)^2 == 1/cos(1)^2` and `acosh(2) == ln(2 + 3^(1/2))` are `true` (they were `false`).
- A derivative in a variable bound to a formula is taken before the formula is substituted: with
  `x := cos(t)`, `y := sin(t)`, `derive(x^2 + y^2, x)` is `2*cos(t)` and `grad(x^2 + y^2, x, y)` is
  `[[2*cos(t)], [2*sin(t)]]` (both were `0`).  When the variable does not appear in the expression the
  chain rule still applies; `derive(h, h)` for a definition `h` is `1`, where it was refused.
- The definite integral no longer answers across a pole or with a wrong number over a long range:
  `integral(1/(x - 2), x, 0, 3)` and `integral(sec(x)^2, x, -pi, pi)` stay unevaluated (they were
  `2.32985` and `2.2E30`), `integral(1/x^2, x, 1, 10000)` is `0.9999` (it was `3.49848`) and
  `integral(cos(x), x, 0, 1000)` is `sin(1000)`.  Where the antiderivative is smooth on the interval
  the answer is `F(b) - F(a)`, exact in exact mode (`integral(x^2, x, 0, 1)` is `1/3`); otherwise a
  certified adaptive quadrature answers to the precision asked, or declines.  New budget:
  `Limit.MaxQuadratureEvaluations`.
- `solve` of a transcendental equation keeps the roots nearest 0: `solve(tan(x) = 0, x)` binds `0`, `±π`,
  … (it bound eight roots near `-90`).  A periodic equation, or one with more roots than are listed, now
  carries a note saying the list is partial.
- An exact surd whose terms nearly cancel reads back right: `(10^32 + 10^16)^(1/2) - 10^16` in exact mode
  is `0.5` (it was `0.25`).  The cause was spire's `Rational.toDouble`, which misrounds a wide rational;
  the exact linear programming and Gröbner answers read through it too and are corrected with it.
- `exact on` reaches every constant a computation invents: `derive(atan(x), x)` is `(1 / (1 + (x ^ 2)))`,
  `integral(y, y)` `((y ^ 2) / 2)`, `div([[x], [y], [z]], x, y, z)` `3` and an iterated integral with a
  variable limit exact (all were decimals).  An answer that is still a decimal under `exact on` says so
  in a note.  A definite integral with a symbolic limit now answers `F(b) - F(a)` when the antiderivative
  is smooth on the whole line.  New, additive: `Environment.exactMode`, `withExactMode`.
- In exact mode a power with a long decimal exponent answers promptly: `2^(1.00001)` took 38.6 s and
  `sum(1/k^(1.000001), k, 1, 1000)` never returned; a sum of 100 such terms now takes about a second.
- **New: a definition with a parameter list**, `f(x) := x^3 - 2*x`, is applied by `f(2)`, `f(x + h)` or
  `(f(b) - f(a))/(b - a)`; `g(x, y) := …` takes several.  A definition without a list is unchanged:
  `f(2)` stays a product, with the note that says so.  `:save` writes the list.
- `limit` answers what sampling cannot certify: a free parameter (`limit(((x + h)^2 - x^2)/h, h, 0)` is
  `2x`), growth at infinity (`n/2^n` is `0`, `(1 + 2/x)^x` is `e^2`, `x^2 - 3x + 4` is `inf`), infinite one-sided
  limits (`ln(t)` at `0+` is `-inf`) and the cases the sampling path had to decline (`(sin(x)/x)^(1/x^2)` at `0` is
  `e^(-1/6)`).  A generic answer notes what it assumed: `limit(x/(x - a), x, 2)` assumes `2 - a != 0`.
- Improper integrals answer by the limits of their antiderivative: `integral(exp(-x), x, 0, inf)` is `1`,
  `integral(exp(-x^2), x, -inf, inf)` is `sqrt(pi)`, `integral(ln(x), x, 0, 1)` is `-1`; a divergent one
  answers its infinity (`integral(1/x, x, 0, 1)` is `inf`, where it stayed unevaluated).
- `integral` closes the standard forms it left unevaluated: `1/(7*x^(1/2))`, `2*x*x^(1/2)`, `1/x^(3/2)`,
  `(x^2 - 2*x + 2)^2`, `exp(-x)*sin(x)`, `exp(x/2)*cos(2*x)`, `ln(x)/x^2`, `1/(x*ln(x)^2)`,
  `x*(1 - x)^(1/2)`, `x^3*(1 + x^2)^(1/2)`, `1/(x^2 + 4)^(3/2)`, `1/(x^2*(9 + x^2)^(1/2))`,
  `x^(1/2)/(x^2 + x)`, `sin(x)^5*cos(x)^8`, `x*sin(x)*cos(x)` and `cos(ln(x))`, exact in exact mode where
  the answer is algebraic.  Only integrals that stayed unevaluated are affected.
- `minimize` no longer declines "unbounded below" from a start where the objective is `0`:
  `minimize(x^2 - 2*x, [[x]], [[0]], bfgs)` is `[[1]]` by every method (3.8.3 read any decrease below
  zero there as unbounded).
- `stationary` of a constant written through a node that does not evaluate, such as
  `stationary(dot(0, 0), t)`, stays unevaluated; it answered `false`, "no stationary point", where every
  point is one.
- Under `exact on` an inequality's solution set and a domain have exact bounds: `solve(x^2 > 4, x)` is
  `x < -2 or x > 2` (it was `-2.0`, `2.0`, with no note), `domain(ln(x - 1/3), x)` is `x > 1/3` (it was
  `0.33333`), and a quadratic's irrational bound is a surd.  A bound with no exact form stays a decimal.
- Under `exact on`, exact roots that lie close together are no longer merged: `solve((x - 1)*(x - 1 - 1/10^6) > 0, x)`
  is `x < 1 or x > 1000001/1000000` (it was `x != 1`), `domain` keeps two close poles apart and `singularities`
  reports them as two simple poles.  An inequality or a domain over a rational function with exact
  coefficients is now decided by an exact sign chart: the real roots are counted and isolated with no
  floating point, the rational ones and the surds of a remaining quadratic factor exact
  (`singularities(1/((x - 1/3)*(x^2 - 2)), x)` is exact throughout), any other read to full `Double`
  precision.  A non-strict rational inequality is answered there too: `solve((x - 1)^2/(x - 2) >= 0, x)` is
  `x = 1 or x > 2`.  New budget `Limit.MaxExactRootWork`; past it, and outside exact mode, the answers are
  as before.
- `limit` at infinity through a function no longer answers a call that did not evaluate or a pole read at
  its rounding: `limit(digamma(1/x), x, inf)` answered `digamma(0.0)` and `limit(sec(1/x + pi/2), x, inf)`
  `1.6E16`; both now stay unevaluated or answer the limit.
- Close roots are no longer merged in the default mode either, when the polynomial is written as factors:
  `solve((x - 1)*(x - 1.00001) > 0, x)` is `x < 1 or x > 1.00001` (it was `x != 1.000005`), and `domain` and
  `singularities` keep two close poles apart.  The roots are read from each written factor separately;
  a polynomial typed already multiplied out still merges, from degree three, roots closer than about
  `10⁻⁵`, and a quadratic only within its discriminant's rounding.
- `domain(1/(x^2 - 2), x)` excludes `±√2` (it answered `true`), `domain(ln(x^2 - 2), x)` excludes them both
  and `domain((x^2 - 2)^(1/2), x)` includes them both: a point where the argument vanishes was judged by
  evaluating it at the rounded root.
- `solve` of a polynomial or rational equation lists every real root: `solve((x - 1)^2*(x + 5) = 0, x)` is
  `-5` and `1` (it was `-5` alone), `x^4 - 2*x^2 + 1 = 0` has its two roots, and a root outside `[-100, 100]`
  is found.  A non-strict rational inequality is answered: `solve((x - 1)^2/(x - 2) >= 0, x)` is
  `x = 1 or x > 2`.
- Under `exact on`, `stationary`, `lagrange` and `kkt` of an objective written with letters only answer and
  state their conditions exactly: `stationary(x*y - x, x, y)` is `[[x = 0, y = 1]]` (it mixed `0.0` with `1`)
  and `kkt(x*y, x + y - 1, 0, x, y)` has no `= 0.0`.
- Under `exact on`, a based integer scales a matrix exactly: `0b11 * [[1, 2]]` is `[[3, 6]]` (it was
  `[[3.0, 6.0]]`), on either side and through a binding.
- Under `exact on`, `differentiable(abs(x), x)` is `x < 0 or x > 0` with exact bounds (it wrote `0.0` and
  offered `rationalize`).
- A definite integral of a staircase that is not split says why: `integral(floor(1000*x), x, 0, 2)` notes
  its 2000 pieces against `Limit.MaxStaircasePieces`, and an integer part of a non-linear argument says
  its jumps are not enumerated.
- `limit(floor(x/0.1), x, 0.3)` stays unevaluated, the two sides being `2` and `3`; it answered `2.0`,
  because `0.3/0.1` is `2.9999999999999996` in floating point and was not read as a jump.
- `minimize`, `lsqfit`, `nlp` and `kkt` evaluate their expressions first, as `stationary` does, so an
  objective written through `dot` or `derive` is minimised: `minimize(dot([[x]], [[x]]) - 2*x, [[x]], [[0]], bfgs)`
  is `[[1]]` (it declined as "not a real number").  A session binding of a variable's own name never folds it.
- Under `exact on` the answer of a numeric method (`minimize`, `lsqfit`, `nlp`, `qp`, `ode`) carries the
  "decimal approximation" note, no longer an offer to `rationalize` its iterates.
- The limit algebra applies a function's value at the limit of its argument only to functions declared
  continuous where they are defined, so a limit through a function with no such declaration (a
  functional, a sequence) is declined rather than assumed.
- **New: `nsolve(F, [[x], [y]], x0[, lb, ub])`**, a root of a square nonlinear system by Powell's dogleg trust
  region, answered only when every equation vanishes against the size of its own terms and the Jacobian is
  nonsingular there; a minimum of the residual that is not a root is declined, with the reason in a note.
  In a program, `nsolve` over expressions or over numeric callbacks (the system, its Jacobian and each
  equation's scale).
- `derive` and `integral` of a `taylor`, `maclaurin`, `pade` or `laurent` call compute the series first
  (they echoed the call; only `simplify` answered).
- `stationary`, `convex` and `lagrange` evaluate an objective written through `dot`, `derive` or another
  computing node before analysing it: `stationary(dot(derive(q, t), derive(q, t)), t)` answers `t = 0`
  (it echoed itself).
- In exact mode a based literal is exact: `0b1010 + 0b0110` is `16` (it was `16.0` with a `rationalize`
  note) and `tobase(10, 2)` carries no note.  New, additive: `_Based.ofExact`, `_Based.exact`,
  `Environment.withoutBindings`.
- A logical connective with one known operand folds it on either side: with `p := true`, `p and q` is
  `q` (it was `(true and q)`), `q implies true` is `true`, `p xor q` is `not q`.
- A vector operator sees later bindings of its coordinates: after `H := hessian(f, x, y)`, `x := 1` and
  `y := 1`, `H` is `[[2.0, 2.0], [2.0, 6.0]]` and `eigen(H)` answers, as `det(H)` already did (`H` kept `x`
  and `y`).  `grad`, `curl` and `jacobian` alike; `div(grad(f, x, y), x, y)` still differentiates first.
- **`pi` and `e` are symbols now**, and two constants are new: `eulergamma` (`γ`) and `goldenratio` (`φ`).  A
  formula, a definition echo and `:save` write `pi` (`g := sin(pi*y/2)` echoed `sin(((3.14159 * y) / 2))`).
  Outside exact mode every value is what it was.  In exact mode `pi/2` stays `pi/2`, `sin(pi/6)` is `1/2`,
  `cos(pi/2)` is `0` (it was `2.0670E-43`), `tabulate(sin(k*pi), k, 1, 4)` is `[[0, 0, 0, 0]]`, `tan(pi/2)`
  stays undefined, `goldenratio` is the exact `1/2 + √5/2`, and where no exact rule applies (`cos(pi/7)`,
  `pi > 3`) the constant is read at the working precision as before.  LaTeX renders `\pi`.  New, additive:
  `core._Constant`, `ConstantKind`, `foldConstants`, `evalNumeric`, `eulerGammaAt`, `Parser.namedConstant`.
  `gamma` and `phi` stay free variable names.
- A `sum` with a symbolic bound closes for a polynomial or geometric summand: `sum(k, k, 1, n)` is
  `n^2/2 + n/2`, `sum(2^k, k, 0, n)` is `2^(n + 1) - 1`, and `limit(sum((k/n)^2/n, k, 1, n), n, inf)` is `1/3`
  (all stayed as written).  Other summands, and `product`, stay unevaluated.
- `simplify` collects like terms, applies `sin(u)^2 + cos(u)^2 = 1` and cancels a common factor:
  `simplify cos(t)^2 + sin(t)^2` is `1.0`, `simplify det(jacobian([[r*cos(t)], [r*sin(t)]], r, t))` is `r`,
  `simplify ((x + h)^2 - x^2)/h` has no `/h`, the spherical `div([[r], [0], [0]], r, t, p, spherical)` is `3.0`.
  A `derive` answer gets the same: `derive(sin(x)^2 + cos(x)^2, x)` is `0.0`.  Nothing else changes form.
- `solve` inverts `exp`, `ln`, `log` and a power of a constant base around the unknown, so a root outside the
  numeric scan is found: `solve(exp(-t/1000) = 1/2, t)` is `693.14718` (it stayed unevaluated), and
  `solve(exp(t) = -1, t)` has no root.  A polynomial inequality of any degree is answered by its sign chart:
  `solve(x^2*(2*x - 9) < 0, x)` is `x < 0 or (x > 0 and x < 4.5)`, and `<=`/`>=` include the roots.
- `solve` answers an inequality on an absolute value: `solve(abs(x - 1) < 1/20, x)` is the band
  `0.95 < x < 1.05`, `abs(u) > c` the two tails, `abs(u) < abs(w)` by squaring; a negative bound decides it
  outright, a bound of unknown sign stays unevaluated.
- Fewer empty notes in exact mode: an infinite answer (`limit(x^2, x, inf)`) is no longer called "a decimal
  approximation", and the `rationalize` offer is not made when it would only restate an unevaluated call.
  `div([[x], [y], [z]]/r, x, y, z)` and `div(2*[[x], [y], [z]], x, y, z)` read the scaled column as a field.
- A fractional power of a negative number is the principal complex value in every tier, as it already was
  for evaluation: `limit(x^(1/3), x, -8)` is `1 + 1.732i` and `integral(x^(1/3), x, -8, -1)` its integral (both
  stayed unevaluated with a note calling `-8` undefined), `limit(ln(x), x, -1)` is `i*pi`.  The note now says
  "outside its real domain".  LaTeX keeps `x^{1/3}` unless the base cannot be negative, since `\sqrt[3]{x}`
  reads as the real root.
- `derive` of a root is written `(1/3)*h^(-2/3)`: an exponent free of the variable takes the power rule however
  it is typed (`derive(h^(1/3), h)` was `h^(1/3)*(0*ln(h) + (1/3)/h)`, which read `0` at `h = 0`).
- **New: `floor(x)`, `ceil(x)`, `round(x)` and `mod(a, b)`.**  Exact on exact input (`floor(7/2)` is `3`; a
  surd is decided by integer arithmetic, so `floor((10^80 - 1)^(1/2))` is `10^40 - 1` although its
  30-digit reading is `10^40`), element-wise on a matrix, a complex or interval argument left as written.
  `round` sends a tie **away from zero** (`round(2.5)` is `3`, `round(-2.5)` is `-3`; Python and numpy go half
  to even).  `mod` takes the sign of the divisor, `mod(-7, 3)` is `2`, and on doubles is the exact
  remainder rather than `a - b*floor(a/b)`, which loses every digit past `2^53`; a zero divisor stays as
  written.  `derive` is zero between the jumps and `differentiable` excludes them, the answer staying
  symbolic as for `tan`.  A definite integral of a linear argument's staircase is split at its jumps
  (`integral(floor(x), x, 0, 3)` is `3`, exact on exact input; new budget `Limit.MaxStaircasePieces`), and a
  two-sided `limit` at a jump declines while each one-sided limit answers.  In exact mode a based literal
  stays exact in a matrix, negated and in `binom`.  LaTeX: `\lfloor x \rfloor`, `\lceil x \rceil`, `a \bmod b`.
- **New: `a iff b` and `equivalent(f, g)`.**  `iff` is the biconditional, the loosest connective, and does
  not chain (`a iff b iff c` is a parse error: it is associative classically, not in a many-valued
  logic); it is exactly `not (a xor b)` in every semantics, and `cnf`/`dnf`/`simplify` read it.
  `equivalent(f, g)` is `true` when two formulas agree on every assignment of their free names as booleans,
  and `false` with the first differing row in a note; past 16 names, or on a row that is no boolean, it
  stays as written with the reason.  It is not `==`, which compares values.
- `simplify` combines and applies De Morgan where that shrinks the formula: `(p and q) or (p and not q)` is
  `p`, `(p implies q) and p` is `p and q`, `not (not p and not q)` is `p or q`, and `not (a iff b)` is
  `a xor b`.  The first two hold only in classical logic and are gated on crisp operands.
- **New: `mindnf(f)` and `mincnf(f)`**, a minimal sum of products and product of sums by Quine–McCluskey
  and an exact minimum cover: the fewest terms, then the fewest literals.  `mindnf((p or q) and (not p or r))`
  is `(p and r) or (not p and q)`, where `dnf` keeps a third, redundant term.  A cyclic cover has several
  minimal forms: one is answered, the first in a fixed order that is the same on the JVM and in the browser,
  and a note says how many exist.  A relation is an atom, as for `cnf`.  The search is bounded by two new
  budgets, `Limit.MaxMinimiseVars` (15, the most a cube packs into) and `Limit.MaxMinimiseWork`
  (5 million units, about 1.5 s at worst in a browser); past either, or for a graded value, the call stays as
  written with the reason.  In a program, `minimalForm(e, conjunctive)` returns the form and its count.
- Under `pretty on` a formula is written with the fewest brackets the precedence allows, `p and q or r`
  rather than `((p and q) or r)`.  `truth f xor g` heads its table with the formula as typed, `(f xor g)`,
  not the two definitions in full, and a `?` that comes from a relation (`truth x > 0 or y`) says so in a
  note.
- **Eight words are reserved now**: `floor`, `ceil`, `round`, `mod`, `iff`, `equivalent`, `mindnf` and
  `mincnf`.  A saved session
  that used one as a variable name must rename it; `:load` reports it as a reserved word.

**New in the library** (additive, no prompt form; requested by an MPC application):

- **Numeric MPC prediction matrices**: `mpcPrediction(A, B, C, Np, Nc, limits)` gives `Φ`, `Γ` as dense
  matrices (the last move held past `Nc`, as `mpcMatrices`), and `mpcIncrementalPrediction` the
  `Δu` form `Φ`, `Ψ`, `Θ`, with `y = Φ·x + Ψ·u(k−1) + Θ·Δu`.
- **The MPC quadratic programme**: `mpcQp(prediction, Q, R, reference, x, uPrev, bounds, limits)`
  assembles `H`, `f` and the constraint rows for input, rate and output bounds in either formulation,
  output bounds optionally soft (one slack per output, linear and quadratic penalty), and `solve`
  answers through `qpSolve`, the first move and the slacks unpacked.
- **Offset-free MPC**: `augmentDisturbance(A, B, C, Bd, Cd, env)` and the helpers
  `inputDisturbanceModel` / `outputDisturbanceModel` build the plant augmented with integrating
  disturbances, declining a non-detectable augmentation; `disturbanceObserver` gives its Kalman gain
  and `steadyStateTarget` the target `(x_s, u_s)` for a setpoint and a disturbance estimate, the closest
  reachable one under input bounds.
- **ARX order selection**: `arxOrderSelection(u, y, nas, nbs, nks, criterion, validation, env)` scores
  a grid of `(na, nb, nk)` by AIC, BIC or FPE (always named), on a validation split if given, every
  candidate on the same samples; an unexcited candidate is skipped and reported.  New budget:
  `Limit.MaxArxOrderWork`.
- **MPC weights** (overload `mpcQp(prediction, MpcWeights(…), …)`): per-step output and move weights, a
  terminal cost on `x(k+Np)` (`mpcTerminalPrediction`, `MpcTerminal`) — with `P − CᵀQC`, `P` from `dlqr`,
  the unconstrained MPC is the LQR law — and an input target `u_s` for the absolute form, whose `R`
  otherwise pulls the inputs to zero and offsets tracking.
- **NMSS realisations of an ARX model** with a measured state, `arx2nmss` and `arx2nmssIncremental`
  (input `Δu`, an integrator on every output), so an MPC on them needs no observer; and **`minreal`**,
  which reduces any realisation to its controllable and observable part, certified by its Markov
  parameters.
- **An MPC on a model whose input is an increment**: `mpcAccumulatedPrediction(A, B, C, Np, Nc, limits)`
  (and `mpcAccumulatedTerminalPrediction`) for a model with `Δu` as its input and the past input in its
  state, `arx2nmssIncremental`'s included.  `mpcQp` then reads `MpcBounds.u` as bounds on the actuator
  **position** `u(k−1) + Δu(k) + … + Δu(k+j)` and `MpcBounds.du` as bounds on the moves, and `solve`
  returns the input to apply.  The increments are zero past `Nc`, so the input is held: passing the same
  model to `mpcPrediction` instead holds the last *increment*, a ramp, unless `Nc = Np`.
- **A cost on the actuator position when the moves are increments**: `MpcWeights.positionTarget`, an
  `MpcPositionTarget(S, u_s)` adding `Σ ‖u(k+j) − u_s‖²_S` over the decided steps to the incremental and
  the accumulated forms, where `R` weighs only the moves.  It settles the spare degree of freedom of a
  plant with more inputs than setpoints (an input as low as possible, another left free).
- **The error of an ARX model on data it was not fitted on**: `arxPredictionError(model, nk, u, y, env)`
  gives each output's RMS and the residual series of the one-step prediction — the loss
  `arxOrderSelection` ranks by — and `arxSimulationError` the same for a free run, the model's own
  outputs fed back, the stricter test of a model used over a horizon.
- **An MPC programme prepared once per model and tuning**: `mpcQpPrepared(prediction, weights, bounds,
  limits)` builds the Hessian, the constraint rows and the QP's factor of `H` once, and its
  `at(reference, x, uPrev, bounds)` forms each cycle's programme from the linear term and the right-hand
  sides alone - the programme `mpcQp` builds, with the same solution to the last bit.  The bounds given
  to `mpcQpPrepared` fix which bounds exist and which are finite; `at` refuses another shape.  `at` also
  takes the cycle's input, position and terminal targets, so a controller whose steady state moves every
  cycle still prepares once; a target replaces the prepared one only for that cycle.  `qpSolve`
  also allocates far less, its answers unchanged: on a 6-state, 2-input plant a cycle through `at`
  allocates 56 KiB where one through `mpcQp` allocated 660 KiB.
- **A steady-state target layer**: `steadyStateTargets(model, spec, uBounds, u, env)` chooses the target
  of a plant with more inputs than setpoints by priority — levels of setpoints and output bounds (a
  pressure drop at most 1.8, say) met in order, each without giving up what an earlier one achieved,
  then the inputs' resting values, then the smallest move from the current input — over a state-space
  model with its disturbance estimate or a steady-state gain `y_s = y0 + G·(u_s − u0)`.  It reports
  every goal it could not meet.  `steadyStateTarget` is its one-level case and now answers a unique
  target where several meet the setpoint.
- `qpSolve` on a semidefinite problem (an `H` with zero curvature in some directions):
  - **no longer answers a point that violates a constraint.**  Where every direction the active
    constraints leave free was flat, rounding was read as curvature, and the step crossed a bound,
    sending the free variables to `10¹⁶` or beyond.  Some unbounded problems were "answered" this way
    with an objective near `−10³⁴`; they now report `Unbounded`.
  - no longer declares a bounded problem `Unbounded` at an optimum whose gradient is rounding, nor declines
    one whose optimum has a zero gradient as `Uncertified` (minimising `u₁²` over a band of `u₁ + u₂`).
  - Positive-definite problems are unaffected.
- `solve`, `domain` and `singularities` no longer answer for a polynomial whose real roots the root finder
  could not read (`solve(x^3 + 1e308*x + 1 > 0, x)` answered `true`; `1e-320*x^3 + 1 = 0` bound `x := NaN`).
  They stay unevaluated, or fall back to the numeric scan.
- An MPC output, input or rate bound with its lower side at `+∞` (or its upper side at `−∞`) is refused as
  invalid; an output bound of this kind was silently dropped.
- The steady-state target layer's smallest move is measured in each input's own units also when the input
  has no bounds and is at 0 (from the model's steady-state gain), and an input on a scale below `10⁻¹⁵⁴` no
  longer makes the call decline.
- **`qpSolve` no longer certifies a point that violates a small constraint beside a far bound or a large
  linear term.**  A bound written as a large number (an MPC input at `±10¹²`, "no bound") made every
  constraint read in that number's units: the MPC's `y ≤ 1` was ignored, a `z₂ ≥ 1` beside `z₁ ≥ −10¹²`
  answered `z₂ = 0`, and a reachable target-layer setpoint was reported unmet.  Each constraint is now read at
  the size of the variables it involves, and a semidefinite problem whose feasible region is far wider than
  its data starts from its smallest feasible point; a multiplier of the wrong sign larger than rounding is no
  longer certified.  Answers that were right move by at most `2·10⁻⁹` relatively.
- `solve`, a sign chart, `domain` and `singularities` keep a quadratic's two roots whatever the size of its
  coefficients: `solve(x^2 + 1e200*x + 1 = 0, x)` binds `-1e200` and `-1e-200` (it bound one root, `-5e199`), and
  `1e-170*x^2 - 3e-170*x + 2e-170` has the roots `1` and `2` (it gave `1.5`).
- A polynomial whose roots lie decades apart keeps its small roots: `solve(1e-6*x^3 - x^2 + 1 = 0, x)` binds
  `-1`, `1` and `1e6`; it bound `4.5e-6`, which is no root.  A root reading that fails the polynomial's own
  residual is retried, and declines rather than answer.
- A staircase integral whose jumps lie beyond `2^53` is right in exact mode (`integral(floor(x), x, 10^20,
  10^20 + 5/2)` is `250000000000000000002`) and is no longer guessed in `Double`, where those jumps are no longer
  distinct numbers.
- `step(x)` of an exact argument is exact (`step(1/2)` is `1`, it was `1.0`), the sign of a surd decided exactly.
- In exact mode an integer part of a value that is an integer only as a working-precision reading is that
  integer, as `==` already said: `1 + floor(log(10^15))` is `16` (it was `15`), `floor((3^(1/3))^3)` is `3`,
  `ceil(atan(1)*4/pi)` is `1`, `mod((3^(1/3))^3, 3)` is `0`, and the bounds of `sum`/`product`/`tabulate` read
  the same way.  A true exact value beside an integer keeps its side (`floor(3 - 1/10^40)` is `2`), and a bound
  that is a true exact non-integer is no longer taken as whole (`sum(1, k, 1, 4 + 1/10^20)` stays as written).
- `log(x)` and `log(x, b)` of exact operands carry the working precision in exact mode (they were read through
  `Double`, fifteen digits), and are exact when the logarithm is rational: `log(100)` is `2`, `log(8, 4)` is `3/2`.
  Outside exact mode the logarithm of an exact power is its exponent: `log(1000)` is `3.0` (it was
  `2.9999999999999996`), so `floor(log(1000))` is `3.0`, and likewise `log(8, 2)`, on the JVM and in the browser alike.
- A limit at a tiny point is sampled at its own scale when that scale is written as an expression:
  `limit(floor(10^20*x), x, 1/10^20, -)` is `0` (it was `1`).
- In exact mode an index, a dimension or `binom`'s lower index that is a true exact non-integer is no longer read as
  whole through a decimal: `binom(4, 2 + 1/10^20)`, `at([[1, 2, 3]], 1, 3 - 1/10^20)` and `eye(2 + 1/10^20)` stay as
  written (they answered `6`, `3` and the identity); the reading of an integer is still that integer.
- A limit of an integer part at a jump reads the side its argument comes from through quotients, products, `exp`,
  `ln` and the other monotone functions, and `mod`: in exact mode `limit(floor(1/x), x, 1/2, +)` is `1` and
  `limit(floor(exp(x)), x, ln(3), -)` is `2`, exactly (they were decimals).  At a maximum or minimum of the argument
  the limit is no longer read from samples that rounding makes equal to the value at the point:
  `limit(floor(x*(2 - x)), x, 1)` is `0` (it was `1.0`).
- `qp` answers a problem whatever the units of its variables: with variables in units of `1e-4`, `1` and `1e4` it
  certified points away from the optimum (about a third of random problems) and called some strictly convex ones
  `Unbounded`; it now solves each variable in its own length.  A constraint with a very large right-hand side, an
  equality or a large cost entry no longer hides the violation of another constraint: `min |z - (10, 10)|^2` under
  `z1 + z2 <= 1e12` and `z1 + z2 <= 1` answered `(10, 10)`, and an MPC whose late output rows have tiny
  coefficients could answer a move that violates an input-rate row.  Answers that were right move by rounding.
- A semidefinite `qp` (a linear program included) starts from its smallest feasible point, found as a definite QP,
  rather than from an exact linear program: it no longer declines past 20 variables under wide bounds, nor past
  `lp`'s 40-variable cap when it is feasible, and a target layer's cycle is faster.  The exact linear program still
  proves a problem infeasible.  Where many points are optimal, the one answered may differ from before; it is
  optimal and certified.  A prepared target layer on a state-space model now uses the previous target as its start
  after the disturbance estimate moves.
- `qpSolve` no longer answers `Infeasible` for a problem with a feasible point when a nearly singular `H` passes
  the definite method's test: the exact LP decides.  A semidefinite problem's start is not taken from a point far
  beyond the data, the caller's included (a target layer's `from` 10¹² away gave a wrong target), and a far
  vertex that the smallest-point start cannot replace (past 20 variables) declines instead of being certified.
- **A target layer prepared once per model and specification**: `steadyStateTargetsPrepared(model, spec,
  uBounds, env)` and its `at(model, spec, uBounds, u, env, from)` per cycle answer as `steadyStateTargets`
  does, to the bit, reusing each level's prepared QP.  With `from` the previous cycle's target, the first
  level starts there when it is feasible and needs the exact LP only when it is not: in a three-input,
  three-setpoint layer a cycle then allocates 151 KiB instead of 266 KiB.  The default is the exact LP
  every cycle, whose answer depends on the cycle's data alone.
- Under `exact on`, a limit of `floor`, `ceil` or `round` at an irrational jump no longer answers a limit
  that does not exist: `limit(floor(x^3), x, 3^(1/3))` stays unevaluated (it answered `2`), and the
  one-sided limits are exact (`3` from above, `2` from below; the first was `3.0`).
- Under `exact on`, a definite integral whose bounds differ by less than a `Double` can tell is no longer `0`,
  and a staircase integral keeps the jump beside such a bound: `integral(floor(x), x, 0, 4 + 1/10^20)` is
  `6 + 4/10^20` (it was `6`).
- Under `exact on`, `kkt` states its complementary-slackness rows exactly (`mu0 * x^2 = 0`, not
  `x ^ 2.0`), so no `rationalize` offer appears, and the `stationary` note writes its points as the answer
  does (`(x, y) = (0, 0)`, not `(0.0, 0.0)`).
- Under `exact on`, a root beside a multiple root is no longer lost: `solve(x^2*(x^2 + 10*x - 1) = 0, x)`
  binds all three roots (it bound two), `>=` keeps the bound `-5 + √26`, and `singularities` and `domain` of
  `1/(x^2*(x^2 + 10*x - 1))` see the pole there.
- A negative `Double` of magnitude above about `2⁶³` converts to the right exact rational in the browser
  build: `lp` called a box of `±10¹⁹` infeasible there, and an interval endpoint of that kind displayed
  wrongly.  The JVM was not affected.
- The MCP server answers every request it has read before it exits at the end of its input: a caller that
  writes its requests and closes stdin at once got only the first answer.  A last request with no newline after it
  is answered too.
- **`leonardo-mcp` runs on the MCP Java SDK 2.2.0**, with Jackson 3.2.4 and Reactor 3.9.0.  The SDK's own
  choices were Jackson 3.2.1, which carries seven advisories, and a Reactor release candidate.
- `qpSolve`'s certificate measures each constraint, and the gradient, against the variables it involves.
  A large value of an unrelated variable could hide a violated bound or a non-zero gradient, and such a
  point was certified.  No answer the solver gives changes; such points are now declined.
- **Numeric recursive least squares**: `rlsUpdate` over `_MatrixValue`/`Double`, answering
  `Either[RlsFailure, …]` with the reason, bit for bit the expression form's numbers.
- **An uncertified derivative-free minimiser**: `minimizeDerivativeFree(f, x0, lo, hi[, integer], method, env)`
  over an `Array[Double] => Double`, by pattern search (integer coordinates supported) or Nelder–Mead,
  steps relative to each variable's scale, deterministic.  Its answer is an `UncertifiedMinimum`, never
  a certified `MinimizeResult`.  New budget: `Limit.MaxDerivativeFreeEvaluations`.
- `arx`, `arxMimo` and the `arx` prompt function fit long data much faster: the excitation test reads
  the singular values off the triangular factor of a QR instead of the tall regressor matrix
  (2000 samples, 16 coefficients: about 7 ms on the JVM, where the SVD took 0.13–0.8 s).
- `svd` of a tall matrix costs what its size says, and with it `rank`, `pinv`, `cond`, `nullspace`,
  `orth` and `lsqfit`'s identifiability test: completing `U` no longer builds an `m×m` table, so
  `svd` of a 1983×16 matrix takes about 6 ms on the JVM (it took 0.13–0.44 s), and a 20000×20 one
  answers where it ran out of memory.

## 3.8.3 — 2026-11-01

**New in the library and at the prompt**

- **Optimisation, a new package.** `stationary` lists every stationary point of a polynomial
  objective (elimination with case splits, an exact Gröbner basis where that gives up) and the
  REPL classifies each as a local minimum, maximum or saddle; `convex` proves or refutes
  convexity; `lagrange` and `kkt` handle equality and inequality constraints. Numerically:
  `minimize` (`gd`, `newton`, `bfgs`, `pbfgs`, the method always named), `qp` for convex
  quadratic programs (positive definite or semidefinite), `lsqfit` for nonlinear least squares and
  curve fits, `nlp` for constrained nonlinear programs (`sqp`, `auglag`), and `lp`, an exact linear
  program solver. Every numeric answer is certified; an uncertified one is declined with the
  reason as a note.
- **Control and MPC.** `mpcMatrices` (prediction matrices), `linearize` (a nonlinear model at an
  operating point), `arx` / `arx2tf` / `arx2ss` (identification from data, several inputs, and
  several coupled outputs), `dlsim` (discrete simulation), `dare`, `dlqr`, `dlyap`, `kalmanGain`,
  `kalmanStep` (the stabilising solution only), and at the prompt `tfpoles`, `tfzeros`, `isStable`,
  `isStableDiscrete`, `stateSpace`, `c2d` (now also `foh`, `impulse`, `matched`, `forward`,
  `backward`, and prewarped Tustin), `controllable`, `observable`, `ctrb`, `obsv`, `routhTable` and
  `acker`. The browser draws a root locus (`rlocus`).
- **Matrices.** `chol`, block matrices (`hcat`, `vcat`, `blkdiag`, `repmat`, `kron`, `ones`,
  `submatrix`), `svd`, `pinv`, `rank`, `cond`, `nullspace`, `orth`, `norm` (1, 2, inf, `fro` or any
  `p` for a vector), `dot`, `cross`, `trace` and `size`. `eigen` now answers random dense matrices
  (a Francis double-shift QR iteration replaced one that declined most of them from 3×3 up).
- **Statistics and probability.** Bayesian inference (`betadist`, `gammadist`, `bayes`,
  `posterior`), seeded sampling (`draw`, reproducible across the JVM and the browser) and `prbs`;
  ridge and weighted regression; recursive least squares (`rls`); `median`, `sort` and sample
  `quantile`; two-sample, proportion, variance and independence tests and `anova`; the
  geometric, hypergeometric and F families; `bincounts`, and `hist` in the browser.
- **Calculus, equations and more.** `ode` solves linear systems by the matrix exponential and
  integrates time-varying and nonlinear systems with a certified error, and `odeStep` / `odeSolve`
  expose the integrator; Taylor coefficients come from power-series arithmetic (faster, and exact
  on exact input); `maximum`, `minimum`, `max`, `min`, `clamp`, `softplus`; interval arithmetic
  with rigorous bounds, `[lo, hi]`; `dft`, `idft`, `conv`; `cnf`, `dnf` and the defuzzification
  methods at the prompt; `solveSystem` with more equations than unknowns, the equations also
  written as a column `[[eq1], [eq2]]`, every refusal with its reason.
- **Exact arithmetic reaches further.** Calculus stays exact on exact input and on names bound to
  exact values; `lu` (a singular matrix included), `A^n`, `jordan` with rational eigenvalues,
  Sylvester and Lyapunov equations, `solveSystem` and `stationary`'s rational points are exact; in
  exact mode two values are equal when they agree to the working precision, with a note saying so;
  square roots stay exact surds, shown `√13` and typed back with `√`; `rationalize(x)` makes a
  decimal exact on request, and the REPL offers it when an exact input came back as decimals that
  look exact.
- **Library API.** Every work and size budget is configurable through `Environment.limits`
  (`env.withLimit(Limit.X, n)`); the REPL and the browser keep the defaults. `compile` takes
  several variables or a whole matrix. `cli.ShareEncoding`, the run-link format, is public, and
  `Session.figure` draws the drawing commands as an SVG image.
- **REPL and browser.** Under `pretty on` answers use the fewest brackets and a binary minus
  (`4 - k*k`); a definition whose formula already computes echoes its current value on a `= …`
  line, and an exact matrix assignment echoes the matrix; the browser adds `curve`, `arrows`,
  `polygon` and layered figures (`;`), and enforces a Content-Security-Policy.

**Answers that changed** — re-check results that depended on these:

- `fourier` is the **two-sided** transform and declines where the integral diverges
  (`fourier(exp(-t), t, w)` declines; the old one-sided answer is `fourierCausal`).
- `eigen`, `eig` and the numeric `jordan` list eigenvalues by real part, then imaginary part.
- `expand` writes a one-variable polynomial by descending degree and divides a sum by a numeric
  divisor term by term.
- `minimize` answers only a minimiser, never a maximum or saddle; `stationary` calls an extremum
  local.
- A numeric `limit` that only seemed to converge declines (`limit(sin(x)/1e7, x, inf)`).
- `jacobian` and `hessian` are Cartesian only, and `grad`/`hessian` refuse a vector argument;
  `eig` refuses a defective matrix instead of returning dependent eigenvectors.
- `differentiable(step(x), x)` is `x != 0` (it was `false`).
- A computed fraction, imaginary or negative number in a divisor or a power is printed bracketed,
  so a printed answer types back as itself; exact square roots print `√2` where they printed
  decimals (`:save` writes them as `(2^(1/2))`), and `(2^(1/2))^2 == 2` is exactly true, so its
  working-precision note no longer appears; `rationalize(x)` defaults to the digits that give the
  small fraction; a `qr` of dependent columns says why it stays unevaluated.
- `solveSystem` declines an over-determined numeric system whose columns are nearly dependent.
- Very large exact numbers are now held to measured budgets: an exact `+ − × ÷` or matrix power
  past them stays unevaluated instead of running for minutes — a quotient of two large integers
  included, and the exact `mean`, `variance`, `det`, `inv`, `lu` and `solveSystem` over a long or
  large-denominator input.  A sum of two large integers, refused before, is now computed.
- `limit` looks at the scales an expression is written with: `limit(exp(-1e-20/x), x, 0, +)` is `0`
  (it was `1.0`), and limits whose two sides disagree below the old sample points, or whose value
  shows only past the old samples at infinity, now decline instead of answering wrongly.
- `minimize` refuses a maximum hidden below its old witness step, and answers steep, flat or shifted
  objectives it declined (`1e40*(x-1)^2`, `(x-1)^2 - 1e101`).  A `laurent` expansion no longer puts a
  pole at a regular point; `solveSystem` solves a system with two radicals in any units, and declines,
  rather than fits untested, a large over-determined one whose rank it cannot test.
- In exact mode `limit` at a surd point, a limit that is a surd, sums and products of exact limits at
  infinity, and `laplace`/`invlaplace` with a shifted step keep their exact answers.
- In exact mode the working precision keeps its digits for a small value: `exp(-100)` is
  `3.7201E-44` (it was `0`) and `ln(1 + 10^-40)` is `1.0E-40`.  As a consequence `sin(pi)` shows the
  sine of `pi`'s approximation, a number near `10^-43`, where it showed `0`; `sin(pi) == 0` is still
  `true`, with its working-precision note.

**Fixes.** Dozens of thresholds that silently assumed unit-sized input are now relative to the
problem's own scale (rank, pivots, roots, degrees, certificates), so the same question in other
units gets the same answer. The 2026-10-23 audit's edge cases — wrong answers and wrong refusals
across limits, inequalities, transforms, statistics and the math editor — are fixed. `:save` and
share links write every value at full precision and reload it in its own tier. Named exact
matrices multiply exactly, and a matrix is never used as a scale factor. Nothing deeper than the
browser can walk is accepted or built. A large matrix literal parses several times faster.
`hist` on a sample spanning the whole number range draws its bins, or says why it cannot; the
browser's `:save`/`:load` answer when storage is blocked instead of failing silently.

**Supply chain.** MathLive is at 0.111.3, past 0.111.2's security release (the math editor's
virtual keyboard accepts messages from its own origin only), the floor its advisories require. The release
build overrides BouncyCastle to 1.86, clear of the 1.78.1 advisories. Workflows hold no more
permission or stored credential than their steps need. The architecture diagram is exported as
GraphML for Gephi and yEd under a standing check, and an eighth guard keeps the grammar's words
reserved; three guards were tightened where they could be passed (HTML case, titled links, string
literals).

## 3.8.2 — 2026-10-06

*A correctness fix. Upgrade.*

- **A leading minus now negates only the first term.** Since the grammar's first release, a sign
  at the start of an expression applied to the whole sum: `-1 - 1` evaluated to `0`, `-x + y` to
  `-(x + y)`, and `-2*x - 3` to `-2x + 3`. It now reads as written everywhere an expression is
  parsed — the REPL, the browser, `Parser.parse`, function arguments, equations and inequalities.
  `solve(-x + 1 = 0, x)` answers `x = 1` (it answered `x = -1`), and `solve(-x^2 + 4 > 0, x)`
  answers `-2 < x < 2` (it answered `false`). An expression with a single leading term — `-x`,
  `-3k`, `-(a + b)`, `-2^2` — parses exactly as before.

> **Saved sessions and share links can change meaning, and that includes ones Leonardo wrote.**
> A line such as `f := -x + y` in a `:save`d script or a shared link was evaluated wrongly by
> every earlier release and is evaluated correctly by this one. The library's own output was
> affected too: a sum beginning with a negative number — which `simplify`, `consolidate` and the
> exact tier can produce — prints as `(-3.0 + x)`, and earlier releases read that back as
> `-(3 + x)`. Re-check any result computed from such a line.

> **Binary compatibility.** Both artifacts are binary-compatible with 3.8.1; MiMa finds no change.

## 3.8.0 – 3.8.1 — 2026-10-02

*On Maven Central.* The browser release: Leonardo runs in a web page, renders LaTeX, and comes
with a course of lessons. 3.8.1 changed only the browser page's layout, described in the first
entry below.

- **Browser REPL** — the library and the REPL are cross-built for Scala.js, and the full REPL
  runs at [`/app`](https://lycogrypho.github.io/Leonardo/app/) with nothing to install: plotting
  (`plot`, `points`, `bode`, `nyquist`), shareable links that carry a whole session in the URL, a
  settings panel, and `:save` / `:load` backed by browser storage. Every GitHub Release now
  attaches the app as `leonardo-app-<version>.zip`, which runs from any folder. The Maven
  artifacts remain JVM-only. *Since 3.8.1:* on a wide window a plot opens in a column beside
  the REPL rather than below it (on a narrow window, or a browser without `:has()` support, it
  stays below), and the page header shows the project banner, as the documentation site does,
  in place of a text title.
- **LaTeX** — a new `latex` package renders any expression as math-mode LaTeX (`ToLatex`). In the
  REPL, `latex on` offers each result's LaTeX on a second channel, which the browser typesets
  beside the answer; the printed text itself never changes.
- **Visual math editor** — in the browser, a formula can be entered in a math field. Integrals,
  derivatives, limits, sums, products, binomials and `|x|` convert into the grammar, and anything
  the grammar does not know is refused rather than guessed.
- **New in the language** — `abs` (absolute value and complex modulus, exact on exact input);
  finite `sum` / `product`; integral and `defuzz` limits that accept any expression
  (`integral(sin(x), x, 0, 2*pi)` used to be a parse error); and `control.frequencyResponse` /
  `nyquistSweep`, log-spaced sweeps with the phase unwrapped.
- **Lessons** — twenty lessons in two branches, *at the prompt* and *in your program*, every
  example executed when the site is built. Each transcript carries a link that opens the browser
  REPL with that session already loaded.
- **Fixes.** Saved sessions and share links now reproduce definitions exactly — a constant inside
  a definition was written at five decimals, and a long exact rational as a decimal, so a
  reloaded session could compute different numbers. `simplify` and `expand` reduce derivatives
  and integrals, as plain evaluation always did. Session precision and `pretty` now reach
  composite results, not only bare values, and `pretty` and `latex` no longer hide each other. A
  plot reports the samples it had to drop, and refuses a grid that would miss an expression
  defined only at whole numbers. `exact precision` is capped at 1000 digits. A call to a function
  the grammar does not know, such as `sqrt(x)`, is now flagged instead of being read silently as
  a product.
- **Supply chain and maintenance.** Repository guards rewritten in Scala, plus a new one that
  fails the build on a broken documentation link; JVM dependencies covered by security-advisory
  alerts; `scala-parser-combinators` held at 2.4.0, because 2.5.0 would raise the minimum JDK
  from 8 to 17 for every consumer; Scala 3.3 LTS, JLine 3 and sbt 1 pinned against unreviewed
  major upgrades.

> **Binary compatibility.** `leonardo` is binary-compatible with 3.7.2 — MiMa finds no change. The
> REPL artifact `leonardo-repl` is not, in exactly one place: splitting its source for the
> Scala.js build removed the compiler-generated class `cli.Repl$package`. No source change is
> needed, but code compiled against 3.7.2's REPL artifact must be recompiled — which is why this
> is 3.8.0 rather than 3.7.3, chosen from MiMa's report as 3.7.2's note promised. 3.8.1 changed
> no library or REPL source, so both artifacts are binary-compatible with 3.8.0.

## 3.7.2 — 2026-09-13

*On Maven Central.* The control-theory release.

- **`control` package** — transfer-function algebra (`series`, `parallel`, negative `feedback`),
  poles, zeros, stability, step and impulse response, Bode and Nyquist, state space with
  controllability and observability, and continuous-to-discrete conversion (ZOH, Tustin).
  A transfer function is an ordinary `Ratio`, not a new type, so `simplify`, `derive`,
  `substitute` and the exact tier all apply to one unchanged.
- **`expm(A)`** — matrix exponential by scaling-and-squaring with a Padé approximant, correct
  for defective matrices where the eigen route has no basis to work in.
- **One-sided z-transform** — `ztrans` / `invztrans`, with the inverse by partial fractions.
- **Fixes.** Rank is decided by QR rather than a Gram determinant, which was scale-dependent
  and could report a controllable plant as uncontrollable; generated variable names in the ZOH
  path are now capture-safe; a dead division-by-zero guard in `rationalCoeffs` was reached and
  repaired; `routh` released as a usable variable name.
- **Removed:** the unused `expr` package and its `EvalResult` enum. Public API, so a binary
  break — but nothing referenced it, and it shipped in a patch release. See the note below.
- **Supply chain and encoding.** Every workflow action pinned to a commit SHA and *enforced* by
  a CI guard; source-encoding guards; MiMa wired into CI.
- Documentation reviewed across every page; the architecture diagram is now pan- and zoomable.

> **Note on the version number.** Removing `expr` was a binary break and should have made this
> a minor release. Nothing outside the library ever referenced `EvalResult`, so no consumer can
> observe it, and 3.7.2 stands. The practice that follows: the number is chosen at release time
> from what MiMa reports, never declared in advance.

## 3.7.1 — 2026-09-08

*First release on Maven Central.*

- Published as `it.grypho:leonardo` and `it.grypho:leonardo-repl` for Scala 3.3 LTS.
- README restructured around what the project is and how to depend on it.

## 3.7.0 — 2026-09-06

*Not published — the release pipeline itself.*

- Split into two artifacts so that **a library consumer never resolves JLine**: `leonardo` is
  everything except the REPL, `leonardo-repl` is the REPL and the only thing needing a terminal
  library.
- Relicensed **GPL-3 → Apache-2.0**; moved to the `it.grypho` namespace; releases driven by a
  git tag alone; JitPack dropped.

## 3.6.0 – 3.6.3

- **Vector calculus** — `grad`, `div`, `curl`, `laplacian`, `jacobian`, `hessian` over an
  explicit ordered coordinate tuple, in Cartesian, cylindrical and spherical coordinates (both
  the physics and the mathematics angle conventions).
- **Numeric sequences** — `fib`, `lucas`, `pell`, `jacobsthal`, `binom`, `catalan`, `harmonic`,
  and a generic `tabulate` that gives every function a tabulated form.

## 3.5.0 – 3.5.6

- **The integration programme.** A data-driven table of integrals over a pattern-rewrite
  engine, plus non-linear u-substitution, trigonometric and hyperbolic substitution,
  the Weierstrass half-angle substitution, full partial fractions with repeated and complex
  roots, and reduction formulas for `tan`/`sec`/`csc`/`cot` powers.
- **Twelve new functions** — the hyperbolics and their inverses, and the reciprocal trig
  functions `sec`, `csc`, `cot` and their hyperbolic counterparts.
- **Special integral functions** — `Si`, `Ci`, `Ei`, `li`, `fresnelS`, `fresnelC`.
- Repeated poles in the inverse Laplace transform.

## 3.0.0 – 3.4.0

- **Domain analysis** — `domain`, `differentiable`, `singularities`.
- **Inequality solving** — `solve(x^2 - 4 > 0, x)` answers `x < -2 or x > 2`.
- **Laurent series**, **base conversion** (`0xFF`, `0b1011`, balanced ternary), **separable
  ODEs**, and the rewrite engine the integral table is built on.

## 1.1.8 – 2.11.6

The bulk of the library, developed before any of it was distributed:

- **Exact arithmetic** — a rational tier with arbitrary-precision transcendentals, exact
  matrices, and a benchmarked gcd policy.
- **Logic** — boolean, three-valued (Kleene) and fuzzy, over one shared rule table, plus a
  symmetric-ternary encoding.
- **Probability and statistics** — distributions as first-class values, expectation and
  variance by a linearity rule table, descriptive statistics, regression by QR, and elementary
  inference.
- **Series** — Taylor, Maclaurin, Fourier and Padé.
- **Special functions** — the factorial and gamma family, then the analytic tier (`erf`,
  incomplete gamma and beta, `digamma`).
- **Comparison operators**, **ODEs** (closed-form and Runge–Kutta), **integration by parts**,
  **reduction formulas** and **partial fractions**.
- Complete ScalaDoc, and the documentation site on GitHub Pages.
