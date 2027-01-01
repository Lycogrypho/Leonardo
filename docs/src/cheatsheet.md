---
title: Cheatsheet
nav_order: 14
---

<img src="logo_bw.svg" alt="" style="height:80px;width:auto;float:right;margin:0 0 8px 16px"/>

# Leonardo Cheatsheet
<div style="clear:both"></div>

Quick reference for the interactive [REPL](https://en.wikipedia.org/wiki/Read%E2%80%93eval%E2%80%93print_loop) and all mathematical expressions: every command,
function, operator, constant and slot word has a row, with its default and its limits.  An item
marked **Browser only** exists only in the [browser REPL](https://lycogrypho.github.io/Leonardo/app/), one marked **Terminal only** only at
the terminal prompt, and one marked **Library API** only to a Scala program.  For full detail on
any command run `help <command>` at the REPL prompt; `help greek`, `help fact`, `help taylor`,
`help pade` and `help fourierSeries` are topic pages.  A word that switches a setting (`exact`,
`pretty`, `latex`, `names`, `colors`, `logic`) typed alone shows the current setting.

A *Result* written as code is **exactly what a fresh session prints** at the default settings —
`55.0`, `((x ^ 3.0) / 3.0)` — and is checked on every build by running the row; the mathematical
form, where it reads differently, is in the *Notes*.  A table that needs a setting (`exact on`) says
so above it.

---

## REPL session commands

| Command | Description |
|---|---|
| `help` / `?` | Full command listing |
| `help <cmd>` / `? <cmd>` | Detail for one command |
| `env` / `vars` | Show all bindings and definitions |
| `precision <n>` | Set display/comparison precision (default 5, 0 to 15). A non-zero value that would round to `0.0` shows in significant digits instead: `1e-8` at 5 is `1.0E-8`. Rounding is for display only, but the `=` tolerance is `0.5·10^-precision`, and a numeric definite integral and `ode` read it as the accuracy asked for |
| `colors dark\|light\|none` | **Terminal only** — [syntax-highlight](https://en.wikipedia.org/wiki/Syntax_highlighting) scheme (default `dark`); the browser page has no highlighting and offers no control for it |
| `pretty on\|off` | Multi-line matrix display, echo included, and answers written with the fewest brackets and a binary minus, `4 - k*k` (default `off`); `:save` is unchanged; turns `latex` off |
| `latex on\|off` | Also render each result as [LaTeX](https://en.wikipedia.org/wiki/LaTeX) (default `off`); the printed text is unchanged, and the browser REPL typesets it *beside* the text. Turns `pretty` off — a typeset matrix already carries the layout |
| `names on\|off` | Announce each newly-seen free variable (default `off`). A name used as a function it is not — `sqrt(x)` — is reported whatever this is set to |
| `exact on\|off` | Exact [rational](https://en.wikipedia.org/wiki/Rational_number) arithmetic (default `off`), decided when a literal is parsed; a square root of a fraction stays an exact [surd](https://en.wikipedia.org/wiki/Quadratic_irrational_number), `√13` or `(3 + 2√2)`, typed with `√` (`√13`, `2√13`, `√(x + 1)`) and saved in ASCII as `13^(1/2)`; a quadratic's irrational roots and a 2-norm come back as exact surds (`norm([[2], [3]])` is `√13`); `i` is exact, so `(1 + 2i)*(3 - i)` is `(5 + 5i)` and `tfpoles` answers a Gaussian-rational pair exactly |
| `exact precision <n>` | Digits an irrational is approximated to, in [arbitrary precision](https://en.wikipedia.org/wiki/Arbitrary-precision_arithmetic) (default 30, 1 to 1000): decimal places, and never fewer significant digits for a value below one, so `exp(-100)` is `3.7201E-44`, not `0` |
| `simplify <expr>` | Structural simplification, after evaluating every call in the expression (a derivative, a solver, `sin(1)`) as plain evaluation would; it also collects like terms (`2*x + 3*x` → `(5.0 * x)`), reads `sin(x)^2 + cos(x)^2` as `1.0` and cancels common factors (`((x + h)^2 - x^2)/h` → `((2.0 * x) + h)`). Definitions are expanded, numeric bindings are not; a `solve` inside it does not bind |
| `expand <expr>` | Distribute products over sums and collect like terms; same preparation as `simplify`. An answer in one variable is written by **descending** degree (`(x + 1)^2` → `x^2 + 2x + 1`); several variables keep the order they first appear in. A sum over a numeric divisor is divided term by term: `(4x3 + 6x4)/2` → `2x3 + 3x4`. A product whose expansion would be deeper than 200 levels (about 200 terms) is left as written, with a note |
| `eval <expr>` | Evaluate substituting current bindings |
| `samples <expr> <v> <lo> <hi> [n]` | Sample function on a uniform grid (default 200 pts, max 100 000); a point with no finite value is dropped and a note says how many survived; an expression defined only at whole `v` (a `sum` bound) is refused, naming the integer grid to use |
| `truth <expr>` | [Truth table](https://en.wikipedia.org/wiki/Truth_table) over the expression's free variables, each enumerated as a boolean (max 16); the header is the formula as typed, and a `?` that comes from a relation is explained in a note |
| `truth3 <expr>` | [Three-valued](https://en.wikipedia.org/wiki/Three-valued_logic) (Kleene) truth table: false / unknown / true (max 10 variables) |
| `time <line>` | Run the line (an expression, an assignment or a command) and add its elapsed wall-clock time as a note; the answer is the one the line gives alone. The figure varies between runs, and the browser is slower than the JVM; `digits(x)` measures an exact answer's size instead |
| `logic symmetric on\|off` | Spell truth values as -1 / 0 / 1 (default: off) |
| `logic minmax\|product\|lukasiewicz` | Fuzzy [t-norm](https://en.wikipedia.org/wiki/T-norm) family (default: minmax) |
| `unset <name>` | Remove a binding or definition |
| `:save <file>` | Write session to a replayable script (browser: its own storage); an existing save of that name is replaced, and the answer says so |
| `:load <file>` | Run a session script, restoring its settings, bindings and definitions (browser: its own storage) |
| `quit` / `exit` | Leave the REPL |
| `plot <expr> <v> <lo> <hi> [n]` | **Browser only** — draw `y = f(x)` as a line |
| `points <expr> <v> <lo> <hi> [n]` | **Browser only** — draw the samples as points, axes locked to the same scale |
| `bode <expr> <v> <wMin> <wMax> [n]` | **Browser only** — [Bode diagram](https://en.wikipedia.org/wiki/Bode_plot): dB and unwrapped degrees, log frequency axis (`wMin > 0`) |
| `nyquist <expr> <v> <wMin> <wMax> [n]` | **Browser only** — [Nyquist diagram](https://en.wikipedia.org/wiki/Nyquist_stability_criterion) in the complex plane, axes locked |
| `rlocus <G> <v> <kMin> <kMax> [n]` | **Browser only** — [root locus](https://en.wikipedia.org/wiki/Root_locus_analysis): the closed-loop poles of `G` over a gain band (geometric when `kMin > 0`), one continuous line per branch, axes locked |
| `hist <sample> [bins]` | **Browser only** — [histogram](https://en.wikipedia.org/wiki/Histogram) over the sample's range; the bin count defaults to Sturges' rule. A trailing integer is the count only when what precedes it is a sample (`hist y * 2` is the sample `y * 2`); every cell must be a real number. `bincounts` gives the same counts anywhere |
| `curve <2×1 column> <v> <lo> <hi> [n]` | **Browser only** — trace the column as `v` runs over the range, axes locked |
| `arrows <2×n matrix>` | **Browser only** — an arrow from the origin to each column, axes locked |
| `polygon <2×n matrix>` | **Browser only** — the filled polygon whose vertices are the columns |
| `<draw> ; <draw> ; …` | **Browser only** — several drawing commands as layers of one figure, with a legend (`bode` is drawn alone). `Session.figure(lines*)` (**Library API**) renders the same lines as [SVG](https://en.wikipedia.org/wiki/SVG) |

The drawing commands take their points from the same sampling as `samples`, never from its
printed table, and are not reserved words: at the terminal `plot` is an ordinary free name.  A
shareable link (browser) carries the session's settings, bindings and definitions, never a figure.

---

## Assignment

`=` is always an equation relation, never assignment. Use `:=` for binding.

| Syntax | Meaning |
|---|---|
| `x := 3.14` | Numeric binding (constant right-hand side) |
| `f := sin(x) + x` | Symbolic definition ([late-bound](https://en.wikipedia.org/wiki/Late_binding): follows redefinitions). When the formula already computes with the current bindings, the echo adds its value now on a second, indented line starting `=`; the definition stays late-bound |
| `p(t) := t^3 - 2*t` | A definition with a parameter list, like a mathematical [function](https://en.wikipedia.org/wiki/Function_(mathematics)): `p(2)` is `4.0`, `p(x + h)` applies it symbolically, the argument replacing `t` only; `q(u, v) := …` takes several, substituted at once. Bare `p` is the body, so `derive(p, t)` is the derivative (the partial one with several parameters). The body is applied when defined |
| `h := 2*x = x + 1` | Named equation (pass to `solve`) |
| `g := consolidate(f)` | Freeze the current value of `f` into `g` (not late-bound) |
| `L, U, P := lu(A)` | Tuple binding from a 1×n decomposition result (any row result: `r, c := size(A)`); the number of names must match |
| `unset x` | Remove a binding; needed before solving for `x` again, since `solve` binds its answer |
| `A := [[1/2, 1], [0, 1]]` | In exact mode an exact matrix is stored as its formula, but a formula naming no variable echoes the matrix it computes (stacked under `pretty on`), so `H := transpose(...)` shows the matrix, not the call |

---

## Expression syntax

| Syntax | Meaning |
|---|---|
| `+` `-` `*` `/` | Arithmetic |
| `^` | Power ([right-associative](https://en.wikipedia.org/wiki/Operator_associativity): `2^3^2` = `2^9`); `e^x` behaves as `exp(x)` |
| `-x` | Unary minus; a leading sign belongs to the first term, so `-1 - 1` is `-2` |
| `3sin(x)` / `3x` | Implicit multiplication. Two names written together are **one** name: `thetaphi` is a variable, `theta*phi` the product |
| `1.5e-3`, `2e3` | [Scientific notation](https://en.wikipedia.org/wiki/Scientific_notation): `0.0015`, `2000.0` |
| `(expr)` | Grouping |
| `a, b := …` / `;` | A comma separates arguments and tuple names; `;` separates figure layers in the browser |
| `(-8)^(1/3)` | A fractional power of a negative number is the **[principal complex value](https://en.wikipedia.org/wiki/Principal_value)**, `1 + 1.732i`, not the real cube root `-2` — in every tier: `limit(x^(1/3), x, -8)` and `integral(x^(1/3), x, -8, -1)` answer it too. `domain(x^(1/3), x)` is the *real* domain, `x >= 0`; for the real cube root of `x < 0` write `-(-x)^(1/3)` |
| `√x` | [Square root](https://en.wikipedia.org/wiki/Square_root) of the factor that follows: `√13`, `2√13` (= `2·√13`), `√(x + 1)`; `√13^2` is `(√13)^2`. The exact surd in exact mode, the `Double` root (as `13^0.5`) otherwise |

The prompt's grammar is ASCII apart from `√`, `π`, `γ`, `φ` and the aliases `Γ` and `β`; `≤`, `≥`,
`≠`, `×`, `÷` and `|x|` are read only by the browser's math editor, which converts them.  **A name the
grammar does not know is a variable**, so `sqrt(x)` is the product of a variable `sqrt` with `x`; the
REPL notes every such call whatever `names` is set to.

### Built-in constants

The named constants are **symbols**: a formula, a definition and `:save` write `pi`, not `3.14159`.
Outside exact mode each evaluates to its `Double`; in exact mode it stays symbolic (`pi/2` is
`pi/2`, `sin(pi/6)` is `1/2`, `cos(pi/7)` is read at the working precision).

| Token | Value |
|---|---|
| `pi`, `π` | [π](https://en.wikipedia.org/wiki/Pi) ≈ 3.14159 |
| `e` | [Euler's number](https://en.wikipedia.org/wiki/E_(mathematical_constant)) ≈ 2.71828 |
| `eulergamma`, `γ` | the [Euler–Mascheroni constant](https://en.wikipedia.org/wiki/Euler%27s_constant) ≈ 0.57722 (`gamma` stays a free name) |
| `goldenratio`, `φ` | the [golden ratio](https://en.wikipedia.org/wiki/Golden_ratio) (1 + √5)/2 ≈ 1.61803, the exact surd `(1/2 + √5/2)` in exact mode (`phi` stays a free name) |
| `i` | [Imaginary unit](https://en.wikipedia.org/wiki/Imaginary_unit) (√−1); `i1`, `idx` stay names, `im` is the imaginary part |
| `inf` | +∞ |
| `-inf` | −∞ |
| `true`, `false`, `unknown` | The truth values (see *Logic*); `unknown` is the third, Kleene, value |

None of them can be rebound: `pi := 3` is refused.

### Intervals

[Interval arithmetic](https://en.wikipedia.org/wiki/Interval_arithmetic) with bounds that are guaranteed to enclose the true result:

| Syntax | Result | Notes |
|---|---|---|
| `[lo, hi]` | | A closed interval with **rigorous** bounds (outward rounding); `[a, a]` is the number `a`; `lo > hi` stays as written. In exact mode the endpoints are exact rationals. Displayed outward at the session precision |
| `[2.95, 3.05]` | `[2.94999, 3.05001]` | A decimal end that is not exactly a `Double` is rounded outward, so the interval contains the values typed |
| `[1, 2] * [-1, 3]` | `[-2.0, 6.0]` | `+ - * /` and integer/fractional powers |
| `[-2, 1]^2` | `[0.0, 4.0]` | Even power through zero starts at 0 |
| `sin([0, pi])` | `[0.0, 1.0]` | Extrema inside are found |
| `[1, 2] - [1, 2]` | `[-1.0, 1.0]` | **Not** 0: occurrences are independent (correct) |
| `[1, 3] < [2, 4]` | `unknown` | Decided only if it holds for every pair of points |
| `exp ln log sin cos tan asin acos atan sinh cosh tanh abs` | | The covered functions. A divisor containing 0, `tan` across a pole, a domain exceeded, or any other function: stays symbolic |

---

## Mathematical functions

### Integer parts

The [floor and ceiling](https://en.wikipedia.org/wiki/Floor_and_ceiling_functions), [rounding](https://en.wikipedia.org/wiki/Rounding) and the [modulo](https://en.wikipedia.org/wiki/Modulo) remainder:

| Syntax | Result | Notes |
|---|---|---|
| `floor(-2.5)` | `-3.0` | |
| `ceil(-2.5)` | `-2.0` | |
| `round(2.5)` | `3.0` | A tie goes away from zero |
| `round(-2.5)` | `-3.0` | |
| `round(2.5, even)` | `2.0` | A tie mode: `away` (the default), `even`, `up` or `down` |
| `round(-2.7, zero)` | `-2.0` | Truncation towards zero |
| `round(3.14159, 2)` | `3.14` | To decimals; a mode may follow, `round(x, 2, even)` |
| `round(2.675, 2)` | `2.67` | The `Double` written `2.675` lies below the tie |
| `mod(-7, 3)` | `2.0` | The sign of the divisor |
| `mod(7, -3)` | `-2.0` | |
| `mod(7, 0)` | `mod(7.0, 0.0)` | A zero divisor stays as written |
| `derive(mod(x, 3), x)` | `1.0` | Between the jumps |
| `integral(floor(x), x, 0, 3)` | `3.0` | Split at the jumps of a linear argument; exact on exact input; at most 1000 pieces |
| `limit(floor(x), x, 1, +)` | `1.0` | Each side answers; the two-sided limit at a jump declines |
| `limit(floor(x), x, 1, -)` | `0.0` | |


| Expression | Meaning |
|---|---|
| `abs(x)` | [Absolute value](https://en.wikipedia.org/wiki/Absolute_value); on a complex value, the modulus (`abs(3 + 4i)` is `5.0`); exact on exact input |
| `re(z)` / `im(z)` | The [real and imaginary parts](https://en.wikipedia.org/wiki/Complex_number); on a real, the value itself and `0`, both in its tier (exact on exact input); element-wise on a matrix, so `re(tfpoles(G, s))` reads a row of poles. Reserved since 3.9.2: `re` and `im` are no longer variable names |
| `arg(z)` | The [argument](https://en.wikipedia.org/wiki/Argument_(complex_analysis)), in (−π, π]; `0` on a positive real, `pi` on a negative one (the named `pi` on exact input, and a multiple of `pi/4` on an exact complex value on an axis or a diagonal, `arg(-1 + i)` being `3*pi/4`; elsewhere a decimal, with a note); **`arg(0)` stays as written**, with a note: the angle of zero is undefined |
| `conj(z)` | The [complex conjugate](https://en.wikipedia.org/wiki/Complex_conjugate); a real is itself |
| `floor(x)` / `ceil(x)` | The greatest integer not above `x` / the least not below it. **Exact on exact input** (`floor(7/2)` is `3` in exact mode; a surd is decided by integer arithmetic, `floor((10^80 - 1)^(1/2))` is `10^40 - 1`); **a value that is an integer only as a working-precision reading is that integer** (`floor((3^(1/3))^3)` is `3`, `floor(log(10^15))` is `15`: read again at twice the precision, a reading converges to the integer), while a true exact value beside one keeps its side (`floor(3 - 1/10^40)` is `2`); the same for `round` at its half-integer jumps and for `step`; **outside exact mode a `Double` beside a jump is read as it is**, as in every language (`floor(125^(1/3))` is `4.0`, the cube root being `4.999999999999999`), except a logarithm of an exact power, which is its exponent (`floor(log(1000))` is `3.0`); element-wise on a matrix; a complex or interval argument stays as written. `derive` is `0` between the jumps and `differentiable` excludes them — infinitely many, so the answer stays symbolic, like `tan`'s |
| `round(x)` | The nearest integer, **a tie going away from zero**: `round(2.5)` is `3`, `round(-2.5)` is `-3` (Python and numpy go half to even; MATLAB and Excel agree with this) |
| `round(x, mode)` | The integer `x` rounds to in `mode`: a tie goes `away` from zero (the default), to the `even` neighbour, `up` towards +∞ or `down` towards −∞; **`zero` truncates** towards zero (`round(-2.7, zero)` is `-2`). The words are read only in this slot and are not reserved. Exact on exact input, as `round` |
| `round(x, n)` / `round(x, n, mode)` | `x` rounded to `n` decimals, `round(x·10ⁿ, mode)/10ⁿ`; a negative `n` rounds to tens, hundreds, …. Exact on exact input (`round(1/3, 3)` is `333/1000`); a `Double` answers the `Double` nearest the correctly rounded value of the binary number it holds, never forming `x·10ⁿ` (`round(1e300, 10)` is `1e300`). A number of decimals that is not whole stays as written, with a note |
| `mod(a, b)` | `a - b*floor(a/b)`, the remainder **with the sign of the divisor** (Python's convention). On `Double`s it is the exact remainder of the two values, not that formula, which loses every digit once `a/b` passes 2⁵³; exact on exact input, and `0` when `a/b` is an integer only as a working-precision reading (`mod((3^(1/3))^3, 3)`); in `Double`, `mod(1, 0.1)` is `0.1`, since `0.1` is a little more than one tenth and fits nine times; `b = 0`, an infinite operand or a matrix stays as written |
| `exp(x)` | eˣ, the [exponential function](https://en.wikipedia.org/wiki/Exponential_function) |
| `ln(x)` | [Natural logarithm](https://en.wikipedia.org/wiki/Natural_logarithm); `ln(-1)` is the principal complex value `iπ`, `ln(0)` stays as written |
| `log(x)` | [log₁₀](https://en.wikipedia.org/wiki/Logarithm)(x); the exponent of an exact power in `Double` too (`log(1000)` is `3.0`, not `ln(1000)/ln(10)`'s `2.9999999999999996`); in exact mode at the working precision, and exact when the logarithm is rational (`log(100)` is `2`, `log(8, 4)` is `3/2`) |
| `log(x, b)` | log_b(x) |
| `sin(x)` | Sine ([trigonometric functions](https://en.wikipedia.org/wiki/Trigonometric_functions), radians); in exact mode `sin(pi/6)` is `1/2` |
| `cos(x)` | Cosine |
| `tan(x)` / `tg(x)` | Tangent; undefined at a pole |
| `asin(x)` | Arcsine ([inverse trigonometric functions](https://en.wikipedia.org/wiki/Inverse_trigonometric_functions)); stays as written on a complex argument, as do `acos` and `atan` |
| `acos(x)` | Arccosine |
| `atan(x)` | Arctangent |
| `sinh(x)` / `cosh(x)` / `tanh(x)` | [Hyperbolic](https://en.wikipedia.org/wiki/Hyperbolic_functions) sine / cosine / tangent |
| `asinh(x)` / `acosh(x)` / `atanh(x)` | [Inverse hyperbolic functions](https://en.wikipedia.org/wiki/Inverse_hyperbolic_functions); symbolic on a complex argument |
| `sec(x)` / `csc(x)` / `cot(x)` | Secant / cosecant / cotangent (`1/cos`, `1/sin`, `cos/sin`). `simplify` folds the ratio spelling into the reciprocal node, so there is one form of each: `1/cos(x)` → `sec(x)`, `cos(x)/sin(x)` → `cot(x)`, `1/cos(x)^2` → `sec(x)^2` |
| `sech(x)` / `csch(x)` / `coth(x)` | Hyperbolic secant / cosecant / cotangent; `simplify` folds `1/cosh(x)` → `sech(x)` |
| `step(x)` | [Heaviside unit step](https://en.wikipedia.org/wiki/Heaviside_step_function) (1 if x ≥ 0, 0 otherwise, so `step(0)` is `1.0`); `step(G, s, t)` with three arguments is the control step response; `differentiable(step(x), x)` is `x ≠ 0` |
| `maximum(a, b, …)` / `minimum(a, b, …)` | The larger / smaller argument — **element-wise** on matrices, a number spreading over every cell. `maximum` **joins** its arguments. At a tie the **first** argument wins, which is what the derivative uses: `derive(maximum(x, 2*x), x)` is `1` at `x = 0`. `differentiable` excludes the kinks: `differentiable(maximum(0, x), x)` is `x ≠ 0` |
| `max(v)` / `min(v)` | The largest / smallest **entry** of one array, over all entries (shape irrelevant). `max` **reduces** one array |
| `clamp(x, lo, hi)` | `x` limited to `[lo, hi]`, element-wise; bounds may be numbers or columns |
| `softplus(x, k)` | `ln(1 + e^(k·x))/k`, the smooth `maximum(0, x)` ([softplus](https://en.wikipedia.org/wiki/Softplus)); `k > 0`; computed without overflow (`softplus(1000, 1)` is `1000.0`) |
| `rationalize(x[, digits])` | Every decimal of `x` as its nearest fraction, **only when asked**: `rationalize(0.75)` is `3/4`, `rationalize(3.14159, 3)` is `355/113`. The default digits are the fewest that give the small fractions the decimals look like (`1.9999999999999991` → `2`), else the working precision at most 15; digits 1 to 15; a complex value converts part by part, to an exact complex value (`rationalize(0.5 + 2*i)` is `(1/2 + 2i)`); an interval declines. Offered in a note when an exact input came back as decimals that look exact |
| `dyadic(x)` | Every decimal of `x` as the **exact binary value it is stored as**: outside exact mode `dyadic(0.1)` is `3602879701896397/36028797018963968`, shown in full on a line that is the call; under `exact on` the literal is already `1/10`. A matrix's cells and a symbolic expression's leaves likewise, a complex value's parts too; an interval declines. `rationalize` gives the fraction a decimal was meant to be, `dyadic` the one it is |
| `decimal(x, n)` | `x` written to `n` decimals (0 to 1000), the last rounded half away from zero: **a value for reading**, not for arithmetic. Under `exact on`, `decimal(exp(1), 50)` is `2.71828182845904523536028747135266249775724709369996`, the irrationals read afresh at `n + 10` digits whatever the working precision; a `Double` writes its own binary value (`decimal(0.1, 20)` is `0.10000000000000000555`, with a note saying so). `:save` writes it as the call |
| `digits(x)` | The decimal digits of an exact value's longer term, a deterministic measure of what exact arithmetic carries: `digits(harmonic(10))` is `4` (`7381/2520`); a `Double` answers `17`, the digits that write it back exactly |

The order functions keep an exact value exact (they select, they do not compute) and stay
unevaluated on a complex or truth value and on a name with no value yet.

---

## Numeric sequences

| Syntax | Result | Notes |
|---|---|---|
| `fib(10)` | `55.0` | [Fibonacci](https://en.wikipedia.org/wiki/Fibonacci_sequence), standard indexing: `fib(0)=0`, `fib(1)=1` ([OEIS](https://en.wikipedia.org/wiki/On-Line_Encyclopedia_of_Integer_Sequences) A000045) |
| `fib(n, 1, 1)` | | The classic rabbit pair = `fib(n+1)` |
| `fib(5, 1.5, -pi)` | | Any numeric seeds — not just integers |
| `lucas(6)` | `18.0` | [Lucas numbers](https://en.wikipedia.org/wiki/Lucas_number), = `fib(n, 2, 1)` |
| `pell(5)` | `29.0` | [Pell numbers](https://en.wikipedia.org/wiki/Pell_number), `x(n) = 2x(n-1) + x(n-2)` |
| `jacobsthal(5)` | `11.0` | [Jacobsthal numbers](https://en.wikipedia.org/wiki/Jacobsthal_number), `x(n) = x(n-1) + 2x(n-2)` |
| `binom(10, 5)` | `252.0` | [Binomial coefficient](https://en.wikipedia.org/wiki/Binomial_coefficient); generalised: `binom(-1, 3) = -1`; the lower index must be whole |
| `catalan(5)` | `42.0` | [Catalan numbers](https://en.wikipedia.org/wiki/Catalan_number) |
| `harmonic(4)` | `2.08333` | [Harmonic numbers](https://en.wikipedia.org/wiki/Harmonic_number) |

In exact mode a term is computed exactly up to index 10 000, past which the call stays as written; in
`Double` a term that overflows stays as written too.

Under `exact on` the same functions answer over the integers and rationals:

<!-- cheatsheet-setup: exact on -->
| Syntax | Result | Notes |
|---|---|---|
| `fib(100)` | `354224848179261915075` | Over arbitrary-precision integers: a `Double` stops being exact at `fib(78)`, so this is not an approximation |
| `harmonic(4)` | `25/12` | |
| `sum(1/k, k, 1, 3)` | `11/6` | An exact term stays exact |

### Number theory

Best under `exact on`; outside it the answers are decimals and a whole number above 2⁵³ is refused.  Worked examples:
[Number theory](numbertheory.md).

<!-- cheatsheet-setup: exact on -->
| Syntax | Result | Notes |
|---|---|---|
| `gcd(84, 30)` | `6` | [Greatest common divisor](https://en.wikipedia.org/wiki/Greatest_common_divisor) of two or more numbers |
| `lcm(4, 6, 10)` | `60` | [Least common multiple](https://en.wikipedia.org/wiki/Least_common_multiple) of two or more |
| `isprime(2^61 - 1)` | `true` | A proof, not a probability: a number above 3.3·10²⁴ that passes the [test](https://en.wikipedia.org/wiki/Miller%E2%80%93Rabin_primality_test) stays as written, with a note |
| `factorint(360)` | `[[2, 3], [3, 2], [5, 1]]` | Rows `[prime, exponent]` |
| `totient(360)` | `96` | [Euler's totient](https://en.wikipedia.org/wiki/Euler%27s_totient_function) |
| `primepi(10^6)` | `78498` | The number of primes up to a bound, at most 10¹¹; `li(x)` approximates it |
| `modinv(3, 11)` | `4` | [Inverse modulo](https://en.wikipedia.org/wiki/Modular_multiplicative_inverse) 11; the remainder is `mod(a, m)` |
| `crt([[2, 3, 2]], [[3, 5, 7]])` | `23` | [Chinese remainder theorem](https://en.wikipedia.org/wiki/Chinese_remainder_theorem): the remainders, then the moduli |
| `cfrac(415/93)` | `[[4, 2, 6, 7]]` | [Continued fraction](https://en.wikipedia.org/wiki/Simple_continued_fraction); a decimal is read as the simplest fraction within its rounding |
| `farey(4)` | `[[0, 1/4, 1/3, 1/2, 2/3, 3/4, 1]]` | [Farey sequence](https://en.wikipedia.org/wiki/Farey_sequence) |
| `bernoulli(12)` | `-691/2730` | [Bernoulli numbers](https://en.wikipedia.org/wiki/Bernoulli_number), `bernoulli(1)` being `-1/2` |
| `stirling1(5, 2)` | `-50` | [First kind](https://en.wikipedia.org/wiki/Stirling_numbers_of_the_first_kind), signed |
| `stirling2(5, 2)` | `15` | [Second kind](https://en.wikipedia.org/wiki/Stirling_numbers_of_the_second_kind): 5 things in 2 groups |
| `bell(5)` | `52` | [Bell numbers](https://en.wikipedia.org/wiki/Bell_number): 5 things in any number of groups |
| `partitions(100)` | `190569292` | [Partition numbers](https://en.wikipedia.org/wiki/Partition_function_(number_theory)) |

### tabulate — a row of terms, or a matrix

| Syntax | Result | Notes |
|---|---|---|
| `tabulate(fib(k), k, 0, 8)` | `[[0.0, 1.0, 1.0, 2.0, 3.0, 5.0, 8.0, 13.0, 21.0]]` | Works for *any* expression, not just the sequences; `k` is a binder; at most 1000 terms |
| `tabulate(binom(4, k), k, 0, 4)` | `[[1.0, 4.0, 6.0, 4.0, 1.0]]` | A row of [Pascal's triangle](https://en.wikipedia.org/wiki/Pascal%27s_triangle) |
| `tabulate(k^2, k, 1, 5)` | `[[1.0, 4.0, 9.0, 16.0, 25.0]]` | |
| `at(tabulate(fib(k), k, 0, 10), 1, 11)` | `55.0` | The result is an ordinary 1×n matrix, so `at` (1-based), tuple assignment and `:save` all apply |
| `tabulate(10*r + c, r, c, 2, 3)` | `[[11.0, 12.0, 13.0], [21.0, 22.0, 23.0]]` | Two indices: the m×n matrix with `r` the row and `c` the column, both from 1; any name but a reserved one, so not `i`; at most 1000 cells |
| `tabulate(1/(r + c - 1), r, c, 2, 2)` | `[[1.0, 0.5], [0.5, 0.33333]]` | The [Hilbert matrix](https://en.wikipedia.org/wiki/Hilbert_matrix); exact under `exact on` |

### sum / product — the terms folded

| Syntax | Result | Notes |
|---|---|---|
| `sum(k, k, 1, 100)` | `5050.0` | A [summation](https://en.wikipedia.org/wiki/Summation); the same shape as `tabulate`, which yields the *terms* where these yield their total |
| `sum(k^2, k, 1, 4)` | `30.0` | |
| `product(k, k, 1, 5)` | `120.0` | |
| `sum(binom(4, k), k, 0, 4)` | `16.0` | A Pascal row, added up |
| `sum(k*x, k, 1, 3)` | `(((1.0 * x) + (2.0 * x)) + (3.0 * x))` | `x + 2x + 3x`: symbolic terms **expand** |
| `sum(k, k, 1, 0)` | `0.0` | The empty sum; `product` gives 1 |
| `sum(k, k, 1, n)` | `((0.5 * (n ^ 2.0)) + (0.5 * n))` | A free bound gives the closed form, here `n(n + 1)/2`, for a polynomial summand ([Faulhaber's formula](https://en.wikipedia.org/wiki/Faulhaber%27s_formula)) and for a [geometric](https://en.wikipedia.org/wiki/Geometric_series) one `c*r^k` with a numeric ratio other than 1; anything else stays symbolic |
| `limit(sum((k/n)^2/n, k, 1, n), n, inf)` | `0.33333` | A [Riemann sum](https://en.wikipedia.org/wiki/Riemann_sum)'s limit: the sum is closed over `k` first |
| `sum(k, k, 1, 2000)` | | Numeric bounds are capped at 1000 terms, like `tabulate`'s, so a mistyped bound declines with a note |

---

## Special functions

| Syntax | Result | Notes |
|---|---|---|
| `fact(5)` | `120.0` | [Factorial](https://en.wikipedia.org/wiki/Factorial), exact for integers up to `170!`; `171!` stays symbolic (in exact mode `n!` is exact up to 10 000) |
| `fact(0.5)` | `0.88623` | [Analytic continuation](https://en.wikipedia.org/wiki/Analytic_continuation), = `Gamma(1.5)` = `√pi/2` |
| `dfact(7)` | `105.0` | [Double factorial](https://en.wikipedia.org/wiki/Double_factorial) `7!! = 7*5*3*1`; sugar for `mfact(7, 2)` |
| `mfact(10, 3)` | `280.0` | Multifactorial, step 3: `10*7*4*1` |
| `Gamma(5)` | `24.0` | The [gamma function](https://en.wikipedia.org/wiki/Gamma_function), `Gamma(n) = (n-1)!`, by the Lanczos approximation; it also takes a complex argument. Capitalised so that lowercase `gamma` remains usable as an ordinary variable name. Poles (0, -1, -2, ...), overflow and complex arguments all stay symbolic rather than returning infinities |
| `Gamma(0.5)` | `1.77245` | = `√pi` |
| `lgamma(1e5)` | `1051287.70897` | `ln\|Gamma\|`, computed in log space — finite where `Gamma` overflows |
| `Beta(1, 4)` | `0.25` | The [beta function](https://en.wikipedia.org/wiki/Beta_function), `Gamma(a)Gamma(b)/Gamma(a+b)`; capitalised so that `beta` remains a variable name |
| `Γ(5)` | `24.0` | Greek alias, parsed to the same node; `toString` always emits the ASCII spelling, so `:save` scripts stay portable. **Terminal only**: the chords `ALT-\ g` or `ALT-G` type it (`help greek`) |
| `β(1, 4)` | `0.25` | Greek alias; **terminal only**, `ALT-\ b` types it. Capital Greek Beta is not accepted: it is a [homoglyph](https://en.wikipedia.org/wiki/Homoglyph) of Latin `B` |
| `Si(1)` | `0.94608` | Sine integral ([trigonometric integral](https://en.wikipedia.org/wiki/Trigonometric_integral)), the antiderivative of `sin(x)/x` |
| `Ci(1)` | `0.3374` | Cosine integral; stays as written at `x <= 0` |
| `Ei(1)` | `1.89512` | [Exponential integral](https://en.wikipedia.org/wiki/Exponential_integral); `Ei(0)` stays as written |
| `li(2)` | `1.04516` | [Logarithmic integral](https://en.wikipedia.org/wiki/Logarithmic_integral_function); `li(1)` stays as written |
| `fresnelS(1)` | `0.43826` | [Fresnel integrals](https://en.wikipedia.org/wiki/Fresnel_integral) `∫ sin(πt²/2)` |
| `fresnelC(1)` | `0.77989` | `∫ cos(πt²/2)` |

### Analytic tier

| Syntax | Result | Notes |
|---|---|---|
| `erf(1)` | `0.8427` | [Error function](https://en.wikipedia.org/wiki/Error_function) |
| `erfc(1)` | `0.1573` | Its complement, computed directly so the tail stays accurate |
| `digamma(1)` | `-0.57722` | [Digamma function](https://en.wikipedia.org/wiki/Digamma_function), the logarithmic derivative of `Gamma`; makes `Gamma`/`fact` differentiable. `digamma` itself has no derivative rule |
| `gammaP(1, 1)` | `0.63212` | Regularised [incomplete gamma](https://en.wikipedia.org/wiki/Incomplete_gamma_function), lower; `gammaQ(a, x)` the upper |
| `betaI(0.5, 2, 3)` | `0.6875` | Regularised [incomplete beta](https://en.wikipedia.org/wiki/Beta_function#Incomplete_beta_function) `betaI(x, a, b)` |

These are `Double`-based in every mode (15 digits at most, even under `exact on`).

---

## Probability & statistics

### Distributions — first-class values

| Syntax | Meaning |
|---|---|
| `normal(m, s)` / `uniform(a, b)` / `exponential(l)` | Continuous families: [normal](https://en.wikipedia.org/wiki/Normal_distribution) (mean, standard deviation), [uniform](https://en.wikipedia.org/wiki/Continuous_uniform_distribution), [exponential](https://en.wikipedia.org/wiki/Exponential_distribution) (rate) |
| `binomial(n, p)` / `poisson(l)` | Discrete families: [binomial](https://en.wikipedia.org/wiki/Binomial_distribution), [Poisson](https://en.wikipedia.org/wiki/Poisson_distribution) |
| `geometric(p)` | [Geometric](https://en.wikipedia.org/wiki/Geometric_distribution): trials up to and including the first success, support 1, 2, ... |
| `hypergeometric(N, K, n)` | [Hypergeometric](https://en.wikipedia.org/wiki/Hypergeometric_distribution): successes in `n` draws without replacement from `N` items, `K` of them successes; support at most 1 000 000 values |
| `studentt(nu)` / `chisq(k)` / `fdist(d1, d2)` | [Student-t](https://en.wikipedia.org/wiki/Student%27s_t-distribution), [chi-squared](https://en.wikipedia.org/wiki/Chi-squared_distribution) and Fisher's [F](https://en.wikipedia.org/wiki/F-distribution) |
| `betadist(a, b)` / `gammadist(k, rate)` | [Beta](https://en.wikipedia.org/wiki/Beta_distribution) and [Gamma](https://en.wikipedia.org/wiki/Gamma_distribution); `gammadist` is **shape-rate**, not shape-scale (its mean is `k/rate`) |
| `pdf(d, x)` / `cdf(d, x)` | [Density](https://en.wikipedia.org/wiki/Probability_density_function) / mass and [cumulative distribution](https://en.wikipedia.org/wiki/Cumulative_distribution_function) |
| `prob(d, lo, hi)` / `quantile(d, p)` | Interval probability (a discrete family includes `lo`) and the [inverse cdf](https://en.wikipedia.org/wiki/Quantile_function) |
| `prob(X < 2)` | Predicate form, with `X` bound to a distribution and written bare on one side; `and` intersects, `or` is not supported, `2*X < 6` stays as written |
| `expect(d)` / `variance(d)` | A distribution's own moments ([expected value](https://en.wikipedia.org/wiki/Expected_value), [variance](https://en.wikipedia.org/wiki/Variance)) |
| `expect(e, X)` / `variance(e, X)` | Moments of an expression, by linearity: `expect(2*X + 3, X)` → `2*E[X] + 3`; another random variable `Y` contributes its mean, so `expect(X + Y, X)` → `E[X] + E[Y]`; `variance(X + Y, X)`, `E[X^2]`, `E[sin X]` and `E[X*Y]` stay symbolic |

Invalid parameters (`normal(0, -1)`) leave the call as written.

| Syntax | Result | Notes |
|---|---|---|
| `cdf(normal(0, 1), 1.96)` | `0.975` | |
| `quantile(normal(0, 1), 0.975)` | `1.95996` | |
| `prob(normal(0, 1), -1, 1)` | `0.68269` | |
| `pdf(poisson(2), 1)` | `0.27067` | |
| `expect(binomial(10, 0.3))` | `3.0` | |
| `expect(geometric(0.25))` | `4.0` | |

Under `exact on` a distribution with exact parameters stays exact.  The binomial, geometric, hypergeometric and
uniform answer `pdf`, `cdf`, `prob` (both forms), `quantile` and their moments as fractions.  The poisson and the
exponential answer their closed forms, with `exp` read at the working precision, and their moments exactly.  The
other families answer in decimals as above:

<!-- cheatsheet-setup: exact on -->
| Syntax | Result | Notes |
|---|---|---|
| `binomial(10, 1/2)` | `binomial(10, 1/2)` | Was `binomial(10.0, 0.5)` before 3.9.2 |
| `pdf(binomial(10, 1/2), 3)` | `15/128` | `binom(10, 3)·(1/2)^10` |
| `prob(binomial(10, 1/2), 2, 4)` | `375/1024` | |
| `quantile(binomial(10, 1/2), 1/2)` | `5` | |
| `variance(hypergeometric(20, 7, 5))` | `273/304` | |
| `pdf(geometric(1/4), 3)` | `9/64` | |
| `expect(uniform(0, 3))` | `3/2` | |
| `expect(exponential(1/3))` | `3` | |
| `stddev(exponential(2))` | `1/2` | The exact root of the variance `1/4` |

### Bayesian inference

| Syntax | Result | Notes |
|---|---|---|
| `bayes(prior, likelihood)` | the normalised posterior | [Bayes' theorem](https://en.wikipedia.org/wiki/Bayes%27_theorem) over a finite set of hypotheses: two rows (or columns) in, the posterior out in the same shape; exact on exact input |
| `bayes([[0.5, 0.5]], [[0.2, 0.6]])` | `[[0.25, 0.75]]` | A zero total evidence, a negative entry or a shape mismatch leaves it as written |
| `posterior(prior, lik, data)` | an ordinary distribution | [Conjugate](https://en.wikipedia.org/wiki/Conjugate_prior) update; the likelihood is the family with its unknown parameter left **free**, and `pdf`/`cdf`/`quantile`/`expect` apply to the result. Anything outside the three pairs below stays symbolic |
| `posterior(betadist(2, 2), binomial(10, p), 7)` | `betadist(9.0, 5.0)` | `betadist(a + k, b + n - k)` |
| `posterior(gammadist(3, 1), poisson(l), [[2, 4]])` | `gammadist(9.0, 3.0)` | `gammadist(k + Σx, rate + n)` |
| `posterior(normal(0, 1), normal(m, 2), [[1, 3]])` | `normal(0.66667, 0.8165)` | `s` **known**; precisions add, the mean is precision-weighted |

### Seeded sampling and PRBS

| Syntax | Meaning |
|---|---|
| `draw(d, n, seed)` | `n` draws from a distribution, an `n x 1` column, by [inverting its cdf](https://en.wikipedia.org/wiki/Inverse_transform_sampling); `1 <= n <= 100000`; same seed, same numbers on JVM and browser (continuous: to rounding) |
| `draw(d, n, seed, offset)` | The same stream from its offset-th draw on: `draw(d, 3, s, 5)` = draws 6..8 of `draw(d, 8, s)` |
| `prbs(order, n, seed)` | [Maximal-length](https://en.wikipedia.org/wiki/Maximum_length_sequence) binary sequence of +1/-1, an `n x 1` column; order 2..20, period `2^order - 1` with one more +1 than -1; the seed picks the phase; `n <= 1000000` |

### Descriptive statistics and inference

| Syntax | Meaning |
|---|---|
| `mean(x)` / `variance(x)` / `stddev(x)` | Sample (every entry of a matrix, row-major) or distribution; sample variance is the unbiased `n-1` form ([Bessel's correction](https://en.wikipedia.org/wiki/Bessel%27s_correction)), computed in two passes; exact on an exact sample |
| `pvariance(x)` / `pstddev(x)` | Population forms, dividing by `n` ([standard deviation](https://en.wikipedia.org/wiki/Standard_deviation)) |
| `covariance(x, y)` / `correlation(x, y)` | Two-sample statistics: [covariance](https://en.wikipedia.org/wiki/Covariance) (`n-1`) and [Pearson's correlation](https://en.wikipedia.org/wiki/Pearson_correlation_coefficient) |
| `regress(X, y)` | [Least squares](https://en.wikipedia.org/wiki/Least_squares) by [QR](https://en.wikipedia.org/wiki/QR_decomposition), never the normal equations; no intercept column added (supply a column of ones); a rank-deficient design is declined |
| `regress(X, y, lambda)` | [Ridge](https://en.wikipedia.org/wiki/Ridge_regression): `min \|X b - y\|^2 + lambda \|b\|^2`, `lambda >= 0`; by QR on `[X; √lambda I]`, never `X'X` |
| `wregress(X, y, w)` | [Weighted](https://en.wikipedia.org/wiki/Weighted_least_squares): `min sum w_i (x_i b - y_i)^2`, each `w_i >= 0`; a zero weight drops its row |
| `rls(theta, P, phi, y, lambda)` | One [recursive-least-squares](https://en.wikipedia.org/wiki/Recursive_least_squares_filter) update → `[[theta', P']]`; `theta` n x m, `P` n x n, `phi` n x 1, `y` m x 1 (or a number), `lambda` in (0, 1]; use `theta, P := rls(theta, P, ...)` |
| `median(x)` | The [median](https://en.wikipedia.org/wiki/Median), the middle order statistic; for a distribution, its 0.5 quantile |
| `quantile(x, p)` | Sample [quantile](https://en.wikipedia.org/wiki/Quantile), Hyndman-Fan type 7 (R, numpy); a distribution's quantile as before |
| `quantile(x, p, 6)` | Type 6, the `(n+1)p` percentile of most textbooks |
| `sort(x)` | Ascending; a row stays a row, a column a column |
| `bincounts(x, lo, hi, k)` | Counts in `k` equal bins over `[lo, hi]`, a `k x 1` column; half-open bins, the last one closed |
| `ttest(sample, mu)` | Two-sided one-sample [t-test](https://en.wikipedia.org/wiki/Student%27s_t-test) [p-value](https://en.wikipedia.org/wiki/P-value) |
| `ttest(x, y)` | Two-sample: [Welch's test](https://en.wikipedia.org/wiki/Welch%27s_t-test) (unequal variances) |
| `ttest(x, y, pooled)` | Two-sample with a pooled variance, `n1 + n2 - 2` dof |
| `ttest(..., less)` / `ttest(..., greater)` | One-sided alternatives (slot words) |
| `proptest(x, n, p0)` | One-proportion [z-test](https://en.wikipedia.org/wiki/Z-test) p-value |
| `proptest(x1, n1, x2, n2)` | Two-proportion z-test, pooled proportion; `less` / `greater` as for `ttest` |
| `confint(sample, level)` | [Confidence interval](https://en.wikipedia.org/wiki/Confidence_interval) for the mean, as `[[lo, hi]]` |
| `chisqtest(obs, exp)` | [Pearson](https://en.wikipedia.org/wiki/Pearson%27s_chi-squared_test) goodness-of-fit p-value |
| `chisqtest(table)` | Test of independence (or homogeneity) on an r x c table of counts, `(r-1)(c-1)` dof |
| `vartest(x, y)` | [F-test of two variances](https://en.wikipedia.org/wiki/F-test_of_equality_of_variances); `less` / `greater` allowed |
| `anova(g1, g2, ...)` | [One-way ANOVA](https://en.wikipedia.org/wiki/One-way_analysis_of_variance) p-value over two or more samples (one group is a parse error) |

Every tail is read directly, never as `1 - cdf`, so a tiny p-value is not rounded to `0`.

| Syntax | Result | Notes |
|---|---|---|
| `mean([[1, 2, 3, 4]])` | `2.5` | |
| `variance([[1, 2, 3, 4]])` | `1.66667` | Divides by `n - 1` |
| `pstddev([[2, 4, 4, 4, 5, 5, 7, 9]])` | `2.0` | Divides by `n`; `stddev` gives `2.13809` |
| `median([[3, 1, 2]])` | `2.0` | |
| `quantile([[1, 2, 3, 4]], 0.5)` | `2.5` | |
| `sort([[3, 1, 2]])` | `[[1.0, 2.0, 3.0]]` | |
| `bincounts([[1, 2, 2, 3]], 0, 4, 2)` | `[[1.0], [3.0]]` | Bins `[0, 2)` and `[2, 4]` |
| `regress([[1, 1], [1, 2], [1, 3]], [[1], [2], [3]])` | `[[2.8866E-15], [1.0]]` | Intercept `0` up to rounding, which a non-zero value shows rather than printing `0.0`; slope `1` |
| `mean(normal(2, 3))` | `2.0` | A distribution's moment |
| `variance(uniform(0, 12))` | `12.0` | |

---
## Optimization

An answer that cannot be proved complete is not given: the call stays as written.

| Syntax | Meaning |
|---|---|
| `stationary(f, x, y)` | Every [stationary point](https://en.wikipedia.org/wiki/Stationary_point) (`grad f = 0`), one row per point; `false` when provably none; it does not bind; the REPL classifies each as local minimum / local maximum / saddle / degenerate; a coupled polynomial gradient goes through an exact lexicographic [Gröbner basis](https://en.wikipedia.org/wiki/Gr%C3%B6bner_basis) (capped; past it, declined); a continuum or a transcendental gradient declines |
| `convex(f, x, y)` | `true` ([convex](https://en.wikipedia.org/wiki/Convex_function), proved from every **principal** minor of the Hessian and `f` defined everywhere), `false` (with a witness), else symbolic; at most 6 variables |
| `lagrange(f, [[g1], [g2]], x, y)` | Stationary points of `f` on `g1 = 0`, `g2 = 0` ([Lagrange multipliers](https://en.wikipedia.org/wiki/Lagrange_multiplier), dropped from the answer); a cell may be an equation, one constraint needs no matrix |
| `kkt(f, g, h, x, y)` | States the [KKT conditions](https://en.wikipedia.org/wiki/Karush%E2%80%93Kuhn%E2%80%93Tucker_conditions) of: minimise `f`, `g <= 0`, `h = 0` (multipliers `mu0..`, `lambda0..`); `0` = absent group; a strict inequality is refused. Solving them is `kktPoints` (**Library API**, at most 10 inequalities) |
| `minimize(f, [[x], [y]], x0, m)` | Numeric minimiser as a column; `m` is `gd` ([gradient descent](https://en.wikipedia.org/wiki/Gradient_descent)), `newton` ([Newton's method](https://en.wikipedia.org/wiki/Newton%27s_method_in_optimization)), `bfgs` ([BFGS](https://en.wikipedia.org/wiki/Broyden%E2%80%93Fletcher%E2%80%93Goldfarb%E2%80%93Shanno_algorithm)) or `pbfgs` (projected BFGS with an active set), always named and not reserved; at most 100 variables and 2000 iterations; a maximum or a saddle is refused. A point is returned only if it passes a stationarity test independent of the units, at the precision's tolerance; else the REPL says why |
| `minimize(f, [[x], [y]], x0, lb, ub, m)` | With bounds (`inf` for none): `pbfgs` or `gd` |
| `qp(H, f, A, b, lb, ub)` | [Quadratic programming](https://en.wikipedia.org/wiki/Quadratic_programming): `min 1/2 z'Hz + f'z` s.t. `A z <= b`, `lb <= z <= ub`; `H` positive semidefinite (definite: Goldfarb-Idnani; singular: primal active set, `H = 0` is an LP, and an unbounded direction is reported); `0` and `0` = no `A`, `b`; caps 500 variables, 2000 rows; singular `H`: the same, starting from the smallest feasible point, and `lp`'s caps (40 variables, 80 rows, 2048-bit coefficients) only where an exact LP must prove it infeasible; `-inf` / `inf` = no bound; a number applies to every `z` |
| `qp(H, f, A, b, Aeq, beq, lb, ub)` | The same with `Aeq z = beq`; the REPL names the active constraints, or says why it declined (not convex, infeasible, ...). On exact data with `H` positive definite the answer is exact: the active set's KKT system solved and certified over the rationals |
| `lsqfit(f, t, T, Y, [[a], [b]], p0)` | [Nonlinear least squares](https://en.wikipedia.org/wiki/Non-linear_least_squares) by scaled [Levenberg–Marquardt](https://en.wikipedia.org/wiki/Levenberg%E2%80%93Marquardt_algorithm): fit `f(t; a, b)` to data columns `T`, `Y` |
| `lsqfit(r, [[a], [b]], p0)` | Least squares over a residual column `r` (m x 1); over data: `transpose(tabulate(at(Y,k,1) - ..., k, 1, m))` |
| `lsqfit(..., lb, ub)` / `lsqfit(..., cov)` | Bounds (`inf` for none, a number applies to all); `cov` answers `[[p, C]]`, `C = false` when `m = n` or a bound is active; `cov` is not reserved. Answered only if certified (scale-free cosine test); declined if not identifiable; caps `m*n^2 <= 400000`, 100 iterations |
| `lp(f, A, b, lb, ub)` / `lp(f, A, b, Aeq, beq, lb, ub)` | [Linear programming](https://en.wikipedia.org/wiki/Linear_programming): `min f'x` s.t. `A x <= b`, `lb <= x <= ub`, **exact** ([simplex](https://en.wikipedia.org/wiki/Simplex_algorithm) over the rationals, [Bland's rule](https://en.wikipedia.org/wiki/Bland%27s_rule)); the REPL notes the optimal value and the active rows; infeasible and unbounded are proved; `0` = absent group; caps 40 variables, 80 constraints, 2048-bit coefficients |
| `nlp(f, [[x], [y]], x0, g, h, m)` | Nonlinear programming: `min f` s.t. `g <= 0`, `h = 0`, by `m` = `sqp` ([sequential quadratic programming](https://en.wikipedia.org/wiki/Sequential_quadratic_programming)) or `auglag` ([augmented Lagrangian](https://en.wikipedia.org/wiki/Augmented_Lagrangian_method)), always named (slot words); at most 100 variables, 200 SQP iterations or 50 rounds; `g`, `h` a column, one cell, or `0` = none; a cell may be a relation (`<=`, `>=`, `=`), never strict |
| `nlp(f, [[x], [y]], x0, g, h, lb, ub, m)` | With bounds (`-inf` / `inf` for none). A **local** KKT point, certified (scale-free KKT residual); the REPL names the binding inequalities and their multipliers, or says why it declined |
| `nsolve(F, [[x], [y]], x0)` / `nsolve(F, [[x], [y]], x0, lb, ub)` | A root of the square nonlinear system `F = 0` from `x0`, `F` a column of expressions (each meaning `F_i = 0`) or equations `l = r`, by [Powell's dogleg](https://en.wikipedia.org/wiki/Powell%27s_dog_leg_method) trust region; bounds `-inf` / `inf` for none, a number applies to all. Answered as a column only when every equation vanishes against the size of its own terms at the precision and the Jacobian is nonsingular there; the REPL notes the iterations and the residual, or says why it declined (a residual minimum that is not a root, a singular Jacobian, the cap of 200 steps) |

| Syntax | Result | Notes |
|---|---|---|
| `convex(x^2 + y^2, x, y)` | `true` | |
| `minimize((x - 3)^2 + (y + 1)^2, [[x], [y]], [[0], [0]], bfgs)` | `[[3.0], [-1.0]]` | |
| `stationary(x^2 + y^2 - 2*x, x, y)` | | `[[x = 1.0, y = 0.0]]`, with the note that it is a local minimum |
| `lp([[-1], [-1]], [[1, 2], [3, 1]], [[4], [6]], 0, inf)` | | `[[1.6], [1.2]]`, with the note `optimal value -2.8; active: rows 1 and 2 of A` |

**Library API** only: `minimizeDerivativeFree(f, x0, lo, hi[, integer], method, env)` minimises a
numeric callback by pattern search or Nelder–Mead and returns an `UncertifiedMinimum` (the type says
it is not certified); `nsolve(f, jacobian, scale, x0, lo, hi, env)` is the callback form of `nsolve`;
`bayesianMinimize(f, lo, hi, evaluations, initial, acquisition, seed, env)` is Bayesian optimisation
over a box (a `BayesianMinimum`, uncertified; a ten-argument form adds integer variables and a noisy
objective), and `statistics.gpFit` / `optimize.gpFitHyper` the Gaussian-process regression behind it;
`anfis(inputs, output, antecedents, xs, ys, settings, env)` learns a first-order Sugeno fuzzy controller from
samples by ANFIS's hybrid rule (an `AnfisFit`, uncertified).

---
## Calculus

### Differentiation

The symbolic [derivative](https://en.wikipedia.org/wiki/Derivative); several variables give [partial derivatives](https://en.wikipedia.org/wiki/Partial_derivative).

| Syntax | Result |
|---|---|
| `derive(sin(x), x)` | `cos(x)` |
| `derive(x^3, x)` | `(3.0 * (x ^ 2.0))` |
| `derive(x*exp(x), x)` | `(exp(x) + (x * exp(x)))` |
| `derive(derive(f, x), y)` | Mixed partial ∂²f/∂x∂y; at the prompt `derive` takes one variable (the varargs `derive(e, x, y)` is library API) |
| `derive(derive(f, x), x)` | Second derivative d²f/dx² |
| `derive(maclaurin(sin(x), x, 5), x)` | A series node is differentiated as the polynomial it computes |

A function with no derivative rule (`digamma`) leaves `derive(…)` as written.  In exact mode the
constants a derivative invents are exact (`derive(x^2 + 1/3, x)` is `(2 * x)`).

### Indefinite integration

An [antiderivative](https://en.wikipedia.org/wiki/Antiderivative), with no constant of integration; an integrand no tier closes is left as
`integral(…)`.  The tiers: a rule table, [integration by parts](https://en.wikipedia.org/wiki/Integration_by_parts),
[substitution](https://en.wikipedia.org/wiki/Integration_by_substitution), [partial fractions](https://en.wikipedia.org/wiki/Partial_fraction_decomposition),
[trigonometric substitution](https://en.wikipedia.org/wiki/Trigonometric_substitution) and the
[Weierstrass substitution](https://en.wikipedia.org/wiki/Tangent_half-angle_substitution).

| Syntax | Result | Notes |
|---|---|---|
| `integral(x^2, x)` | `((x ^ 3.0) / 3.0)` | x³/3 |
| `integral(exp(x), x)` | `exp(x)` | eˣ |
| `integral(sin(x), x)` | `(-1.0 * cos(x))` | −cos x |
| `integral(1/x, x)` | `ln(x)` | |
| `integral(step(x), x)` | `(x * step(x))` | x·step(x) |
| `integral(tan(x), x)` | `(-1.0 * ln(cos(x)))` | −ln(cos x), from the data-driven table |
| `integral(k^x, x)` | `((k ^ x) / ln(k))` | Symbolic base free of `x` |
| `integral(1/(a^2 + x^2), x)` | `(atan((x / a)) / a)` | Symbolic parameter `a` |
| `integral(x * exp(x^2), x)` | `(exp((x ^ 2.0)) / 2.0)` | Non-linear u-substitution (u = x²) |
| `integral(sin(x)^3 * cos(x), x)` | `((sin(x) ^ 4.0) / 4.0)` | u = sin(x) |
| `integral(tan(x)^3, x)` | `(((tan(x) ^ 2.0) / 2.0) + ln(cos(x)))` | tan/sec/csc/cot power reduction |
| `integral(1/((x-1)^2*(x-2)), x)` | | Full partial fractions, repeated root |
| `integral(1/((x^2+1)*(x-1)), x)` | | Partial fractions, complex pair |
| `integral(1/(4 - x^2)^0.5, x)` | `asin((x / 2.0))` | Trigonometric substitution |
| `integral((4 - x^2)^1.5, x)` | | Any half-integer power of the radicand |
| `integral(1/(x^2 + 1)^0.5, x)` | `asinh(x)` | Hyperbolic substitution |
| `integral(1/(2 + cos(x)), x)` | | Weierstrass `t = tan(x/2)` |
| `integral(sin(x)/x, x)` | `Si(x)` | Special integral functions |
| `integral(exp(-x^2), x)` | `(0.88623 * erf(x))` | `√pi/2 · erf(x)` |
| `integral(1/ln(x), x)` | `li(x)` | |
| `integral(asin(x), x)` | `((x * asin(x)) + ((1.0 + (-1.0 * (x ^ 2.0))) ^ 0.5))` | x·asin x + √(1 − x²), from the data-driven table |
| `integral(sin(2*x)*cos(5*x), x)` | | Product-to-sum |
| `integral(1/(a^2 - x^2), x)` | `(atanh((x / a)) / a)` | Symbolic parameter `a` |
| `integral(1/(x^2 + a^2)^0.5, x)` | `asinh((x / a))` | |
| `integral(x^a, x)` | `((x ^ (a + 1.0)) / (a + 1.0))` | Symbolic exponent |
| `integral(exp(a*x)*sin(b*x), x)` | | General cyclic pair |

### Vector calculus

[Vector calculus](https://en.wikipedia.org/wiki/Vector_calculus): a vector field is an n×1 matrix; the coordinate tuple is explicit and **ordered**.

| Syntax | Result | Notes |
|---|---|---|
| `grad(x^2*y, x, y)` | `[[((2.0 * x) * y)], [(x ^ 2.0)]]` | [Gradient](https://en.wikipedia.org/wiki/Gradient) (n x 1), `[[2xy], [x²]]`; a vector field given to `grad` stays symbolic |
| `div([[x^2], [y^3]], x, y)` | `((2.0 * x) + (3.0 * (y ^ 2.0)))` | [Divergence](https://en.wikipedia.org/wiki/Divergence) (scalar), 2x + 3y² |
| `curl([[-y], [x], [0]], x, y, z)` | `[[0.0], [0.0], [2.0]]` | [Curl](https://en.wikipedia.org/wiki/Curl_(mathematics)) (3-D only); outside three dimensions it stays symbolic |
| `laplacian(x^3*y, x, y)` | `((6.0 * x) * y)` | [Laplacian](https://en.wikipedia.org/wiki/Laplace_operator), = `div(grad(f))`; a vector field stays symbolic |
| `jacobian([[x*y], [y^2]], x, y)` | `[[y, x], [0.0, (2.0 * y)]]` | [Jacobian](https://en.wikipedia.org/wiki/Jacobian_matrix_and_determinant), m x n; stays symbolic in a curvilinear system |
| `hessian(x^2*y^3, x, y)` | | [Hessian](https://en.wikipedia.org/wiki/Hessian_matrix), n x n, symmetric; a vector field, or a curvilinear system, stays symbolic |
| `laplacian(1/r, r, t, p, spherical)` | `0.0` | the Newtonian potential is [harmonic](https://en.wikipedia.org/wiki/Harmonic_function) |
| `div([[1/r], [0], [0]], r, t, z, cylindrical)` | `0.0` | the 2-D point source is source-free |
| `grad(r^2*z, r, t, z, cylindrical)` | `[[((2.0 * r) * z)], [0.0], [(r ^ 2.0)]]` | `[[∂f/∂r], [(1/r)∂f/∂t], [∂f/∂z]]` |

A component/coordinate count mismatch or a repeated coordinate also stays symbolic rather than
being guessed. An optional trailing keyword selects the coordinate system:

| Keyword | Coordinates, in order | Notes |
|---|---|---|
| `cartesian` | as given | The default |
| `cylindrical` | `(r, θ, z)` | [Cylindrical coordinates](https://en.wikipedia.org/wiki/Cylindrical_coordinate_system), three-dimensional |
| `spherical` | `(r, θ, φ)`, **θ the polar angle** | [Spherical coordinates](https://en.wikipedia.org/wiki/Spherical_coordinate_system), the physics convention: pass the polar angle second |
| `sphericalmaths` | `(r, θ, φ)`, **θ azimuthal, φ polar** | The mathematics convention: pass the polar angle third |

The curvilinear systems are three-dimensional, and the coordinates are identified by
**position, not by name** — call them whatever you like, but pass them in that order; the two
spherical keywords therefore differ in argument *order*, not in naming.

### Definite integration

The limits are ordinary **expressions**, so arithmetic, constants and other variables are all
legal there.  The [integral](https://en.wikipedia.org/wiki/Integral) is `F(b) - F(a)` when an antiderivative closes and is smooth on the
interval (exact on exact input: in exact mode `integral(x^2, x, 0, 1)` is `1/3`); otherwise
[adaptive Simpson](https://en.wikipedia.org/wiki/Adaptive_Simpson%27s_method) on two incommensurate grids, certified to `10^-(precision + 5)` of `∫|f|`
and held to 200 000 evaluations; a pole inside the interval or an integrand that never settles
leaves the call as written.  An infinite bound is an [improper integral](https://en.wikipedia.org/wiki/Improper_integral), read as a limit.

| Syntax | Result | Notes |
|---|---|---|
| `integral(sin(x), x, 0, pi)` | `2.0` | By the antiderivative |
| `integral(sin(x), x, 0, 2*pi)` | `0.0` | Over a full period |
| `integral(sin(x), x, -100*pi, 100*pi)` | `0.0` | An expression bound is not a special case |
| `integral(integral(1, y, 0, 2*x), x, 0, 1)` | `1.0` | Iterated ([multiple integral](https://en.wikipedia.org/wiki/Multiple_integral)), inner limit in the outer variable |
| `integral(exp(-x), x, 0, inf)` | `1.0` | Improper |
| `integral(exp(-x^2), x, -inf, inf)` | `1.77245` | `√pi` |
| `integral(exp(-x^2/2), x, -inf, inf)` | `2.50663` | `√(2·pi)`: `exp` of any quadratic with a negative `x²` coefficient, by completing the square into `erf` |
| `integral(exp(-x^2/2)/√(2*pi), x, -inf, 1)` | `0.84134` | A half-line: the standard normal cdf at 1. A coefficient that is not negative, or not a number, declines with a note |
| `integral(1/x^2, x, 0, 1)` | `inf` | Divergent: the infinity is the answer |
| `integral(1/x, x, -1, 1)` | `integral((1.0 / x), x, -1.0, 1.0)` | A pole inside: declined |

### Limits

| Syntax | Result | Notes |
|---|---|---|
| `limit(sin(x)/x, x, 0)` | `1.0` | [Limit](https://en.wikipedia.org/wiki/Limit_of_a_function); `0/0` by Taylor series or [L'Hôpital's rule](https://en.wikipedia.org/wiki/L%27H%C3%B4pital%27s_rule) (at most 5 steps) |
| `limit(1/x, x, 0, +)` | `inf` | From the right ([one-sided limit](https://en.wikipedia.org/wiki/One-sided_limit)) |
| `limit(1/x, x, 0, -)` | `-inf` | From the left |
| `limit(atan(x), x, inf)` | `1.5708` | π/2 |
| `limit((2*x^2 + 1)/(x^2 + 3), x, inf)` | `2.0` | Degree comparison of a rational function |
| `limit((1 + 1/x)^x, x, inf)` | `2.71828` | `e`: the limit algebra reads it as `exp(x·ln(1 + 1/x))`, with `ln(1 + u) ~ u` |
| `limit(n/2^n, n, inf)` | `0.0` | Growth classes at infinity: an exponential beats a power |
| `limit(ln(t), t, 0, +)` | `-inf` | An infinite one-sided limit |
| `limit(x^(1/3), x, -8)` | `(1.0 + 1.73205i)` | The principal complex value, where the real tiers decline |
| `limit(x/(x - a), x, 2)` | | `2/(2 - a)`, with a note recording the assumption `2 - a != 0` |
| `limit(sin(x)/1e7, x, inf)` | `limit((sin(x) / 1.0E7), x, inf)` | No limit exists: declined, not answered `0` |

### Sampling

| Command | Notes |
|---|---|
| `samples sin(x) x -pi pi` | |
| `samples f x 0 10 500` | 500 points for defined function `f` |

---

## Series expansions

| Syntax | Result / notes |
|---|---|
| `maclaurin(exp(x), x, 4)` | `1 + x + x^2/2 + x^3/6 + x^4/24` (the [Taylor series](https://en.wikipedia.org/wiki/Taylor_series) about 0, printed with its coefficients at the precision). `maclaurin(e, v, n)` is sugar for `taylor(e, v, 0, n)` |
| `maclaurin(sin(x), x, 7)` | Odd powers only |
| `maclaurin(cos(x), x, 6)` | Even powers only |
| `maclaurin(1/(1-x), x, 5)` | The geometric series |
| `taylor(exp(x), x, 1, 4)` | Expanded about `x = 1`. The expansion variable stays free in the result, so binding it evaluates the polynomial. Order is capped at 20 |
| `taylor(x^2, x, a, 2)` | Symbolic centre: a polynomial in `(x - a)` |
| `taylor(sin(x)/x, x, 0, 4)` | `1 - x^2/6 + x^4/120`: a `0/0` at the centre cancels first; a pole at the centre declines (use `laurent`) |
| `taylor(tan(x), x, 0, 20)` | Quick: coefficients come from power-series arithmetic, and an exact input keeps exact coefficients |
| `taylor(erf(sin(x)), x, 0, 20)` | Declines with a note naming the order rather than running for minutes: a function with no recurrence (`erf`, the special functions) is differentiated instead, each derivative held to 50 000 nodes. An expression whose derivative stays symbolic (`digamma`) returns unevaluated rather than a bogus series. `taylor`, `laurent` and `pade` all say why they declined |
| `fourierSeries(x, x, 2*pi, 4)` | [Fourier series](https://en.wikipedia.org/wiki/Fourier_series) of the sawtooth: `2sin(x) - sin(2x) + (2/3)sin(3x) - ...`. Expands over one period centred on 0, coefficients computed numerically by Simpson — so the period must be a concrete positive number. A different operation from `fourier(e, t, w)`, the Fourier *transform* |
| `fourierSeries(x^2, x, 2*pi, 4)` | Even function: cosine terms only, `a0/2 = pi^2/3`. Coefficients are not chopped: a term that vanishes analytically returns at the integrator noise floor |
| `fourierSeries(sin(pi*x), x, 2, 3)` | Period 2, so omega = pi; order at most 20 |
| `pade(exp(x), x, 1, 1)` | `(2 + x)/(2 - x)`, the rational `[m/n]` [Padé approximant](https://en.wikipedia.org/wiki/Pad%C3%A9_approximant) about 0; `m + n` at most 20 |
| `pade(exp(x), x, 2, 2)` | Beats `maclaurin(exp(x), x, 4)` away from 0 |
| `pade(1/(1+x), x, 0, 1)` | A rational function reproduces itself exactly |
| `laurent(1/(x*(x-1)), x, 0, 3)` | [Laurent series](https://en.wikipedia.org/wiki/Laurent_series) about a pole, `laurent(e, v, a, n)` up to `(v - a)^n` |
| `laurent(sin(x)/x^2, x, 0, 1, 3)` | `laurent(e, v, a, m, n)`: the principal-part length `m` is optional (detected via `singularities`); an essential singularity is refused |

---
## Equations & solving

### Equation relations

| Syntax | Meaning |
|---|---|
| `2*x + 1 = 5` | Symbolic [equation](https://en.wikipedia.org/wiki/Equation) (evaluates to `true`/`false` when `x` is bound) |
| `x^2 + 1 == x^2 + 1` | Equality check (not solvable via `solve`). Two numbers are equal within `0.5·10^-precision`; two **exact** values when they agree to the working precision, `\|a − b\| <= 10^-wp·max(\|a\|, \|b\|, 1)`, so `(2^(1/2))^2 == 2` is `true` while `1/3 == 0.33333` stays `false`. When the tolerance, not exact equality, decided, the REPL notes: *the two sides agree to the working precision (N digits), not exactly* |
| `x^2 + 2*x == x*(x + 2)` | Two symbolic sides: `true` when their difference simplifies to zero (as written or expanded), otherwise unevaluated, never `false`. Scalar algebra only: `A*B == B*A` over matrices and `1/0 == 2/0` stay unevaluated |

### solve — single equation

| Syntax | Result | Notes |
|---|---|---|
| `solve(2*x + 1 = 5, x)` | `x := 2.0` | Linear.  `solve` **binds** its answer: `unset x` before solving for `x` again |
| `solve(x^2 = 4, x)` | binds `x_1 := -2.0` and `x_2 := 2.0` | [Quadratic](https://en.wikipedia.org/wiki/Quadratic_formula), by the cancellation-free form of the formula; in exact mode irrational roots are exact surds (`x^2 = 13` gives `±√13`) |
| `solve(x^3 = 8, x)` | `x := 2.0` | Only the real roots |
| `solve(exp(-t/1000) = 1/2, t)` | `t := 693.14718` | An invertible function of the unknown (`exp`, `ln`, `log`, `b^w`) is inverted |
| `solve(sin(x) = 0, x)` | binds `x_1 := -12.56637` … `x_8 := 9.42478` | Numeric fallback: a sign-change scan of `[-100, 100]` and [bisection](https://en.wikipedia.org/wiki/Bisection_method), keeping the 8 roots nearest 0; a note names the period (`6.28319`) |

### solve — inequalities

The answer to an [inequality](https://en.wikipedia.org/wiki/Inequality_(mathematics)) is written in the language itself — a comparison, or a union/intersection of
comparisons via `or`/`and`, or `true`/`false`.  An inequality does not bind.

| Syntax | Result | Notes |
|---|---|---|
| `solve(x^2 - 4 > 0, x)` | `((x < -2.0) or (x > 2.0))` | |
| `solve(2*x + 1 <= 5, x)` | `(x <= 2.0)` | |
| `solve(2*x > 2 and x < 5, x)` | `((x > 1.0) and (x < 5.0))` | |
| `solve(abs(x - 1) < 2, x)` | `((x > -1.0) and (x < 3.0))` | An absolute value against a bound |
| `solve(x^3 - x > 0, x)` | `(((x > -1.0) and (x < 0.0)) or (x > 1.0))` | A polynomial of any degree with numeric coefficients, by a sign chart over its factors |
| `solve((x - 1)^2/(x - 2) >= 0, x)` | `(x = 1.0 or (x > 2.0))` | A rational function: an isolated zero is a point of the answer |
| `solve(a*x > b, x)` | stays symbolic | The sign of `a` is unknown, and dividing by a negative coefficient would flip the relation |

### Comparisons

| Syntax | Meaning |
|---|---|
| `x < 2` | Also `>` `<=` `>=` `!=`; reduce to true/false when bound. Not associative: `0 < x < 1` is a parse error (write `0 < x and x < 1`); complex values and matrices have no order, so their comparison stays as written |
| `x > 0 and x < 10` | Compose with `and`/`or`/`not`/`implies` |

### solve — matrix equation

| Syntax | Result | Notes |
|---|---|---|
| `solve(A * X = B, X)` | X = A⁻¹B | With `A`, `B` (and `C`, `D`) bound to matrices; unbound, the names are read as numbers |
| `solve(X * A = B, X)` | X = BA⁻¹ | |
| `solve(A * X * D = B, X)` | X = A⁻¹BD⁻¹ | |
| `solve(A * X + C = B, X)` | X = A⁻¹(B − C) | Affine |
| `solve(A * X + X * B = C, X)` | | [Sylvester equation](https://en.wikipedia.org/wiki/Sylvester_equation) ([Kronecker](https://en.wikipedia.org/wiki/Kronecker_product) [vectorization](https://en.wikipedia.org/wiki/Vectorization_(mathematics)); Lyapunov `A * X + X * transpose(A) = C` alike). Numeric: up to 400 vectorized unknowns. Exact matrices: solved over the rationals with an exact answer, up to 36 vectorized unknowns; past it the equation stays unevaluated |

### solveSystem — linear systems

| Syntax | Result | Notes |
|---|---|---|
| `solveSystem([[2*x + y = 3, x - y = 0]], x, y)` | `[[x = 1.0, y = 1.0]]` | A [system of linear equations](https://en.wikipedia.org/wiki/System_of_linear_equations), by Gaussian elimination (exact on exact input); it does not bind |
| `solveSystem([[2*x + y = 3], [x - y = 0]], x, y)` | | The same, as a column |
| `solveSystem([[u = 1], [v = 2], [u + v = 3]], u, v)` | `[[u = 1.0, v = 2.0]]` | More equations than unknowns ([overdetermined](https://en.wikipedia.org/wiki/Overdetermined_system)): solved when consistent, numerically by QR least squares. Numeric consistency is relative to each equation's own terms, at the display precision; nearly dependent numeric columns are declined first |
| `solveSystem([[u = 1], [v = 2], [u + v = 4]], u, v)` | | Inconsistent: unevaluated, and the note gives the least-squares misfit (`equation 1 (u = 1.0) is off by 0.333`); under `exact on` it names equation 3, the first that contradicts the ones before it |

Fewer equations than unknowns, a non-unique solution, a non-linear system and a symbolic
over-determined system stay unevaluated, with the reason as a note.

---

## Domain analysis

Where an expression is defined, differentiable, or singular — answered in the language, as
comparisons and connectives.  The analysis describes what the *library* computes, not the
full analytic extension.

| Syntax | Result | Notes |
|---|---|---|
| `domain(ln(x - 2), x)` | `(x > 2.0)` | |
| `domain(asin(x), x)` | `((x >= -1.0) and (x <= 1.0))` | |
| `domain(1/x, x)` | `((x < 0.0) or (x > 0.0))` | x ≠ 0 |
| `differentiable(ln(x), x)` | `(x > 0.0)` | Where the derivative exists |
| `singularities(1/(x-1)^2, x)` | `[[1.0], [2.0]]` | Location over pole order |
| `singularities(x^2, x)` | `false` | Provably none |
| `domain(tan(x), x)` | stays symbolic | The exclusion set is infinite |

---

## Base conversion

The base lives **on the value**: `A := 0xFF` still prints `0xFF` after a `:save`/`:load`
round-trip, while remaining usable as `255` everywhere.

| Syntax | Result | Notes |
|---|---|---|
| `0b1011` | `0b1011` | Binary literal (= 11) |
| `0o17` | `0o17` | Octal (= 15) |
| `0xff` | `0xFF` | Hexadecimal (= 255) |
| `0t1TT` | `0t1TT` | Balanced ternary, digits 1, 0, T = -1 (= 5) |
| `tobase(255, 16)` | `0xFF` | Any radix 2..36; a radix with no prefix prints as the `tobase` call |
| `balanced(5)` | `0t1TT` | Balanced ternary conversion |
| `0xFF + 1` | `256.0` | Arithmetic is decimal: the tag is display-only |

---

## Logic

### Connectives

Under `pretty on` a formula is written with the fewest brackets the precedence allows (`p and q or r`);
`truth` heads its table with the formula as typed and says when a `?` comes from a relation.

| Syntax | Result / meaning |
|---|---|
| `true and false` | `false` (`true`/`false` are literals) |
| `not a` | Negation |
| `a implies b` | Material implication (right-associative) |
| `a xor b` | Exclusive or |
| `a iff b` | Biconditional: `(a implies b) and (b implies a)`, exactly `not (a xor b)` in every semantics. The loosest connective, and it **does not chain** — `a iff b iff c` is a parse error, the biconditional being associative classically but not in a many-valued logic |
| `a or b and c` | = `a or (b and c)`. Precedence, tightest to loosest: `not` > `and` > `xor` > `or` > `implies` > `iff` |
| `equivalent(f, g)` | `true` when `f` and `g` agree on every assignment of their free names as booleans (a name bound in the session is read as its value), `false` otherwise with the first differing row in a note; stays as written past 16 names, or on a row that is no boolean (a graded value, a relation). **Not `==`**, which compares values |
| `simplify (p and q) or (p and not q)` | `p`. `simplify` also applies `(a implies b) and a` → `a and b` and `not (not a and not b)` → `a or b`; the first two for crisp operands only |
| `x = 1 and y = 2` | Connectives bind looser than `=` |
| `false and (1/0 = 0)` | `false` (short-circuit: right side never evaluated) |
| `cnf(a xor b)` | Conjunctive normal form: `((a or b) and ((not b) or (not a)))`; stays as written for a graded truth value, or past the clause budget |
| `dnf((a or b) and not a)` | Disjunctive normal form: `(b and (not a))`; the same limits as `cnf` |
| `mindnf(f)` | A **minimal** sum of products — the fewest terms, then the fewest literals, as a Karnaugh map reads: `mindnf((p or q) and (not p or r))` is `((p and r) or ((not p) and q))`, where `dnf` keeps a third, redundant term. A cyclic cover has several minimal forms: **one is answered, the first in a fixed order** (identical on the JVM and in the browser), and a note says how many exist. A relation or a call is an atom, as for `cnf`; the atoms are ordered by their printed form. Stays as written, with the reason, for a graded value, past 15 atoms, or when the search outruns its work budget (choosing a minimum cover is NP-hard) |
| `mincnf(f)` | The dual: a minimal product of sums, by the same search on `not f` with every literal negated |

### Three-valued (Kleene) logic

| Syntax | Result | Notes |
|---|---|---|
| `unknown` | | The third truth value (a bindable value like `true`/`false`) |
| `not unknown` | `unknown` | 0.5 is the negation fixpoint |
| `false and unknown` | `false` | 0 annihilates min |
| `true or unknown` | `true` | 1 annihilates max |
| `unknown and unknown` | `unknown` | |
| `unknown implies unknown` | `unknown` | |

### Symmetric ternary (an encoding, not a semantics)

<!-- cheatsheet-setup: logic symmetric on -->
| Syntax | Result | Notes |
|---|---|---|
| `logic symmetric on` | | Spell truth values as -1 / 0 / 1, related by `t = (s + 1) / 2`; the rule table is identical either way. `:save` persists the toggle but always writes the word spelling |
| `logic symmetric off` | | `false` / `unknown` / `true` (default) |
| `logic symmetric` | | Show the current setting |
| `-1 and 0` | `-1` | `false and unknown`, with the toggle on |
| `1 or 0` | `1` | |
| `0 and 0` | `0` | |
| `not 0` | `0` | |
| `2 * 3 + 1` | `7.0` | Arithmetic is never reinterpreted |
| `1 and 0` | stays symbolic | While the toggle is **off** |

### Fuzzy logic ([0, 1] degrees)

| Syntax | Result | Notes |
|---|---|---|
| `truth(0.3)` | | A graded degree (also how one prints, so it round-trips) |
| `truth(0.3) and truth(0.7)` | `truth(0.3)` | min-max |
| `not truth(0.3)` | `truth(0.7)` | |
| `very(0.5)` | `truth(0.25)` | Concentration: d² |
| `somewhat(0.25)` | `unknown` | Dilation: √d = 0.5 |
| `trimf(x, a, b, c)` | | Triangular membership curve |
| `trapmf(x, a, b, c, d)` | | Trapezoidal |
| `gaussmf(x, mean, sigma)` | | Gaussian |
| `sigmf(x, a, c)` | | Sigmoid |
| `defuzz(trimf(x,0,5,10), x, 0, 10)` | `5.0` | Crisp value by centre of gravity |
| `defuzz(e, x, lo, hi, mom)` | | By the mean of the maxima; `bisector` splits the area, `centroid` is the default (slot words, not reserved) |

### Custom membership curves

<!-- cheatsheet-setup: cauchy := truth(1 / (1 + (x - 5)^2)) -->
| Syntax | Result | Notes |
|---|---|---|
| `truth(1 / (1 + (x - 5)^2))` | | A Cauchy bell — a curve of your own: the four built-in shapes are a convenience, not a limit, and `truth(<expr>)` turns **any** scalar expression of one variable into a membership curve |
| `cauchy := truth(1 / (1 + (x-5)^2))` | | Name it, then use the name |
| `defuzz(cauchy, x, 0, 10)` | `5.0` | Custom curves defuzzify like built-ins |
| `very(cauchy)` | | And compose with hedges and connectives |
| `truth(2)` | stays symbolic | A degree must lie in [0, 1] |
| `defuzz(1/(1+(x-5)^2), x, 0, 10)` | | A bare scalar curve works too (no wrapper needed) |
| `defuzz(trimf(x,0,3,6) or trimf(x,4,7,10), x, 0, 10)` | | Aggregate curves with the connectives, then defuzzify |

### Fuzzy inference systems

<!-- cheatsheet-setup: tipper := fis([[service, 0, 10, poor, trimf(0, 0, 10), good, trimf(0, 10, 10)]], [[tip, 0, 30, low, trimf(0, 0, 30), high, trimf(0, 30, 30)]], ["if service is poor then tip is low", "if service is good then tip is high"], mamdani) -->
| Syntax | Result | Notes |
|---|---|---|
| `tipper := fis([[service, 0, 10, poor, trimf(0, 0, 10), good, trimf(0, 10, 10)]], [[tip, 0, 30, low, trimf(0, 0, 30), high, trimf(0, 30, 30)]], ["if service is poor then tip is low", "if service is good then tip is high"], mamdani)` | | A fuzzy inference system: input and output tables (one row per variable, `[name, lo, hi, term, curve, ...]`, each curve without its crisp argument), quoted rules, then `mamdani` (optionally `, mom` or `, bisector`) or `sugeno` |
| `evalfis(tipper, 3)` | | One step; several inputs are a column in input order, several outputs answer a column |

A rule is read only inside its quotes, so none of its words is reserved: `"if a is not very b and (c is d or e is f) then y is g (0.5)"`
uses `is`, `and`, `or`, `not`, the hedges `very`/`somewhat`, brackets and a trailing weight. A Sugeno
conclusion is a constant or affine in the inputs: `"if x is low then y = 2 x + 1"`.

### t-norm families

| Command | Meaning |
|---|---|
| `logic minmax` | `and` = min, `or` = max (default; the only lattice). Idempotence and absorption hold for graded degrees under `minmax` only |
| `logic product` | `and` = `a*b`, `or` = `a+b-a*b` |
| `logic lukasiewicz` | `and` = `max(0,a+b-1)`, `or` = `min(1,a+b)` |
| `logic` | Show both logic settings |

All three agree with classical logic on true/false, so the boolean and ternary tiers are
unaffected.

**Library API** only: `logic.fuzzyController(inputs, outputs, rules, inference, env)` builds a Mamdani or
Sugeno controller from linguistic variables and weighted rules; its `step(xs)` answers one number per output,
equal to `defuzz` of the same rules written at the prompt; at the prompt the same controller is `fis(...)`
(above). `logic.type2Controller` is its interval type-2 variant: each term a band between an upper and a lower
curve, each output type-reduced to an interval by the Karnik–Mendel centroid (`typeReduced(xs)`), `step(xs)`
its midpoint. See [Logic](logic.md).

### Simplification & truth tables

| Command | Result | Notes |
|---|---|---|
| `simplify a and true` | `a` | |
| `simplify not not a` | `a` | |
| `simplify a or (a and b)` | `a` | Absorption |
| `simplify unknown and not unknown` | `unknown` | Complement is gated on crisp operands |
| `truth a and b` | | Two-valued table over the free variables (max 16) |
| `truth3 a and not a` | | Three-valued table: false / unknown / true (max 10) |

## Complex numbers

`i` is the imaginary unit; arithmetic with `i` produces complex results automatically.

| Syntax | Result | Notes |
|---|---|---|
| `(2 + 3i) * (1 - i)` | `(5.0 + i)` | |
| `exp(i * pi)` | `-1.0` | Euler's formula |
| `(-1)^0.5` | `i` | Principal value |
| `ln(-1)` | `3.14159i` | |

---

## Matrix domain

### Literals

| Syntax | Meaning |
|---|---|
| `[[1, 2], [3, 4]]` | 2×2 matrix |
| `[[1, 2, 3]]` | 1×3 row vector |

### Constructors

| Syntax | Meaning |
|---|---|
| `eye(n)` | n×n identity matrix |
| `zeros(r, c)` | r×c zero matrix |
| `zeros(n)` | n×n zero matrix |
| `ones(r, c)` / `ones(n)` | All-ones matrix |

### Block matrices — a number counts as a 1×1 block in hcat/vcat/blkdiag/kron

| Syntax | Result / meaning |
|---|---|
| `hcat(A, B, …)` | Side by side (equal heights). A free name is never guessed to be a scalar: `hcat(x, A)` waits until `x` is bound |
| `vcat(A, B, …)` | Stacked (equal widths) |
| `blkdiag(A, B, …)` | On the diagonal, zeros elsewhere |
| `repmat(A, m, n)` | `A` tiled `m` down, `n` across |
| `kron(A, B)` | Kronecker product |
| `submatrix(A, r0, r1, c0, c1)` | Rows `r0..r1`, cols `c0..c1` — **1-based, inclusive** (like `at`); `sub` is **not** reserved |
| `kron(eye(2), [[1, 2]])` | `[[1, 2, 0, 0], [0, 0, 1, 2]]` |
| `submatrix(A, i, i, j, j)` | The 1×1 matrix holding `at(A, i, j)` |

A result above 1 000 000 cells is refused before it is built.

### Operations

| Syntax | Meaning |
|---|---|
| `A + B` | Element-wise sum |
| `A - B` | Element-wise difference |
| `A * B` | Matrix product (or scalar multiple if one is a number) |
| `k * A` | Scalar multiple |
| `transpose(A)` | Transpose |
| `det(A)` | Determinant (scalar) |
| `inv(A)` | Inverse |
| `A ^ n` | Integer matrix power (binary exponentiation) |
| `pow(A, n)` | Same as `A^n` |
| `trace(A)` | Diagonal sum of a square matrix (scalar) |
| `size(A)` | The row `[[rows, cols]]`; `r, c := size(A)` names both |
| `size(A, 1)` / `size(A, 2)` | Number of rows / columns (scalar); a number is 1x1 |

### Vector products and norms

The shape decides: a row or a column is a vector, anything else a matrix.

| Syntax | Meaning |
|---|---|
| `dot(u, v)` | Σ uᵢvᵢ, a number; rows, columns or one of each; no conjugate |
| `cross(u, v)` | Right-handed product of two 3-vectors, in `u`'s shape |
| `norm(x)` | 2-norm: a vector's length, a matrix's largest singular value. The math editor's `∥x∥` reads as `norm(x)` |
| `norm(x, 1)` / `norm(x, inf)` | Vector: sum / largest modulus; matrix: max column / row sum |
| `norm(x, fro)` | Frobenius: the 2-norm of every cell together |
| `norm(v, p)` | Vector p-norm, any `p >= 1` |

### Decompositions — result is a 1×n row, use `at(result, 1, k)` to index

| Syntax | Result | Notes |
|---|---|---|
| `lu(A)` | the row `[[L, U, P]]` | `P·A = L·U`, partial pivoting; exact on exact `A`, singular included |
| `qr(A)` | the row `[[Q, R]]` | `A = Q·R`, modified Gram-Schmidt; dependent columns: unevaluated, with a note |
| `eigen(A)` | the row `[[λ₁, …, λₙ]]` | Eigenvalues only. `eigen`, `eig` and `jordan` list eigenvalues by real part ascending, then imaginary part — the order `tfpoles` answers in, so a conjugate pair comes `−im` first |
| `eig(A)` | the row `[[V, D]]` | `A·V = V·D` (eigenvectors + diagonal); defective: unevaluated; `V`'s columns are permuted with `D` |
| `jordan(A)` | the row `[[P, J]]` | `A = P·J·P⁻¹`; exact with blocks when exact, eigenvalues rational |

### Matrix exponential — a single matrix, not a row

| Syntax | Result | Notes |
|---|---|---|
| `expm(A)` | e^A | Scaling + squaring, degree-13 Padé. **Not** `A^n`: that is repeated multiplication, this is the exponential series. Works for **defective** matrices (a repeated eigenvalue with too few eigenvectors), where the eigen-decomposition route has no basis to use |
| `expm(zeros(3, 3))` | `[[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]]` | `eye(3)` |
| `expm([[0, 1], [0, 0]])` | `[[1.0, 1.0], [0.0, 1.0]]` | Nilpotent: series terminates |
| `expm([[0, -t], [t, 0]])` | rotation by `t` | Closed form, `cos(t)` and `sin(t)` |
| `expm(A*t)` | `e^(A·t)` in closed form | `t` free, `A` a constant numeric matrix up to 6×6: each cell the inverse Laplace transform of `(sI − A)⁻¹`; exact for an exact `A` |

### Cholesky factor — a single matrix, not a row

| Syntax | Result | Notes |
|---|---|---|
| `chol(A)` | `L`, lower triangular, `A = L·Lᵀ` | Stays unevaluated unless `A` is square, symmetric and positive definite — the refusal *is* the convexity test. Tolerances are relative to the largest entry; exact input stays exact |
| `chol([[4, 2], [2, 3]])` | `[[2.0, 0.0], [1.0, 1.41421]]` | |
| `chol([[1, 2], [2, 1]])` | stays `chol(...)` | Indefinite |

### Singular values

| Syntax | Result | Notes |
|---|---|---|
| `svd(A)` | the row `[[U, S, V]]` | `A = U·S·Vᵀ`, economy (U m×k, S k×k, V n×k). Exact input demotes to `Double`; past `max(m, n)·min(m, n)² = 10⁷` the call stays unevaluated |
| `svd(A, full)` | U m×m, S m×n, V n×n | `full` is a slot word, not reserved |
| `U, S, V := svd(A)` | | Tuple binding |
| `rank([[1, 2], [2, 4]])` | `1.0` | `rank`, `pinv`, `nullspace` and `orth` count a singular value as zero at or below `0.5·10⁻ᵖ·σ_max` (`p` = precision), so rescaling `A` never changes the answer |
| `rank(A, 0.01)` | | Tolerance relative to the largest singular value, in [0, 1) |
| `pinv(A)` | V·S⁺·Uᵀ | = `inv(A)` for square non-singular `A` |
| `cond([[1, 0], [0, 0.001]])` | `1000.0` | |
| `cond([[1, 2], [2, 4]])` | `inf` | `cond` is `inf` only when `σ_min` is lost in rounding |
| `nullspace(A)` / `nullspace(A, tol)` | n×(n − rank) | Orthonormal basis of {x : A·x = 0}; `false` if trivial |
| `orth(A)` / `orth(A, tol)` | m×rank | Orthonormal basis of the range; `false` for the zero matrix |

### Indexing decomposition results

| Syntax | Meaning |
|---|---|
| `L, U, P := lu(A)` | Tuple binding |
| `at(lu(A), 1, 1)` | First element (`L`) |
| `at(eigen(A), 1, 2)` | Second eigenvalue |

### Scalar functions over matrices (element-wise)

| Syntax | Meaning |
|---|---|
| `sin([[pi/2, 0], [0, pi]])` | Element-wise sin |
| `exp([[1, 0], [0, 1]])` | Element-wise exp |

---

## Integral transforms

### Laplace transform  `L{e(t)}`

| Syntax | Result | Notes |
|---|---|---|
| `laplace(1, t, s)` | `(1.0 / s)` | |
| `laplace(t^2, t, s)` | `(2.0 / (s ^ 3.0))` | |
| `laplace(sin(3*t), t, s)` | `(3.0 / ((s ^ 2.0) + 9.0))` | |
| `laplace(exp(2*t)*cos(t), t, s)` | `((s + -2.0) / (((s + -2.0) ^ 2.0) + 1.0))` | First-shift |
| `laplace(t^3*exp(-t), t, s)` | | Derivative-of-transform rule |
| `laplace(y'' + 3*y' + 2*y = 0, y, t, s)` | | A model in an **unknown function** `y` of `t`: `L{y⁽ᵏ⁾} = sᵏ·Y − sᵏ⁻¹·y(0) − …`, an equation in `Y` with the initial values `y0`, `dy0`, `d2y0`, … as symbols (a session binding of `y0` is read). `y'` and `y''` are read inside this call only. Linear, constant coefficients; otherwise it stays as written, with a note |
| `laplace(y'' + 3*y' + 2*y = 0, y, t, s, [[1, 0]])` | | The initial values given as a row `[[y(0), y'(0)]]`, as many as the highest derivative |
| `laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0)` | `(((k * Y) + (c * (s * Y))) + (m * ((s ^ 2.0) * Y))) = U` | Several unknowns as a row; one value gives every initial value, `0` for a transfer function |
| `solve(laplace(m*y'' + c*y' + k*y = u, [[y, u]], t, s, 0), Y)` | `Y := (U / ((k + (c * s)) + (m * (s ^ 2.0))))` | `solve` reads the equation, and binds `Y` |

### Fourier transform  `F{e(t)} = ∫ e(t)·e^(−iωt) dt` over the whole line

**Two-sided**: `L{e(t)}(iω) + L{e(−t)}(−iω)`. `fourierCausal` is the transform of `e(t)·u(t)`.

| Syntax | Result | Notes |
|---|---|---|
| `fourier(exp(-abs(t)), t, w)` | `(2.0 / (1.0 + (w ^ 2.0)))` | |
| `fourier(step(t+1) - step(t-1), t, w)` | | The centred pulse, `2*sin(w)/w`: a pole that cancels in the whole transform is fine |
| `fourier(step(t)*exp(-2*t), t, w)` | `(1.0 / (2.0 + (i * w)))` | |
| `fourierCausal(exp(-2*t), t, w)` | `(1.0 / (2.0 + (i * w)))` | |
| `fourier(1, t, w)` | unevaluated, with a note | A pole on the axis. Answered only when every pole of each Laplace part lies strictly left of the imaginary axis: `1`, `cos(t)` and `step(t)` need Dirac deltas, `exp(-t)` diverges as `t → −∞`, and a pole whose side depends on a free parameter cannot be placed; all stay unevaluated with a note saying why |

### Inverse Laplace transform  `L⁻¹{f(s)}`

| Syntax | Result |
|---|---|
| `invlaplace(1/s, s, t)` | `1.0` |
| `invlaplace(1/s^2, s, t)` | `t` |
| `invlaplace(1/(s-3), s, t)` | `exp((3.0 * t))` |
| `invlaplace(2/(s^2+4), s, t)` | `sin((2.0 * t))` |
| `invlaplace(3/((s-2)^2+9), s, t)` | `(exp((2.0 * t)) * sin((3.0 * t)))` |

### z-transform  `X(z) = Σ(n≥0) x[n]·z⁻ⁿ`

**One-sided**, like `laplace`. Argument order is `(sequence, index, z)`.

| Syntax | Result | Notes |
|---|---|---|
| `ztrans(1, n, z)` | `(z / (z + -1.0))` | z/(z − 1).  Constant **sequence**, not `1/z`: `Z{c} = c·z/(z−1)`, because the Laplace `L{c} = c/s` does not carry over — a constant sequence is `c` at every index |
| `ztrans(2^n, n, z)` | `(z / (z + -2.0))` | |
| `ztrans(1/2^n, n, z)` | `(z / (z + -0.5))` | Also `2^(-n)`, and any exponent linear in `n`: `2^(n + 1)` is `2·z/(z − 2)`.  A sequence no rule reads stays, with a note saying so |
| `ztrans(n, n, z)` | `(z / ((z + -1.0) ^ 2.0))` | z/(z − 1)², from `Z{n·x[n]} = −z·dX/dz` |
| `ztrans(n^2, n, z)` | `(((z ^ 2.0) + z) / ((z + -1.0) ^ 3.0))` | z(z + 1)/(z − 1)³ |
| `ztrans(n*2^n, n, z)` | `((2.0 * z) / ((z + -2.0) ^ 2.0))` | 2z/(z − 2)² |
| `ztrans(sin(0.5*n), n, z)` | `((z * 0.47943) / (((z ^ 2.0) + (-2.0 * (z * 0.87758))) + 1.0))` | z·sin 0.5/(z² − 2z·cos 0.5 + 1) |
| `invztrans(z/(z-2), z, n)` | `(2.0 ^ n)` | Complex poles, the Kronecker delta and the bilateral transform are not supported and stay symbolic |
| `invztrans(z/((z-1)*(z-2)), z, n)` | `((2.0 ^ n) + -1.0)` | 2ⁿ − 1 |
| `invztrans(z/(z-2)^2, z, n)` | `(n * (2.0 ^ (n + -1.0)))` | n·2ⁿ⁻¹; a pole of order `j` ≥ 3 carries `binom(n, j − 1)` |

### Discrete Fourier transform and convolution

| Syntax | Meaning |
|---|---|
| `dft(x)` | `X[k] = sum x[n] e^(-2 pi i k n / N)`: a row or column, real or complex; the shape is kept; `N <= 8192`. The DTFT needs no function of its own: it is `ztrans` with `z := exp(i*w)` |
| `idft(X)` | The inverse, with the `1/N` |
| `conv(x, h)` | Linear convolution, length `n + m - 1`; exact on exact input; `n*m <= 2.5e7` products, or `4e4` when exact |

---

## Control systems

A transfer function is **an ordinary expression** — no carrier type — so the frequency
variable is always an explicit argument. Grammar forms first, then the library API.

| Syntax | Meaning |
|---|---|
| `series(g, h, s)` | G·H, normalised to one rational in lowest terms |
| `parallel(g, h, s)` | G + H |
| `feedback(g, h, s)` | G/(1 + G·H), **negative** feedback; negate `h` for positive |
| `step(g, s, t)` | Step response = `invlaplace(G/s, s, t)`. Arity-overloaded: `step(x)` is the Heaviside unit step, `step(G, s, t)` the response |
| `impulse(g, s, t)` | Impulse response = `invlaplace(G, s, t)` |
| `tfpoles(g, s)` / `tfzeros(g, s)` | Roots as a row, sorted; `false` for provably none. `tfzeros`, not `zeros`: `zeros(r, c)` is the zero matrix. The analysis words read `G` with the session's bound parameters but never with a binding of the frequency variable itself; where they cannot answer, the call stays as written with a note |
| `damp(g, s)` | One row `[p, ζ, ωn]` per pole, in `tfpoles`'s order: the damping ratio `ζ = −Re(p)/abs(p)` and the natural frequency `ωn = abs(p)`; `false` for no poles. **A pole at the origin declines the call**, with a note: its ratio is `0/0` (MATLAB's `−1` there is an artefact). Continuous time only |
| `margin(g, s)` | The gain and phase margins of the open loop, `[[Gm, wpc, Pm, wgc]]` (MATLAB's order): `Gm` as a ratio at the phase crossover `wpc`, `Pm` in degrees at the gain crossover `wgc`; the crossovers are polynomial roots, never a sweep. A margin that does not exist is `inf` in both its cells, with a note |
| `dcgain(g, s)` | `G(0)`, after cancelling a common factor (`dcgain(s/(s*(s + 1)), s)` is `1`); exact on an exact plant; a pole at the origin declines with a note |
| `bode(g, s, w)` / `nyquist(g, s, w)` | At **one** frequency: `[[magnitude, phase]]`, the phase in radians, or `[[re, im]]` of `G(iw)`. The bracket tells them from the browser's drawing commands `bode g s lo hi` |
| `d2c(g, z, s, Ts, method)` | The continuous plant a discrete one came from; `tustin`, `forward` and `backward` only, the others need a logarithm and decline |
| `c2d(sys, Ts, zoh)` | A model row `[[A, B, C, D]]` discretised exactly by zero-order hold into `[[Ad, Bd, C, D]]`, which `dlsim` reads; `zoh` only |
| `isStable(g, s)` | Every pole strictly in the **left half-plane**; marginal stability is **not** stability: poles on the imaginary axis give `false` |
| `isStableDiscrete(g, z)` | Every pole strictly **inside the unit circle** |
| `routhTable(g, s)` | The Routh array of the denominator as a matrix, rows padded with zeros; a zero row is replaced by the auxiliary polynomial's derivative, a zero first entry by `eps`, each with a note; one free parameter (a gain `K`) gives a symbolic array; `routh` itself stays a legal variable name |
| `stateSpace(A, B, C, D)` | `[[A, B, C, D]]`, the model row |
| `ss2tf(sys, s)` | The transfer function `C*(sI - A)^-1*B + D` of a model row, in lowest terms (a mode the input or output cannot reach cancels exactly); one expression for one input and one output, else a matrix with a row per output. Exact for an exact model |
| `tf2ss(G, s)` | The controllable canonical realisation of `G` as a model row: the companion `A` with `-a0 … -a(n-1)` in its last row, `B = [0 … 0 1]^T`, `D` the direct term of a biproper `G`. **MATLAB orders the states the other way round**; the transfer function is the same. An improper or constant `G` declines with a note |
| `controllable(A, B)` | `true` when the input reaches every state (QR rank test); also takes the model row: `controllable(sys)` |
| `observable(A, C)` | Observability, by the duality; also takes the model row |
| `ctrb(A, B)` / `obsv(A, C)` | The controllability and observability matrices |
| `acker(A, B, poles)` | Single-input pole placement by Ackermann: `K` with the eigenvalues of `A - B*K` at the poles (a row, conjugate pairs together); `u = -K*x`; certified, else declined |
| `dlsim(sys, u, x0)` | Outputs p x N of `x[k+1] = Ax + Bu`, `y = Cx + Du`; `u` is m x N; `x0 = 0` is rest, `D = 0` no feedthrough |
| `dlsim(sys, u, x0, states)` | `[[Y, X]]`, `X = x[0] .. x[N]`: the **last** column continues a run |
| `c2d(g, s, z, Ts, method)` | Discretise; the method is always written: `zoh`, `tustin`, `foh`, `impulse` (aliases!), `matched`, `forward` (can make a stable plant unstable), `backward`; `foh` and `impulse` decline a complex pole pair (no z-table entry); `zoh` takes one through state space (`tf2ss`, the exact `expm` of the block matrix, `ss2tf` in `z`) |
| `c2d(g, s, z, Ts, tustin, w)` | Tustin prewarped to match exactly at `w` rad/s |
| `dare(A, B, Q, R)` | The **stabilising** `P` of `AᵀPA − P − AᵀPB(R+BᵀPB)⁻¹BᵀPA + Q = 0`; `R` sym. pos. definite, `Q` sym. pos. semidefinite; n <= 200. Declines, saying why, when no stabilising solution exists: `(A, B)` not stabilisable, or an unstable mode `Q` does not penalise |
| `dlqr(A, B, Q, R)` | `[[K, P]]`, the law `u = −K·x`; `A − B·K` proved stable; declines as `dare` does. Under `exact on`, with exact operands, a **rational** solution of `dare` or `dlqr` is answered exactly, recognised and then proved (zero residual in the rationals, exact Schur–Cohn stability); an irrational one stays a decimal |
| `dlyap(A, Q)` | `X` with `A·X·Aᵀ − X + Q = 0`, `A` stable |
| `kalmanGain(A, C, Qw, Rv)` | `[[M, P]]`: steady update gain, a priori covariance (dual DARE). Noise model for the filter: `x[k+1] = Ax + Bu + w`, `y = Cx + Du + v`, `w ~ N(0, Qw)`, `v ~ N(0, Rv)`. Declines, saying why, when `(A, C)` is not detectable |
| `kalmanStep(xhat, P, u, y, sys, Qw, Rv)` | `[[xhat', P']]`: update, then predict; the output is the next input. Exact under `exact on` when every operand is exact |

| Example | Result | Notes |
|---|---|---|
| `feedback(1/(s*(s+2)), 1, s)` | `1/(s^2 + 2*s + 1)` | Common factor cancelled |
| `step(1/(s+1), s, t)` | `1 - exp(-t)` | |
| `impulse(2/(s+3), s, t)` | `2*exp(-3*t)` | |
| `tfpoles(1/(s^2 + 3*s + 2), s)` | `[[-2, -1]]` | |
| `damp(1/((s + 1)*(s + 3)), s)` | `[[-3, 1, 3], [-1, 1, 1]]` | A real stable pole has `ζ = 1` |
| `re(tfpoles(1/(s^2 + 2*s + 5), s))` | `[[-1, -1]]` | Element-wise on the row of poles |
| `abs(tfpoles(1/(s^2 + 2*s + 5), s))` | `[[2.23606797749979, 2.23606797749979]]` | The natural frequencies, `√5` |
| `dcgain(5/(s + 2), s)` | `2.5` | |
| `nyquist(1/(s + 1), s, 1)` | `[[0.5, -0.5]]` | `G(i)` |
| `isStable(1/(s^2 + 1), s)` | `false` | Marginal is not stable |

Under `exact on`, with exact coefficients, the roots are exact when every one has an exact form: rationals, a
quadratic's surds, or a conjugate pair of [Gaussian rationals](https://en.wikipedia.org/wiki/Gaussian_rational).
Otherwise they stay decimals, as above.

<!-- cheatsheet-setup: exact on -->
| Syntax | Result | Notes |
|---|---|---|
| `tfpoles(1/(s^2 + 2*s + 5), s)` | `[[(-1 - 2i), (-1 + 2i)]]` | `tfzeros` and `damp` read their roots the same way |
| `abs(tfpoles(1/(s^2 + 2*s + 5), s))` | `[[√5, √5]]` | The natural frequencies, exact |
| `(1 + 2i)*(3 - i)` | `(5 + 5i)` | `i` is exact too, through `+`, `-`, `*`, `/` and integer powers |

Library API (`import it.grypho.scala.leonardo.control.*`; at the prompt `poles`/`zeros` are
`tfpoles`/`tfzeros`):

| Signature | Returns | Notes |
|---|---|---|
| `poles(g, s)` | `Option[Vector[_Value]]` | Denominator roots, in lowest terms |
| `zeros(g, s)` | `Option[Vector[_Value]]` | Numerator roots (`_Complex` when oscillatory) |
| `dcgain(g, s)` | `Option[Double]` | G(0) |
| `isStable(g, s)` | `Option[Boolean]` | Every pole strictly in the **left half-plane** |
| `isStableDiscrete(g, z)` | | Every pole strictly **inside the unit circle** |
| `routhTable(g, s)` | `Option[Vector[Vector[Double]]]` | Jagged rows; at the prompt the same name answers a padded matrix |
| `rootLocus(g, s, gains)` | `Option[branches]` | Closed-loop poles per gain, matched into branches |
| `bode(g, s, w)` | `Option[(magnitude, phase-radians)]` | One frequency |
| `nyquist(g, s, w)` | `Option[(real, imaginary)]` | One frequency |
| `margin(g, s)` | `Option[Margins]` | `Margins(gain, phaseCrossover, phase, gainCrossover)`: the ratio, the degrees, `+∞` where a margin does not exist |
| `frequencyResponse(g, s, wMin, wMax, n, env)` | `Vector[(omega, dB, degrees)]` | **Geometric** grid, phase **unwrapped** past -180; `wMin > 0`: `log(0)` is not a number |
| `nyquistSweep(g, s, wMin, wMax, n, env)` | `Vector[(real, imaginary)]` | The same grid |
| `stateSpace(a, b, c, d)` | 1x4 `_Matrix` of matrices | The `lu`/`qr`/`eig` shape |
| `ss2tf(sys, s)` / `tf2ss(g, s)` | `Option[_Expression]` | The transfer function of a model row, and the controllable canonical realisation |
| `transform.expmAt(a, t)` | `Option[_Expression]` | `e^(A·t)` in closed form, at most 6×6; `expm(A*t)` at the prompt |
| `linearize(F, G, x, u, x0, u0)` | `[[A, B, C, D]]` | At `(x0, u0)`; `x`, `u` ordered: `[[x1], [x2]]` or a name. Also at the prompt; a point outside the domain is declined |
| `linearize(..., affine)` | `[[A, B, C, D, F0, G0]]` | Offsets for a non-equilibrium point |
| `mpcMatrices(A, B, C, Np, Nc)` | `[[Phi, Gamma]]` | `Y = Phi*x + Gamma*U`; last move **held** past `Nc`. Also at the prompt; a number is a 1x1 matrix |
| `arx(u, y, na, nb, nk)` | `[[a, b]]` | `y[k] = sum a_i y[k-i] + sum b_l u[k-nk-l+1]`. **Predictor** sign: MATLAB's `a` is `-a`. `u` m x N (or N x m), `y` 1 x N; `b` is nb x m, a column per input; `a` is `0` when `na = 0`. Declines a short series and data that does not excite the model. Exact under `exact on` on exact data with one output (exact least squares: noise-free data gives back its model). `y` p x N (several outputs): p x p blocks **stacked**, `a` (na·p) x p, `b` (nb·p) x m; `a` is `zeros(p, p)` when `na = 0` |
| `arxMimo(u, y, na, nb, nk, env)` | `ArxMimoModel(a, b)` | The blocks `A_i` (p x p), `B_l` (p x m) |
| `arxRegressors(u, y, na, nb, nk)` | `[[X, Y]]` | The regression `arx` solves; `Y` p columns |
| `arx2tf(a, b, nk, z)` | `B(z)/A(z)` | One per input (a 1 x m row for several); `A(z)^-1 B(z)`, p x m, for stacked blocks (p <= 6) |
| `arx2ss(a, b, nk)` | `[[A, B, C, D]]` | Observer canonical form; `nk` is always explicit; block observer form for stacked blocks: **not** minimal. `arx`, `arxRegressors`, `arx2tf` and `arx2ss` are all also at the prompt |
| `controllable(a, b)` / `observable(a, c)` | `Option[Boolean]` | |
| `c2dExact(a, b, ts)` | `(A_d, B_d)` | Via `expm` of the block matrix; singular `A` is fine |
| `c2d(g, s, z, ts, method)` | `Option[_Expression]` | The method is never a hidden default |
| `c2dPrewarped(g, s, z, ts, w)` | `Option[_Expression]` | Tustin matched exactly at `w` |
| `d2c(g, z, s, ts, method)` | `Option[_Expression]` | Tustin and the Euler methods only |
| `d2cPrewarped(g, z, s, ts, w)` | `Option[_Expression]` | |
| `alsEstimate(A, B, C, D, G, M, u, y, lags, burnIn, qwStructure, rvStructure, env)` | `Either[AlsFailure, AlsEstimate]` | `Qw` and `Rv` of a Kalman filter from a record, by autocovariance least squares; each `Scaled(M0)`, `Diagonal` or `Full`. A full estimate is held positive semidefinite by a certified fit over the cone, or declined with the estimate. See [Control](control.md) |

A non-rational `G` (a dead-time `exp(-2*s)`), an improper `G` in a time response, and an
undeterminable coefficient sign are all **declined**, never approximated.

---

## Ordinary differential equations

First-order IVP  `y' = f(t, y)`,  `y(t₀) = y₀`,  returns `y(target)`.

| Syntax | Problem | Result / notes |
|---|---|---|
| `ode(k*y, y, t, 0, 1, 1)` | `y' = k·y`, `y(0)=1` | `e^k` (symbolic in `k`) |
| `ode(-y, y, t, 0, 1, 1)` | `y' = -y`, `y(0)=1` | `0.36788` (= 1/e) |
| `ode(-y+t, y, t, 0, 1, 1)` | `y' = -y+t`, `y(0)=1` | Integrating factor (closed form): the closed-form tier covers linear `y' = a(t)·y + b(t)` |
| `ode(y*y, y, t, 0, 1, 0.5)` | nonlinear | RK4 (4th-order Runge-Kutta), the numeric fallback for all other shapes |

Linear **systems** `y' = A·y + b` with a column `y0` (`A` constant and square, `b` a column):

<!-- cheatsheet-setup: A := [[0, 1], [0, 0]] -->
| Syntax | Result | Notes |
|---|---|---|
| `ode([[0, 1], [-1, 0]] * y, y, t, 0, [[1], [0]], 1)` | `[[0.5403], [-0.84147]]` | `[[cos 1], [−sin 1]]`: `e^(A·τ)·y₀` by the augmented matrix exponential (the `c2dExact` kernel), so a defective or singular `A` is fine. Numeric only; a non-conforming shape stays symbolic |
| `A := [[0, 1], [0, 0]]` | | A bound `A` works the same |
| `ode(A*y + [[0], [1]], y, t, 0, [[0], [0]], 2)` | `[[2.0], [2.0]]` | Singular `A` |

**Time-varying and nonlinear systems** are integrated numerically. The state is one name bound
to the whole column, or a **column of names**, each bound to its component:

| Syntax | Result | Notes |
|---|---|---|
| `ode([[v], [-x]], [[x], [v]], t, 0, [[1], [0]], 1)` | `[[0.5403], [-0.84147]]` | RK4, **certified by step doubling**: `n` and `2n` steps must agree within the `=` tolerance (`0.5·10^-precision`) relative to the state's size, or the call stays symbolic and the REPL says why — a stiff system is refused rather than answered wrong |
| `ode([[x - x*y], [x*y - y]], [[x], [y]], t, 0, [[2], [1]], 5)` | | Lotka-Volterra |
| `ode([[t, 0], [0, -t]] * y, y, t, 0, [[1], [2]], 1)` | | `A(t)` through the single name. A right-hand side that is not a conforming column is never broadcast |

The public step and trajectory, with the method **always named** (`euler`, `rk4`, `rk45`):

| Syntax | Result | Notes |
|---|---|---|
| `odeStep(F, y, t, t0, y0, h, method)` | State at `t0 + h` (n x 1) | |
| `odeSolve(F, y, t, t0, y0, t1, h, method)` | One row per time: `[t, state...]` | `t1` is always the last row, the final interval cut short when `h` does not divide the span; at most 100 000 rows |
| `odeStep([[y]], [[y]], t, 0, [[1]], 0.1, euler)` | `[[1.1]]` | `euler`/`rk4` take exactly one step of size `h` per interval, **uncertified** — the step is yours |
| `odeSolve([[1]], [[x]], t, 0, [[0]], 1, 0.5, rk4)` | `[[0.0, 0.0], [0.5, 0.5], [1.0, 1.0]]` | |
| `rk45` | | Adaptive Dormand–Prince: `h` is the spacing of the output rows, and the steps between them hold a local error three orders below the `=` tolerance |

A name bound in the session (a control input) is a constant during the step. `euler`, `rk4` and
`rk45` are matched only in the method slot, so they stay legal variable names.
