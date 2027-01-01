package it.grypho.scala.leonardo

/** Number theory: divisibility, primes, modular arithmetic, continued fractions, and the classical
 *  integer sequences that are not linear recurrences.
 *
 *  Imports `core`, `scalar` and `matrix` (a list of answers is a row); only `parser` and `cli` import it.  `binom`, `catalan`, `harmonic` and the
 *  Fibonacci family stay in `scalar`, where a linear recurrence over any seeds belongs.
 *
 *  **Every kernel computes over `BigInt` and answers `Either[NumberTheoryFailure, …]`.**  An answer is
 *  proven or it is a `Left`: [[isPrime]] refuses a large number that only passed the probabilistic
 *  test, and the work of each kernel is metered against `core.Limit.MaxNumberTheoryWork`, so a hard
 *  factorisation stops instead of running on.
 *
 *  **The node, [[_NumberTheory]], keeps the tier of its arguments**: exact integers give exact answers,
 *  a whole `Double` gives `Double`s.  A `Double` past `2^53` is refused, because it no longer says which
 *  whole number was meant: `2^61 - 1` is `2^61` there, and calling it composite would be wrong.
 */
package object numbertheory
