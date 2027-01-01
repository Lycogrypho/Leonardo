package it.grypho.scala.leonardo
package bench

import core.*
import parser.Parser

/** The expressions the benchmarks are built from, written in the library's own grammar. */
private[bench] object Problems:

  /** Parses `source`, or stops the benchmark: one that measures a refusal measures nothing.
   *  @param source an expression in the REPL's grammar
   *  @param exact  whether the numbers are read as exact fractions
   *  @return the expression */
  def parsed(source: String, exact: Boolean = false): _Expression =
    val digits = Option.when(exact)(Environment.DefaultWorkingPrecision)
    Parser.parse(source, digits) match
      case Parser.Success(e, _) => e
      case failure              => sys.error(s"$source: $failure")

  /** The value of an answer that must exist, or the end of the benchmark.
   *  @param answer what the library returned
   *  @return its `Right` */
  def answered[A, B](answer: Either[A, B]): B = answer.fold(why => sys.error(s"declined: $why"), identity)

  /** The names `x0, x1, …`.
   *  @param n how many
   *  @return the variables */
  def names(n: Int): Vector[_Variable] = Vector.tabulate(n)(i => _Variable(s"x$i"))

  /** The chained Rosenbrock function in `n` variables, whose minimum is 0 at `(1, …, 1)`.
   *  @param n the number of variables, at least 2
   *  @return the objective */
  def rosenbrock(n: Int): _Expression =
    parsed((0 until n - 1).map(i => s"(1 - x$i)^2 + 10*(x${i + 1} - x$i^2)^2").map(t => s"($t)").mkString(" + "))

  /** The `n × n` Hilbert matrix, exact: the worst usual case for the size of the fractions.
   *  @param n the order
   *  @return its grammar text */
  def hilbert(n: Int): String =
    Vector.tabulate(n, n)((i, j) => s"1/${i + j + 1}").map(_.mkString("[", ", ", "]")).mkString("[", ", ", "]")
