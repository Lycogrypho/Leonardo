package it.grypho.scala.leonardo
package equation

import core.*
import matrix.*
import logic.{And, Or}


/** AST node for the `solve(eq, v)` functional (parser: `solve(expr = expr, v)`).
 *
 *  `eq` is typed as `_Expression`, not `[[_Equation]]`, so a named equation binding
 *  (`h := x = 5`) can be passed directly: after substitution expands `h` to
 *  `_Equation(x, 5)`, `eval` pattern-matches on the concrete `_Equation` and
 *  delegates to [[solve]].  If `eq` is not an `_Equation` at eval time (e.g. a plain
 *  expression or an `_EqualityCheck`), the node stays symbolic -- only `=` builds a
 *  solvable relation, not `==`.
 *
 *  A solution set is never a concrete `_Value`, so `eval` always answers `Left`:
 *  - no solution found / known  -> `Left(this)`            (stays symbolic)
 *  - exactly one solution       -> `Left(v = expr)`        (an `_Equation`)
 *  - several solutions          -> `Left([[v=e1, v=e2]])` (a row-vector `_Matrix`)
 *
 *  `children` exposes `eq` as a single child (binder `v` is excluded), so
 *  `substitute`/`dependsOn`/`rebuild` walk into `eq` -- if `eq` is a `_Variable`
 *  naming a definition, `substitute` replaces it with its body before `eval` runs.
 *
 *  @param eq the equation expression (must resolve to an [[_Equation]] at eval time)
 *  @param v  the solve variable (binder -- excluded from `children`)
 */
case class _Solve(eq: _Expression, v: _Variable) extends _Expression:
  override def toString: String = s"solve($eq, $v)"
  override def children: List[_Expression] = List(eq)
  override def rebuild(c: List[_Expression]): _Expression = _Solve(c.head, v)

  override def eval(env: Environment): Either[_Expression, _Value] =
    eq match
      case e: _Equation =>
        solve(e, v, env) match
          case Nil           => Left(this)
          case single :: Nil => Left(single)
          case many          => Left(_Matrix(1, many.size, many.toVector))
      // Inequalities. The solution set is written in the language itself -- a
      // comparison, an `or` of two, or a `_Bool` for the universal/empty set -- so unlike
      // the equality case there is no list to interpret and no `_Matrix` to build.
      case c: _Comparison =>
        solveInequality(c, v, env).fold(Left(this))(s => Left(s))
      // A conjunction or disjunction of relations solves side by side and recombines, so
      // `solve(2x > 2 and x < 5, x)` gives `(x > 1) and (x < 5)`. A side this cannot solve
      // makes the whole thing symbolic rather than silently dropping a constraint.
      case And(a, b) => solveBoth(a, b, env)((l, r) => And(l, r))
      case Or(a, b)  => solveBoth(a, b, env)((l, r) => Or(l, r))
      // F_0494: a call that answers an equation, `solve(laplace(model, y, t, s), Y)`, is solved as
      // that equation; only a different relation is taken, so this cannot recurse on itself.
      case other =>
        other.eval(env) match
          case Left(r @ (_: _Equation | _: _Comparison)) if r != other => _Solve(r, v).eval(env) match
            case Left(_Solve(`r`, _)) => Left(this)
            case answered             => answered
          case _ => Left(this)

  /** Solves both operands of a connective and recombines, or stays symbolic. */
  private def solveBoth(a: _Expression, b: _Expression, env: Environment)
                       (combine: (_Expression, _Expression) => _Expression)
                       : Either[_Expression, _Value] =
    (_Solve(a, v).eval(env), _Solve(b, v).eval(env)) match
      case (Left(l), Left(r)) if l != _Solve(a, v) && r != _Solve(b, v) => Left(combine(l, r))
      case _                                                            => Left(this)
