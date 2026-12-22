package it.grypho.scala.leonardo
package transform

import core.*
import scalar.*
import matrix.{_MatrixExponential, _MatrixOperation}


/** `expm(M)` as the parser builds it (F_0492): what `matrix._MatrixExponential` answers when `M` folds to numbers,
 *  and otherwise, for `M = A·t` with a constant numeric matrix `A` and one free name `t`, the closed form
 *  [[expmAt]] writes.
 *
 *  **Why a second node**: the closed form inverts the resolvent with [[inverseLaplaceOf]], and `matrix` must not
 *  import `transform` (`transform` imports `matrix`).  The parser's `expm(` therefore builds this node, one layer
 *  up; `_MatrixExponential` keeps its numeric meaning for Scala callers, and the two print alike.  It extends
 *  `_MatrixOperation`, as `_MatrixExponential` does, so `expm(A*t)*x0` dispatches as a matrix product.
 *
 *  @param m the operand */
case class _Expm(m: _Expression) extends _MatrixOperation:
  override def toString: String = s"expm($m)"
  override def children: List[_Expression] = List(m)
  override def rebuild(c: List[_Expression]): _Expression = _Expm(c.head)

  /** The closed form, or why there is none; `None` when the operand is not yet known to be a matrix (a free name
   *  may still be bound to one) or folded to numbers, where there is nothing to say. */
  private def closed(x: _Expression, env: Environment): Option[Either[String, _Expression]] =
    val names = x.freeVars
    if x.isInstanceOf[_Variable] then None
    else if names.size > 1 then
      Some(Left(s"the closed form takes one free name, the time, and the operand has ${names.toList.sorted.mkString(", ")}"))
    else names.headOption.map { name =>
      val t = _Variable(name)
      for
        factors <- expmFactors(x, t).toRight(s"the operand is not A*$name with a constant matrix A")
        a       <- expmMatrixOf(factors, env).toRight(s"A in A*$name is not a numeric matrix")
        answer  <- expmClosedOf(a._1, a._2, t, env.limits(Limit.MaxSymbolicDim))
      yield answer
    }

  /** The operand evaluated once, and the numeric exponential of what it evaluated to. */
  private def attempt(env: Environment): (Either[_Expression, _Value], Either[_Expression, _Value]) =
    val operand = m.eval(env)
    (operand, _MatrixExponential(operand.fold(identity, identity)).eval(env))

  override def eval(env: Environment): Either[_Expression, _Value] =
    attempt(env) match
      case (_, Right(v))       => Right(v)
      case (Left(x), Left(_))  => closed(x, env) match
        case Some(Right(answer)) => Left(answer)
        case _                   => Left(_Expm(x))
      case (Right(_), Left(_)) => Left(this)

  /** Why this call stays unevaluated, or `None` when it answers or its operand is a free name.
   *  @param env the evaluation environment
   *  @return the reason */
  def declineReason(env: Environment): Option[String] =
    attempt(env) match
      case (Left(x), Left(_)) => closed(x, env).flatMap(_.left.toOption)
      case _                  => None
