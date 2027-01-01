package it.grypho.scala.leonardo
package scalar

import org.scalatest.flatspec.AnyFlatSpec

import core.*


/** F_0562: the hash of an operation is computed once.  The memos of `derive` and `simplify` look up every node of a tree,
 *  and a hash walked again at each one costs the square of a long sum's length. */
class NodeHashTest extends AnyFlatSpec:

  /** How often the leaves of a tree were hashed. */
  private final class Count:
    var hashes = 0

  /** A function of `x` that counts the calls to its `hashCode`. */
  private final class Counted(count: Count, x: _Expression) extends _Expression:
    def eval(env: Environment): Either[_Expression, _Value]           = Left(this)
    def children: List[_Expression]                                   = List(x)
    def rebuild(c: List[_Expression]): _Expression                    = Counted(count, c.head)
    override def hashCode: Int                                        = { count.hashes += 1; System.identityHashCode(this) }

  private val x = _Variable("x")

  private def chain(count: Count, terms: Int): _Expression =
    (1 to terms).map[_Expression](_ => Counted(count, x)).reduceLeft(Sum(_, _))

  "derive and simplify" should "hash each leaf of a long sum a constant number of times" in
  {
    for (name, pass) <- List[(String, _Expression => Any)]("derive" -> (derive(_, x)), "simplify" -> (simplify(_))) do
      val count = Count()
      pass(chain(count, 150))
      assert(count.hashes < 20 * 150, name)
  }

  "the hash of an operation" should "be the one a case class has, before and after it is kept" in
  {
    val (a, b) = (Sin(x), _Number(2))
    for e <- List[_Expression & scala.Product](Sum(a, b), Product(a, b), Ratio(a, b), Power(a, b), Sum(Product(a, b), Power(b, a))) do
      assert(e.hashCode == scala.runtime.ScalaRunTime._hashCode(e) && e.hashCode == e.hashCode, e)
  }

  it should "agree for equal trees, and not travel to a changed copy" in
  {
    val s = Sum(Sin(x), _Number(2))
    s.hashCode
    val copy = s.copy(b = _Number(3))
    assert(copy != s && copy.hashCode == Sum(Sin(x), _Number(3)).hashCode)
    assert(Set[_Expression](s).contains(Sum(Sin(x), _Number(2))))
  }
