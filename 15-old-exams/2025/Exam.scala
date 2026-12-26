/* Exam: Advanced Programming, by Andrzej Wasowski
 * IT University of Copenhagen, Autumn 2025: 05 January 2026
 **/
package adpro

import org.scalacheck.{Arbitrary, Gen, Prop}
import org.scalacheck.GenExt.*
import Arbitrary.*, Prop.*
import org.scalactic.TripleEquals.*

import adpro.option.*
import adpro.lazyList.*
import adpro.state.*
import adpro.monad.*
import adpro.parsing.*
import adpro.parsing.Sliceable.*

import monocle.*
import monocle.syntax.all.*
import monocle.function.all.*
import monocle.PLens.lensChoice

object RMSE:

  /* Question 1 */

  def rmse (gs: LazyList[Double],
            ps: LazyList[Double]): Double = {
    Math.sqrt(
      gs.zipWith((a, b) => a - b)(ps).map(a => a * a)
        .foldRight(0.0)((x: Double, sum: Double) => x + sum)
        / gs.foldRight(0)((x, count) => count + 1)
    )
  }

  /* Question 2 */

  def rmseProperty: Prop = {
    given[A: Gen] Arbitrary[(LazyList[A], LazyList[A])] = {
      val lazyListGen = Gen.choose(1, 100).flatMap(n => (Gen.listOfN[A](n, summon[Gen[A]]), Gen.listOfN[A](n, summon[Gen[A]])))
        .map(l => LazyList(l))

      lazyListGen.flatMap(l1 => lazyListGen.map(l2 => (l1, l2)))
    }

    forAll{
      (pair: (LazyList[Double], LazyList[Double]) => rmse(pair._1, pair._2) >= 0)
    }
  }

  /* Question 3 */

  def runningRMSE (gs: LazyList[Double],
                   ps: LazyList[Double]): LazyList[Double] = ???

  /* Question 4 */

  def runningRMSEProperty: Prop = ???

  /* Question 5 */

  def gen5 = ???

end RMSE

object Lenses:

  /* Question 6 */
  def lens[A]: Lens[Arbitrary[A], Gen[A]] =
    Lens[Arbitrary[A], Gen[A]]
      (get = arbitrary => arbitrary.arbitrary)
      (replace = gen => arbitrary => Arbitrary(gen))

  /* Which lense laws does this lens satisfy?
   * 1. Put-Get [X] Yes / [ ] No
   *    replacing the underlying generator and then getting an arbitrary element
   *    will return a different element than if the generator had not been replaced.
   *
   * 2. Get-Put [X] Yes / [ ] No
   *    Getting an arbitrary and then replacing that arbitrary
   *    with the same value will not change the underlying generator.
   *
   * 3. Put-Put: [X] Yes / [ ] No
   *    The generator of the arbitrary is replaced entirely
   *    with whatever generator it was replaced with last.
   */

  // AI answer
  /* Which lens laws does this lens satisfy?
   * 1. Put-Get: [X] Yes / [ ] No
   *    Replacing the generator with g and then calling get returns Arbitrary(g).arbitrary, which is g.
   *
   * 2. Get-Put: [X] Yes / [ ] No
   *    Extracting s.arbitrary and wrapping it back with Arbitrary(...) reconstructs the original s.
   *
   * 3. Put-Put: [X] Yes / [ ] No
   *    Both replace(g2, replace(g1, s)) and replace(g2, s) discard prior state and yield Arbitrary(g2).
   */

end Lenses

object Monads:

  /* Question 7 */

  enum Tree[+A]:
    case Leaf
    case Branch(value: A, left: Tree[A], right: Tree[A])

    // uncomment
    given evidence: Functor[Tree] = new Functor[Tree] {
      extension [A](fa: Tree[A])
        override def map[B](f: A => B): Tree[B] = fa match {
          case Tree.Leaf => Tree.Leaf
          case Tree.Branch(value, left, right) => Tree.Branch(f(value), left.map(f), right.map(f))
        }
    }

  end Tree

  /* Question 8 */

  def f8(tree: Tree[Int])(using Functor[Tree]) : Tree[Int] = tree.map(i => i + 1)

end Monads

object Parsing:

  import Monads.Tree
  import Monads.Tree.*

  /* Question 9 */

  lazy val parser = ???

end Parsing
