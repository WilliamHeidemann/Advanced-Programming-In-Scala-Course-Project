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
  def lens[A]: Lens[Arbitrary[A], Gen[A]] = ???

  /* Which lense laws does this lens satisfy?
   * 1. Put-Get [ ] Yes / [ ] No
   *    ...
   *
   * 2. Get-Put [ ] Yes / [ ] No
   *    ...
   *
   * 3. Put-Put: [ ] Yes / [ ] No
   *    ...
   */

end Lenses

object Monads:

  /* Question 7 */

  enum Tree[+A]:
    case Leaf
    case Branch(value: A, left: Tree[A], right: Tree[A])

    // uncomment
    // given evidence = ???
  end Tree

  /* Question 8 */

  def f8 = ???

end Monads

object Parsing:

  import Monads.Tree
  import Monads.Tree.*

  /* Question 9 */

  lazy val parser = ???

end Parsing
