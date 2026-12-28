/* Final Exam: Advanced Programming, by Andrzej Wasowski
 * IT University of Copenhagen, Autumn 2026: 04 January 2027
 **/

package adpro.exam

import org.scalacheck.{Arbitrary, Gen, Prop}
import org.scalacheck.GenExt.*
import Arbitrary.*, Prop.*
import org.scalactic.Equality

import adpro.option.*
import adpro.option.Option.*
import adpro.lazyList.*
import adpro.state.*
import adpro.monad.*
import adpro.list.sequence
import adpro.option
import monocle.*
import monocle.syntax.all.*
import monocle.function.all.*
import monocle.PLens.lensChoice

import scala.compiletime.asMatchable

import probula.*

// Used by samplers
given rng: spire.random.rng.SecureJava
  = spire.random.rng.SecureJava.apply

// vim:tw=76:cc=70

object MyObject:
  def MyMethod(a: Option[Int], b: Option[Int]): Int =
    adpro.option.map2[Int, Int, Int](a, b)((a, b) => a + b) match {
      case option.Option.Some(get) => get
      case option.Option.None => 0
    }