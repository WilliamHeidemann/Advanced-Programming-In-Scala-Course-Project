/* This file is empty on purpose. It is added and configured if you
 * wanted to add your own tests during the exam. It is not graded and
 * should not be submitted.
 */
package adpro

import adpro.exam.MyObject
import adpro.option.Option.{None, Some}
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Prop.{forAll, forAllNoShrink}
import org.scalacheck.Prop
import org.scalactic.TripleEquals.*


object ExamSpec
  extends org.scalacheck.Properties("exam-2026"):

  property("A test that always passes (a sanity check)") =
    forAll { (n: Int) => n == n }

  property("Given None, method always returns 0") =
    forAll { (b: Int) => MyObject.MyMethod(None, Some(b)) == 0 }

end ExamSpec

// vim:cc=66
