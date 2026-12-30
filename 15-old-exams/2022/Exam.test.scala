/* This file is empty on purpose.   It is added, and configured if you
 * wanted to add your own tests during the exam.  It is not graded and
 * should not be submitted.
 */
package adpro

import adpro.PrimesAndLaziness.{nApart, primesApart}
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Prop.{forAll, forAllNoShrink}

object Exam2022AutumnSpec
  extends org.scalacheck.Properties("exam-2022"):

  // Q1

  property("A test that always passes (a sanity check)") = 
    forAll { (n: Int) => n == n }

//class primesApartTest
//  extends org.scalacheck.Properties("primesApartTest"):

  property("Elements in pairs returned by primesApart differ by n") =
    val evenNumbersTo20 = Gen.choose(2, 20).filter(i => i % 2 == 0)
    forAll(evenNumbersTo20) { (n: Int) => primesApart(n).take(5).forAll(pair => nApart(pair, n)) }
