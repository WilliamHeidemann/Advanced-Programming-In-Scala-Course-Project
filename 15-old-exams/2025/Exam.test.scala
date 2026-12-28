/* This file is empty on purpose. It is added and configured if you
 * wanted to add your own tests during the exam. It is not graded and
 * should not be submitted.
 */
package adpro

import adpro.parsing.Sliceable.run
import org.scalacheck.{Arbitrary, Gen}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Prop.{forAll, forAllNoShrink}
import org.scalacheck.Prop
import org.scalactic.TripleEquals.*


object ExamSpec
  extends org.scalacheck.Properties("exam-2025"):

  property("A test that always passes (a sanity check)") =
    forAll { (n: Int) => n == n }

  property("Empty tree parses") = Parsing.parser.run("()") == Right(Monads.Tree.Leaf)

  property("Simple tree parses") = Parsing.parser.run("(42()())") == Right(Monads.Tree.Branch(42, Monads.Tree.Leaf, Monads.Tree.Leaf))

end ExamSpec

// vim:cc=66
