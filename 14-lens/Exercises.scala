/* Advanced Programming, A. Wąsowski, IT University of Copenhagen */

package adpro.lens

import monocle.{Lens, *}
import monocle.syntax.all.*
import monocle.function.all.*
import monocle.PLens.lensChoice
import org.scalacheck.{Arbitrary, Prop}
import org.scalacheck.Prop.*
import org.scalactic.Equality
import org.scalactic.TripleEquals.*

// Used by 'each' in monocle
import cats.Order
import cats.implicits.catsKernelStdOrderForString



/* Exercise 1 */

val L1 = Lens[(String,Int), String](get = (s, n) => s)(replace = s1 => (s, n) => (s1, 0))

lazy val L2: Lens[String, (String, Int)] = Lens[String, (String, Int)]
  (get = s => (s, 0))
  (replace = (s1, n) => s => s1)

lazy val L3: Lens[(String,Int), String] = Lens[(String,Int), String]
  (get = (s, n) => s)
  (replace = s => (s1, n) => if s == s1 then (s, n) else (s, n + 1))

/* Exercise 2
 */

object Laws:

  def putGet[C: Arbitrary, A: {Arbitrary, Equality}](l: Lens[C, A]): Prop =
    forAll { (s: C, a: A) =>
        l.get(l.replace(a)(s)) == a
    }

  def getPut[C: {Arbitrary, Equality}, A](l: Lens[C, A]): Prop =
    forAll { (s: C) =>
      l.replace(l.get(s))(s) == s
    }

  def putPut[C: {Arbitrary, Equality}, A: Arbitrary](l: Lens[C, A]): Prop =
    forAll { (a1: A, a2: A, s: C) =>
      l.replace(a1)(l.replace(a2)(s)) == l.replace(a1)(s)
    }

  def wellBehavedTotalLense[A: Arbitrary, C: Arbitrary](l: Lens[C, A]): Prop =
    (putGet(l) :| "PutGet law: ") && (getPut(l) :| "GetPut law: ")

  def veryWellBehavedTotalLense[A: Arbitrary, C: Arbitrary] (l: Lens[C,A]): Prop =
    (wellBehavedTotalLense(l) :| "Well-behaved total lense")
      && (putPut(l) :| "PutPut law")



/* Exercise 3 */

object Ex03Spec
  extends org.scalacheck.Properties("ex03.."):

  property("Ex03.00: putPut && getPut for L1") =
    Laws.putPut(L1) //&& Laws.getPut(L1)

  property("Ex03.01: putPut && putGet laws") =
    Laws.putPut(L2) //&& Laws.putGet(L2)

  property("Ex03.02: L3 is well behaved") =
    Laws.wellBehavedTotalLense(L3)

end Ex03Spec



/* Exercise 4 */

def codiag[A]: Lens[Either[A, A], A] =
  Lens[Either[A, A], A](get = as => as.merge)(replace = a => as => as match {
    case Left(value) => Left(a)
    case Right(value) => Right(a)
  })

/* Exercise 5 */

def codiag1[A]: Lens[Either[A, A], A] =
  lensChoice.choice(Iso.id, Iso.id)


/* Exercise 6 */

type ZipCode = String
type Name = String
type Students = Map[Name, Address]

case class Address (
  val zipcode: ZipCode,
  val country: String
)

case class University (
  val students: Students,
  val address: Address
)

val itu = University(
  students = Map[Name, Address] (
    "Stefan"    -> Address ("2300",   "Denmark"),
    "Axel"      -> Address ("91000",  "France"),
    "Alex"      -> Address ("2800",   "Denmark"),
    "Christian" -> Address ("D-4242", "Germany"),
    "Andrzej"   -> Address ("00-950", "Poland"),
    "Thorsten"  -> Address ("6767",   "Sweden")
  ),
  address = Address("2300", "Amager")
)

lazy val itu1: University = itu.copy(students =
  itu.students.map((name, address) => (name, if name == "Alex" then address.copy(zipcode = "9100") else address)))

/* Exercise 7 */

lazy val _zipcode: Lens[Address, ZipCode] =
  Lens[Address, ZipCode](get = address => address.zipcode)(replace = zipcode => address => address.copy(zipcode = zipcode))

lazy val _students: Lens[University, Students] =
  Lens[University, Students](get = university => university.students)(replace = students => university => university.copy(students = students))

lazy val itu2: University =
  _students
    .andThen(index[Students, Name, Address]("Alex"))
    .andThen(_zipcode)
    .replace("9100")(itu)

/* Exercise 8 */

val _zipcode1 : Lens[Address, ZipCode] =
  Focus[Address](_.zipcode)

lazy val _students1: Lens[University, Students] =
  Focus[University](_.students)

lazy val itu3: University =
  _students1
    .andThen(index[Students, Name, Address]("Alex"))
    .andThen(_zipcode1)
    .replace("9100")(itu)

val itu4: University =
  itu
    .focus(_.students)
    .at("Alex")
    .some
    .andThen(_zipcode) // focus syntax is not implemented for Optionals in monocle
    .replace("9100")

/* Exercise 9 */

lazy val _country: Lens[Address,String] =
  Focus[Address](_.country)

lazy val itu5: University =
  _students
    .andThen(each[Students, Address])
    .andThen(_country)
    .modify(c => c.toUpperCase())
    (itu)


/* Exercise 10 */

lazy val itu6: University =
  _students
    .andThen(filterIndex[Students, Name, Address](name => name.startsWith("A")))
    .modify(address => address.copy(country = address.country.toUpperCase()))
    (itu)

/* Exercise 11 */

def ith[A](n: Integer): Optional[List[A], A] =
  Optional[List[A], A]
    (list => list.lift(n))
    (a => list => if list.length <= n then list else list.updated(n, a))

// ith1 is wrong, needs to replace the nth element with a
def ith1[A](default: A)(n: Integer): Lens[List[A], A] =
  Lens[List[A], A]
    (get = list => list.lift(n) match {
      case Some(value) => value
      case None => default
    })
    (replace = a => list => a :: list.padTo(n, default))

/* Exercise 12 */

val list0: List[Int] = List(1, 2, 3, 4, 5, 6)

lazy val list1: List[Int] = ith(2).getOption(list0) match {
  case Some(value) => ith(2).replace(value + 1)(list0)
  case None => list0
}