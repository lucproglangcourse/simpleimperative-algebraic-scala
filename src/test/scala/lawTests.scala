package edu.luc.cs.cs371.simpleimperative

import cats.implicits.*
import org.scalacheck.cats.implicits.*
import org.scalacheck.{Arbitrary, Gen}

/** Checks expression equality, rendering, and Cats functor laws. */
class lawTests extends munit.ScalaCheckSuite:

  import ast.*, ExprF.*, factory.*

  // TODO check if Traverse can help with this

  def genConstant(g: Gen[Int]) = g.map(Constant(_))
  def genVariable(g: Gen[String]) = g.map(Variable(_))
  def genUMinus[A](g: Gen[A]) = g.map(UMinus(_))
  def genPlus[A](g: Gen[A]) = (g, g).mapN(Plus(_, _))
  def genMinus[A](g: Gen[A]) = (g, g).mapN(Minus(_, _))
  def genTimes[A](g: Gen[A]) = (g, g).mapN(Times(_, _))
  def genDiv[A](g: Gen[A]) = (g, g).mapN(Div(_, _))
  def genMod[A](g: Gen[A]) = (g, g).mapN(Mod(_, _))
  def genBlock[A](g: Gen[A]) =
    (g, g).mapN((s, t) => Block(List(s, t))) // TODO generate lists of varying length
  def genCond[A](g: Gen[A]) = (g, g, g).mapN(Cond(_, _, _))
  def genLoop[A](g: Gen[A]) = (g, g).mapN(Loop(_, _))
  def genAssign[A](f: Gen[String], g: Gen[A]) = (f, g).mapN(Assign(_, _))

  given [A](using Arbitrary[A]): Arbitrary[ExprF[A]] = Arbitrary:
    val i = Arbitrary.arbInt.arbitrary
    val s = Arbitrary.arbString.arbitrary
    val g = Arbitrary.arbitrary[A]
    Gen.oneOf(
      genConstant(i),
      genVariable(s),
      genUMinus(g),
      genPlus(g),
      genMinus(g),
      genTimes(g),
      genDiv(g),
      genMod(g),
      genBlock(g),
      genCond(g),
      genLoop(g),
      genAssign(s, g)
    )

  private val functorLaws = cats.laws.discipline.FunctorTests[ExprF].functor[Int, Int, Int].all
  // TODO register the Traverse laws after fixing Traverse

  test("equals1"):
    assert(Constant(3) == Constant(3))

  test("equals2"):
    assert(constant(3) == constant(3))

  test("equals3"):
    assert(uminus(constant(3)) == uminus(constant(3)))

  test("toString1"):
    assertEquals(UMinus(Constant(3)).toString, "UMinus(Constant(3))")

  test("toString2"):
    assertEquals(uminus(constant(3)).toString, "UMinus(Constant(3))")

  for (name, law) <- functorLaws.properties do property(name)(law)

end lawTests
