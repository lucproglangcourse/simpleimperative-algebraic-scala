package edu.luc.cs.cs371.simpleimperative

import higherkindness.droste.*
import scala.util.Success
import scala.annotation.nowarn

/** Checks the observable effects of evaluating imperative statements. */
@nowarn("id=E176") // ignore unused warnings in test code
class imperativeTests extends munit.ScalaCheckSuite:

  import TestFixtures.*
  import evaluate.*, Value.Num

  /** Enable missing typesafe equality for `Map[K, V]`. */
  given [K, V](using keq: CanEqual[K, K], veq: CanEqual[V, V]): CanEqual[Map[K, V], Map[K, V]] =
    CanEqual.derived

  /** Enable typesafe equality for `Result`. */
  given CanEqual[Result, Success[Cell]] = CanEqual.derived

  test("don't do anything unless triggered"):
    val s = store()
    val s0 = store()
    val ev = scheme.cata(evalAlgebra(s))
    ev(e2)
    assert(s == s0)

  test("correctly evaluate a side-effect free expression"):
    val s = store()
    val s0 = store()
    assert(
      evaluate(s)(e1) == Success(Cell(Num(7))) &&
        s == s0
    )

  test("correctly evaluate a simple assignment"):
    val s = store()
    val s0 = store()
    evaluate(s)(e2)
    assert(
      s - "x" == s0 - "x" &&
        s0("x") == Cell(Num(2)) &&
        s("x") == Cell(Num(4))
    )

  test("correctly evaluate a statement block"):
    val s = store()
    val s0 = store()
    evaluate(s)(e3)
    assert(
      s - "r" - "y" == s0 - "r" - "y" &&
        s("r") == Cell(Num(2)) &&
        s("y") == Cell(Num(2))
    )

  test("correctly evaluate a conditional"):
    val s = store()
    val s0 = store()
    evaluate(s)(e4a)
    assert(
      s - "r" == s0 - "r" &&
        s("r") == Cell(Num(2))
    )

  test("correctly evaluate another conditional"):
    val s = store()
    val s0 = store()
    evaluate(s)(e4b)
    assert(
      s - "y" == s0 - "y" &&
        s("y") == Cell(Num(2))
    )

  test("correctly evaluate a loop"):
    val s = store()
    val s0 = store()
    evaluate(s)(e5)
    assert(
      s - "y" - "r" == s0 - "y" - "r" &&
        s("r") == Cell(Num(6)) &&
        s("y") == Cell(Num(0))
    )

end imperativeTests
