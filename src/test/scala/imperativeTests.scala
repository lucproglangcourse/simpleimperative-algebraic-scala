package edu.luc.cs.cs371.simpleimperative

import higherkindness.droste.*
import org.scalacheck.{Prop, Properties}

import scala.util.Success

object imperativeTests extends Properties("imperativeTests"):

  import TestFixtures.*
  import evaluate.*, Value.Num

  /** Enable missing typesafe equality for `Map[K, V]`. */
  given [K, V](using keq: CanEqual[K, K], veq: CanEqual[V, V]): CanEqual[Map[K, V], Map[K, V]] = CanEqual.derived

  /** Enable typesafe equality for `Result`. */
  given CanEqual[Result, Success[Cell]] = CanEqual.derived
  
  val _ = property("don't do anything unless triggered") = Prop:
    val s = store()
    val s0 = store()
    val ev = scheme.cata(evalAlgebra(s))
    val _ = ev(e2)
    s == s0

  val _ = property("correctly evaluate a side-effect free expression") = Prop:
    val s = store()
    val s0 = store()
    evaluate(s)(e1) == Success(Cell(Num(7))) &&
      s == s0

  val _ = property("correctly evaluate a simple assignment") = Prop:
    val s = store()
    val s0 = store()
    val _ = evaluate(s)(e2)
    s - "x" == s0 - "x" &&
      s0("x") == Cell(Num(2)) &&
      s("x") == Cell(Num(4))

  val _ = property("correctly evaluate a statement block") = Prop:
    val s = store()
    val s0 = store()
    val _ = evaluate(s)(e3)
    s - "r" - "y" == s0 - "r" - "y" &&
      s("r") == Cell(Num(2)) &&
      s("y") == Cell(Num(2))

  val _ = property("correctly evaluate a conditional") = Prop:
    val s = store()
    val s0 = store()
    val _ = evaluate(s)(e4a)
    s - "r" == s0 - "r" &&
      s("r") == Cell(Num(2))

  val _ = property("correctly evaluate another conditional") = Prop:
    val s = store()
    val s0 = store()
    val _ = evaluate(s)(e4b)
    s - "y" == s0 - "y" &&
      s("y") == Cell(Num(2))

  val _ = property("correctly evaluate a loop") = Prop:
    val s = store()
    val s0 = store()
    val _ = evaluate(s)(e5)
    s - "y" - "r" == s0 - "y" - "r" &&
      s("r") == Cell(Num(6)) &&
      s("y") == Cell(Num(0))

end imperativeTests
