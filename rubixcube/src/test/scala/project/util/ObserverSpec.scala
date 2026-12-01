package project.util

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class ObserverSpec extends AnyWordSpec with Matchers:

  // records every cube it receives
  class TestObserver extends Observer:
    var received: List[Cube] = Nil
    def update(cube: Cube): Unit = received = received :+ cube

  // records the call order across several observers
  class OrderObserver(name: String, log: scala.collection.mutable.ListBuffer[String]) extends Observer:
    def update(cube: Cube): Unit = log += name

  class TestObservable(val observers: List[Observer]) extends Observable

  val solved = Cube.solvedCube
  val moved  = Cube.solvedCube.applyMove(Move.fromString("R").get)

  "notifyObservers" should {

    "do nothing without observers" in {
      noException should be thrownBy TestObservable(Nil).notifyObservers(solved)
    }

    "notify a single observer exactly once" in {
      val o = TestObserver()
      TestObservable(List(o)).notifyObservers(solved)
      o.received shouldBe List(solved)
    }

    "pass exactly the given cube" in {
      val o = TestObserver()
      TestObservable(List(o)).notifyObservers(moved)
      o.received shouldBe List(moved)
      o.received should not be List(solved)
    }

    "notify every observer exactly once" in {
      val a = TestObserver()
      val b = TestObserver()
      val c = TestObserver()
      TestObservable(List(a, b, c)).notifyObservers(moved)
      a.received shouldBe List(moved)
      b.received shouldBe List(moved)
      c.received shouldBe List(moved)
    }

    "notify observers in list order" in {
      val log = scala.collection.mutable.ListBuffer[String]()
      val observable = TestObservable(List(
        OrderObserver("first", log),
        OrderObserver("second", log),
        OrderObserver("third", log)
      ))
      observable.notifyObservers(solved)
      log.toList shouldBe List("first", "second", "third")
    }

    "notify again on every call" in {
      val o = TestObserver()
      val observable = TestObservable(List(o))
      observable.notifyObservers(solved)
      observable.notifyObservers(moved)
      observable.notifyObservers(solved)
      o.received shouldBe List(solved, moved, solved)
    }

    "notify the same observer twice if it is registered twice" in {
      val o = TestObserver()
      TestObservable(List(o, o)).notifyObservers(moved)
      o.received shouldBe List(moved, moved)
    }
  }

  "observers" should {
    "be exactly the given list" in {
      val a = TestObserver()
      val b = TestObserver()
      TestObservable(List(a, b)).observers shouldBe List(a, b)
    }
    "be empty when none are given" in {
      TestObservable(Nil).observers shouldBe Nil
    }
  }
