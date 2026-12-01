package project.util

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import scala.collection.mutable.ListBuffer
import project.model.*

class ObserverSpec extends AnyWordSpec with Matchers:

  class TestObserver extends Observer[Cube]:
    var received: List[Cube] = Nil
    def update(cube: Cube): Unit = received = received :+ cube

  class OrderObserver(name: String, log: ListBuffer[String]) extends Observer[Cube]:
    def update(cube: Cube): Unit = log += name

  class TestObservable extends Observable[Cube]

  def observableWith(observers: Observer[Cube]*): TestObservable =
    val o = TestObservable()
    observers.foreach(o.add)
    o

  val solved = Cube.solvedCube
  val moved  = Cube.solvedCube.applyMove(Move.fromString("R").get)

  "A new Observable" should {
    "have no observers" in {
      TestObservable().observers shouldBe Nil
    }
    "do nothing on notify" in {
      noException should be thrownBy TestObservable().notifyObservers(solved)
    }
  }

  "add" should {
    "register an observer" in {
      val a = TestObserver()
      observableWith(a).observers shouldBe List(a)
    }
    "keep the order of registration" in {
      val a = TestObserver()
      val b = TestObserver()
      observableWith(a, b).observers shouldBe List(a, b)
    }
    "allow the same observer twice" in {
      val a = TestObserver()
      observableWith(a, a).observers shouldBe List(a, a)
    }
  }

  "remove" should {
    "unregister an observer" in {
      val a = TestObserver()
      val b = TestObserver()
      val o = observableWith(a, b)
      o.remove(a)
      o.observers shouldBe List(b)
    }
    "do nothing for an unknown observer" in {
      val a = TestObserver()
      val o = observableWith(a)
      o.remove(TestObserver())
      o.observers shouldBe List(a)
    }
    "stop notifications for the removed observer" in {
      val a = TestObserver()
      val b = TestObserver()
      val o = observableWith(a, b)
      o.remove(a)
      o.notifyObservers(moved)
      a.received shouldBe Nil
      b.received shouldBe List(moved)
    }
  }

  "notifyObservers" should {
    "notify a single observer exactly once" in {
      val a = TestObserver()
      observableWith(a).notifyObservers(solved)
      a.received shouldBe List(solved)
    }
    "pass exactly the given value" in {
      val a = TestObserver()
      observableWith(a).notifyObservers(moved)
      a.received shouldBe List(moved)
    }
    "notify every observer exactly once" in {
      val a = TestObserver()
      val b = TestObserver()
      val c = TestObserver()
      observableWith(a, b, c).notifyObservers(moved)
      a.received shouldBe List(moved)
      b.received shouldBe List(moved)
      c.received shouldBe List(moved)
    }
    "notify in registration order" in {
      val log = ListBuffer[String]()
      observableWith(
        OrderObserver("first", log),
        OrderObserver("second", log),
        OrderObserver("third", log)
      ).notifyObservers(solved)
      log.toList shouldBe List("first", "second", "third")
    }
    "notify again on every call" in {
      val a = TestObserver()
      val o = observableWith(a)
      o.notifyObservers(solved)
      o.notifyObservers(moved)
      o.notifyObservers(solved)
      a.received shouldBe List(solved, moved, solved)
    }
    "notify an observer added later" in {
      val a = TestObserver()
      val o = TestObservable()
      o.notifyObservers(solved)
      o.add(a)
      o.notifyObservers(moved)
      a.received shouldBe List(moved)
    }
  }
