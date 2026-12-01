package project.controller

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*
import project.util.*

class ControllerSpec extends AnyWordSpec with Matchers:

  class TestObserver extends Observer[Game]:
    var received: List[Game] = Nil
    def update(game: Game): Unit = received = received :+ game

  def setup(initial: Game = Game()): (TestObserver, Controller) =
    val o = TestObserver()
    val c = Controller(initial)
    c.add(o)
    (o, c)

  def m(s: String): Move = Move.fromString(s).get

  val start = Game()
  val afterR = Game().move(m("R"))

  "A new Controller" should {
    "start with an empty game by default" in {
      Controller().game shouldBe Game()
    }
    "start with the given game" in {
      Controller(afterR).game shouldBe afterR
    }
    "have no observers" in {
      Controller().observers shouldBe Nil
    }
  }

  "handle DoMove" should {
    "apply the move to the game" in {
      val (_, c) = setup()
      c.handle(Action.DoMove(m("R")))
      c.game shouldBe start.move(m("R"))
    }
    "continue from the current game" in {
      val (_, c) = setup(afterR)
      c.handle(Action.DoMove(m("U")))
      c.game shouldBe afterR.move(m("U"))
    }
    "notify exactly once with the new game" in {
      val (o, c) = setup()
      c.handle(Action.DoMove(m("R")))
      o.received shouldBe List(start.move(m("R")))
    }
  }

  "handle DoMoves" should {
    "apply all moves" in {
      val (_, c) = setup()
      c.handle(Action.DoMoves(List(m("R"), m("U"))))
      c.game shouldBe start.moves(List(m("R"), m("U")))
    }
    "notify exactly once" in {
      val (o, c) = setup()
      c.handle(Action.DoMoves(List(m("R"), m("U"))))
      o.received shouldBe List(c.game)
    }
  }

  "handle Scramble" should {
    "apply the given strategy" in {
      val (_, c) = setup()
      c.handle(Action.Scramble(SequenceScramble("R U")))
      c.game shouldBe start.scramble(SequenceScramble("R U"))
    }
    "start counting at 0 with RandomScramble" in {
      val (o, c) = setup(afterR)
      c.handle(Action.Scramble(RandomScramble))
      c.game.state shouldBe Playing(0)
      c.game.history.head shouldBe (afterR.cube, afterR.state)
      o.received shouldBe List(c.game)
    }
  }

  "handle Reset" should {
    "reset to a solved cube" in {
      val (_, c) = setup(afterR)
      c.handle(Action.Reset)
      c.game shouldBe afterR.reset
      c.game.cube shouldBe Cube.solvedCube
      c.game.state shouldBe Solved
    }
    "notify exactly once" in {
      val (o, c) = setup(afterR)
      c.handle(Action.Reset)
      o.received shouldBe List(afterR.reset)
    }
  }

  "handle Undo" should {
    "restore the previous game" in {
      val (_, c) = setup(afterR)
      c.handle(Action.Undo)
      c.game shouldBe start
    }
    "notify with the restored game" in {
      val (o, c) = setup(afterR)
      c.handle(Action.Undo)
      o.received shouldBe List(start)
    }
    "keep the game with empty history" in {
      val (o, c) = setup()
      c.handle(Action.Undo)
      c.game shouldBe start
      o.received shouldBe List(start)
    }
  }

  "handle Help and Quit" should {
    "change nothing and not notify" in {
      val (o, c) = setup(afterR)
      c.handle(Action.Help)
      c.handle(Action.Quit)
      c.game shouldBe afterR
      o.received shouldBe Nil
    }
  }

  "several actions" should {
    "be applied in order and notify for each" in {
      val (o, c) = setup()
      c.handle(Action.DoMove(m("R")))
      c.handle(Action.DoMove(m("U")))
      c.handle(Action.Undo)
      val g1 = start.move(m("R"))
      val g2 = g1.move(m("U"))
      val g3 = g2.undo
      o.received shouldBe List(g1, g2, g3)
      c.game shouldBe g3
    }
  }

  "several observers" should {
    "all be notified" in {
      val a = TestObserver()
      val b = TestObserver()
      val c = Controller()
      c.add(a)
      c.add(b)
      c.handle(Action.Reset)
      a.received shouldBe List(c.game)
      b.received shouldBe List(c.game)
    }
  }
