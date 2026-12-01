package project.controller

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*
import project.util.*

class ControllerSpec extends AnyWordSpec with Matchers:

  class TestObserver extends Observer:
    var received: List[Cube] = Nil
    def update(cube: Cube): Unit = received = received :+ cube

  def setup(): (TestObserver, Controller) =
    val o = TestObserver()
    (o, Controller(List(o)))

  def m(s: String): Move = Move.fromString(s).get

  val solved  = Cube.solvedCube
  val movedR  = solved.applyMove(m("R"))
  val movedRU = movedR.applyMove(m("U"))

  // ---------- observers ----------

  "A Controller" should {
    "keep the given observers" in {
      val o = TestObserver()
      Controller(List(o)).observers shouldBe List(o)
    }
    "work without observers" in {
      Controller(Nil).handleMove(solved, Solved, m("R")) shouldBe (movedR, Playing(1))
    }
    "notify all observers" in {
      val a = TestObserver()
      val b = TestObserver()
      Controller(List(a, b)).handleMove(solved, Solved, m("R"))
      a.received shouldBe List(movedR)
      b.received shouldBe List(movedR)
    }
  }

  // ---------- isValidMove ----------

  "isValidMove" should {
    "accept every valid move" in {
      val c = Controller(Nil)
      for
        face   <- List("F", "R", "U", "B", "L", "D")
        suffix <- List("", "'", "2")
      do withClue(face + suffix) { c.isValidMove(face + suffix) shouldBe true }
    }
    "reject invalid input" in {
      val c = Controller(Nil)
      List("", "X", "r", "R3", "R''", "RU", " R", "help").foreach { s =>
        withClue(s"'$s': ") { c.isValidMove(s) shouldBe false }
      }
    }
  }

  // ---------- isValidSequence ----------

  "isValidSequence" should {
    val c = Controller(Nil)

    "accept a single move" in {
      c.isValidSequence("R") shouldBe true
    }
    "accept several moves" in {
      c.isValidSequence("R U R' U'") shouldBe true
      c.isValidSequence("F2 B' L D2") shouldBe true
    }
    "accept extra spaces" in {
      c.isValidSequence("  R   U  ") shouldBe true
    }
    "reject an empty string" in {
      c.isValidSequence("") shouldBe false
    }
    "reject only spaces" in {
      c.isValidSequence("    ") shouldBe false
    }
    "reject if any move is invalid" in {
      c.isValidSequence("R X") shouldBe false
      c.isValidSequence("X R") shouldBe false
      c.isValidSequence("R U3 U") shouldBe false
    }
    "reject if all moves are invalid" in {
      c.isValidSequence("X Y") shouldBe false
    }
    "reject moves without spaces" in {
      c.isValidSequence("RU") shouldBe false
    }
  }

  // ---------- handleMove ----------

  "handleMove" should {
    "apply the move and update the state" in {
      val (_, c) = setup()
      c.handleMove(solved, Solved, m("R")) shouldBe (movedR, Playing(1))
    }
    "use the given cube" in {
      val (_, c) = setup()
      c.handleMove(movedR, Playing(1), m("U")) shouldBe (movedRU, Playing(2))
    }
    "detect a solved cube" in {
      val (_, c) = setup()
      c.handleMove(movedR, Playing(3), m("R'")) shouldBe (solved, Finished(4))
    }
    "notify exactly once with the new cube" in {
      val (o, c) = setup()
      c.handleMove(solved, Solved, m("R"))
      o.received shouldBe List(movedR)
    }
  }

  // ---------- handleSequence ----------

  "handleSequence" should {
    "apply all moves and count every one" in {
      val (_, c) = setup()
      c.handleSequence(solved, Solved, "R U") shouldBe (movedRU, Playing(2))
    }
    "keep counting from the current state" in {
      val (_, c) = setup()
      c.handleSequence(movedR, Playing(5), "U") shouldBe (movedRU, Playing(6))
    }
    "detect solved at the end" in {
      val (_, c) = setup()
      val scrambled = SequenceScramble("R U F' L2 D B' R2 U'").scramble(solved)
      c.handleSequence(scrambled, Playing(0), "U R2 B D' L2 F U' R'") shouldBe
        (solved, Finished(8))
    }
    "handle prime and double moves" in {
      val (_, c) = setup()
      c.handleSequence(solved, Solved, "R' U2") shouldBe
        (solved.applyMove(m("R'")).applyMove(m("U2")), Playing(2))
    }
    "ignore extra spaces" in {
      val (_, c) = setup()
      c.handleSequence(solved, Solved, "  R   U  ") shouldBe (movedRU, Playing(2))
    }
    "skip invalid moves" in {
      val (_, c) = setup()
      c.handleSequence(solved, Solved, "R X U") shouldBe (movedRU, Playing(2))
    }
    "change nothing for an empty sequence" in {
      val (_, c) = setup()
      c.handleSequence(movedR, Playing(1), "") shouldBe (movedR, Playing(1))
    }
    "notify exactly once with the final cube" in {
      val (o, c) = setup()
      c.handleSequence(solved, Solved, "R U")
      o.received shouldBe List(movedRU)
    }
    "notify once even for an empty sequence" in {
      val (o, c) = setup()
      c.handleSequence(movedR, Playing(1), "")
      o.received shouldBe List(movedR)
    }
  }

  // ---------- scramble ----------

  "scramble" should {
    "apply the strategy to the given cube" in {
      val (_, c) = setup()
      c.scramble(SequenceScramble("U"), movedR) shouldBe (movedRU, Playing(0))
    }
    "always start with Playing(0)" in {
      val (_, c) = setup()
      c.scramble(SequenceScramble("R"), solved)._2 shouldBe Playing(0)
    }
    "notify exactly once with the scrambled cube" in {
      val (o, c) = setup()
      c.scramble(SequenceScramble("R U"), solved)
      o.received shouldBe List(movedRU)
    }
    "work with RandomScramble" in {
      val (o, c) = setup()
      val (cube, state) = c.scramble(RandomScramble, solved)
      state shouldBe Playing(0)
      o.received shouldBe List(cube)
    }
  }

  // ---------- reset ----------

  "reset" should {
    "return the solved cube and Solved" in {
      val (_, c) = setup()
      c.reset() shouldBe (solved, Solved)
    }
    "notify exactly once with the solved cube" in {
      val (o, c) = setup()
      c.reset()
      o.received shouldBe List(solved)
    }
  }

  // ---------- undo ----------

  "undo" should {
    "restore the last snapshot" in {
      val (_, c) = setup()
      c.undo(movedR, Playing(1), List((solved, Solved))) shouldBe (solved, Solved, Nil)
    }
    "only remove the newest snapshot" in {
      val (_, c) = setup()
      val history = List((movedR, Playing(1)), (solved, Solved))
      c.undo(movedRU, Playing(2), history) shouldBe
        (movedR, Playing(1), List((solved, Solved)))
    }
    "notify exactly once with the restored cube" in {
      val (o, c) = setup()
      c.undo(movedR, Playing(1), List((solved, Solved)))
      o.received shouldBe List(solved)
    }
    "change nothing with empty history" in {
      val (_, c) = setup()
      c.undo(movedR, Playing(1), Nil) shouldBe (movedR, Playing(1), Nil)
    }
    "not notify with empty history" in {
      val (o, c) = setup()
      c.undo(movedR, Playing(1), Nil)
      o.received shouldBe Nil
    }
    "work several times in a row" in {
      val (_, c) = setup()
      val history = List((movedR, Playing(1)), (solved, Solved))
      val (c1, s1, h1) = c.undo(movedRU, Playing(2), history)
      val (c2, s2, h2) = c.undo(c1, s1, h1)
      (c2, s2, h2) shouldBe (solved, Solved, Nil)
    }
  }
