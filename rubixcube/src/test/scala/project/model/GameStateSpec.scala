package project.model

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers

class GameStateSpec extends AnyWordSpec with Matchers:

  def m(s: String): Move = Move.fromString(s).get

  val solved   = Cube.solvedCube
  val movedR   = solved.applyMove(m("R"))
  val movedRU  = movedR.applyMove(m("U"))

  // ---------- Solved ----------

  "Solved" when {
    "a move is made" should {
      "apply the move to the cube" in {
        Solved.onMove(solved, m("R"))._1 shouldBe movedR
      }
      "switch to Playing(1)" in {
        Solved.onMove(solved, m("R"))._2 shouldBe Playing(1)
      }
      "return exactly the pair" in {
        Solved.onMove(solved, m("R")) shouldBe (movedR, Playing(1))
      }
      "use the given cube and not always the solved one" in {
        Solved.onMove(movedR, m("U")) shouldBe (movedRU, Playing(1))
      }
      "switch to Playing(1) for every kind of turn" in {
        Solved.onMove(solved, m("R'"))._2 shouldBe Playing(1)
        Solved.onMove(solved, m("R2"))._2 shouldBe Playing(1)
      }
    }
    "asked for its status" should {
      "return the exact message" in {
        Solved.statusMessage shouldBe "Cube is solved. Type 'scramble' to start."
      }
    }
  }

  // ---------- Playing ----------

  "Playing" when {
    "a move does not solve the cube" should {
      "apply the move" in {
        Playing(1).onMove(movedR, m("U"))._1 shouldBe movedRU
      }
      "increase the counter by exactly one" in {
        Playing(1).onMove(movedR, m("U"))._2 shouldBe Playing(2)
        Playing(7).onMove(movedR, m("U"))._2 shouldBe Playing(8)
      }
      "start counting from 0" in {
        Playing(0).onMove(movedR, m("U"))._2 shouldBe Playing(1)
      }
      "stay Playing even from a solved cube" in {
        Playing(3).onMove(solved, m("R")) shouldBe (movedR, Playing(4))
      }
    }

    "a move solves the cube" should {
      "apply the move" in {
        Playing(1).onMove(movedR, m("R'"))._1 shouldBe solved
      }
      "switch to Finished with counter + 1" in {
        Playing(1).onMove(movedR, m("R'"))._2 shouldBe Finished(2)
        Playing(9).onMove(movedR, m("R'"))._2 shouldBe Finished(10)
      }
      "switch to Finished(1) from Playing(0)" in {
        Playing(0).onMove(movedR, m("R'")) shouldBe (solved, Finished(1))
      }
      "detect solved with a double move" in {
        val movedR2 = solved.applyMove(m("R2"))
        Playing(4).onMove(movedR2, m("R2")) shouldBe (solved, Finished(5))
      }
      "not stay Playing" in {
        Playing(1).onMove(movedR, m("R'"))._2 should not be a[Playing]
      }
    }

    "asked for its status" should {
      "show the exact move count" in {
        Playing(0).statusMessage  shouldBe "Moves: 0"
        Playing(1).statusMessage  shouldBe "Moves: 1"
        Playing(42).statusMessage shouldBe "Moves: 42"
      }
    }

    "compared" should {
      "be equal for the same count" in {
        Playing(3) shouldBe Playing(3)
      }
      "differ for different counts" in {
        Playing(3) should not be Playing(4)
      }
      "keep its move count" in {
        Playing(5).moveCount shouldBe 5
      }
    }
  }

  // ---------- Finished ----------

  "Finished" when {
    "a move is made" should {
      "apply the move" in {
        Finished(5).onMove(solved, m("R"))._1 shouldBe movedR
      }
      "switch to Playing(1) and reset the counter" in {
        Finished(5).onMove(solved, m("R"))._2 shouldBe Playing(1)
        Finished(99).onMove(solved, m("U"))._2 shouldBe Playing(1)
      }
      "use the given cube" in {
        Finished(2).onMove(movedR, m("U")) shouldBe (movedRU, Playing(1))
      }
    }
    "asked for its status" should {
      "show the exact move count" in {
        Finished(1).statusMessage  shouldBe "Solved in 1 moves!"
        Finished(17).statusMessage shouldBe "Solved in 17 moves!"
      }
    }
    "compared" should {
      "differ from Playing with the same count" in {
        Finished(3) should not be Playing(3)
      }
      "keep its move count" in {
        Finished(8).moveCount shouldBe 8
      }
    }
  }

  // ---------- full game ----------

  "A full game" should {
    "go Solved -> Playing -> Finished -> Playing" in {
      val (c1, s1) = Solved.onMove(solved, m("R"))
      s1 shouldBe Playing(1)
      val (c2, s2) = s1.onMove(c1, m("U"))
      s2 shouldBe Playing(2)
      val (c3, s3) = s2.onMove(c2, m("U'"))
      s3 shouldBe Playing(3)
      val (c4, s4) = s3.onMove(c3, m("R'"))
      (c4, s4) shouldBe (solved, Finished(4))
      val (_, s5) = s4.onMove(c4, m("F"))
      s5 shouldBe Playing(1)
    }
    "reach Finished(24) after the sexy move six times from Playing(0)" in {
      val moves = List.fill(6)(List("R", "U", "R'", "U'")).flatten.map(m)
      val start = solved.applyMove(m("F")).applyMove(m("F'"))   // still solved
      val (_, state) = moves.foldLeft((start, Playing(0): GameState)) {
        case ((c, s), move) => s.onMove(c, move)
      }
      state shouldBe Finished(24)
    }
  }

  // ---------- Snapshot ----------

  "Snapshot" should {
    "hold a cube and a state" in {
      val snap: Snapshot = (movedR, Playing(1))
      snap._1 shouldBe movedR
      snap._2 shouldBe Playing(1)
    }
  }
