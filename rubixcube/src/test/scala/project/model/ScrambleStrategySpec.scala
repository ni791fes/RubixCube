package project.model

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import scala.util.Random

class ScrambleStrategySpec extends AnyWordSpec with Matchers:

  val solved = Cube.solvedCube

  def m(s: String): Move = Move.fromString(s).get

  def applyAll(cube: Cube, moves: String*): Cube =
    moves.foldLeft(cube)((c, s) => c.applyMove(m(s)))

  val moved = applyAll(solved, "R", "U")

  // ---------- RandomScramble ----------

  "RandomScramble.moves" should {
    "be exactly the 18 moves in this order" in {
      RandomScramble.moves shouldBe List(
        "U", "U'", "U2", "D", "D'", "D2", "F", "F'", "F2",
        "B", "B'", "B2", "L", "L'", "L2", "R", "R'", "R2")
    }
    "contain only valid moves" in {
      RandomScramble.moves.foreach { s =>
        withClue(s"$s: ") { Move.fromString(s) shouldBe defined }
      }
    }
    "contain no duplicates" in {
      RandomScramble.moves.distinct.length shouldBe 18
    }
    "cover every face with every turn" in {
      val parsed = RandomScramble.moves.flatMap(Move.fromString).toSet
      for
        face <- Face.values
        turn <- Turn.values
      do parsed should contain(Move(face, turn))
    }
  }

  "RandomScramble.length" should {
    "be 20" in {
      RandomScramble.length shouldBe 20
    }
  }

  "RandomScramble.scrambleWith" should {
    "apply exactly 20 moves picked by the random generator" in {
      val expectedRandom = Random(42)
      val picked = List.fill(20)(RandomScramble.moves(expectedRandom.nextInt(18)))
      RandomScramble.scrambleWith(solved, Random(42)) shouldBe applyAll(solved, picked*)
    }
    "be reproducible with the same seed" in {
      RandomScramble.scrambleWith(solved, Random(7)) shouldBe
        RandomScramble.scrambleWith(solved, Random(7))
    }
    "start from the given cube" in {
      val expectedRandom = Random(3)
      val picked = List.fill(20)(RandomScramble.moves(expectedRandom.nextInt(18)))
      RandomScramble.scrambleWith(moved, Random(3)) shouldBe applyAll(moved, picked*)
    }
    "not apply only 19 moves" in {
      val expectedRandom = Random(42)
      val picked19 = List.fill(19)(RandomScramble.moves(expectedRandom.nextInt(18)))
      RandomScramble.scrambleWith(solved, Random(42)) should not be applyAll(solved, picked19*)
    }
  }

  "RandomScramble.scramble" should {
    "change the cube" in {
      RandomScramble.scramble(solved) should not be solved
    }
    "be a ScrambleStrategy" in {
      RandomScramble shouldBe a[ScrambleStrategy]
    }
  }

  // ---------- SequenceScramble ----------

  "SequenceScramble" should {
    "apply a single move" in {
      SequenceScramble("R").scramble(solved) shouldBe applyAll(solved, "R")
    }
    "apply every kind of turn" in {
      SequenceScramble("R' U2 F").scramble(solved) shouldBe applyAll(solved, "R'", "U2", "F")
    }
    "apply moves in the given order" in {
      SequenceScramble("R U").scramble(solved) shouldBe applyAll(solved, "R", "U")
      SequenceScramble("R U").scramble(solved) should not be applyAll(solved, "U", "R")
    }
    "start from the given cube" in {
      SequenceScramble("F").scramble(moved) shouldBe applyAll(moved, "F")
    }
    "return the cube unchanged for an empty sequence" in {
      SequenceScramble("").scramble(moved) shouldBe moved
    }
    "ignore extra spaces" in {
      SequenceScramble("  R   U  ").scramble(solved) shouldBe applyAll(solved, "R", "U")
    }
    "skip invalid moves" in {
      SequenceScramble("R X U3 U").scramble(solved) shouldBe applyAll(solved, "R", "U")
    }
    "return the cube unchanged if all moves are invalid" in {
      SequenceScramble("X Y Z").scramble(moved) shouldBe moved
    }
    "not split prime moves into separate characters" in {
      SequenceScramble("R'").scramble(solved) shouldBe applyAll(solved, "R'")
      SequenceScramble("R'").scramble(solved) should not be applyAll(solved, "R")
    }
    "be undone by the inverse sequence" in {
      val scrambled = SequenceScramble("R U F' L2 D B' R2 U'").scramble(solved)
      SequenceScramble("U R2 B D' L2 F U' R'").scramble(scrambled) shouldBe solved
    }
    "return to solved after the sexy move six times" in {
      SequenceScramble(List.fill(6)("R U R' U'").mkString(" ")).scramble(solved) shouldBe solved
    }
    "keep the sequence" in {
      SequenceScramble("R U").sequence shouldBe "R U"
    }
    "be a ScrambleStrategy" in {
      SequenceScramble("R") shouldBe a[ScrambleStrategy]
    }
  }
