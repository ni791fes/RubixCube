package project.model

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers

class MoveSpec extends AnyWordSpec with Matchers:

  // ---------- Turn ----------

  "Turn" should {
    "have times 1 for Clockwise" in {
      Turn.Clockwise.times shouldBe 1
    }
    "have times 2 for Double" in {
      Turn.Double.times shouldBe 2
    }
    "have times 3 for CounterClockwise" in {
      Turn.CounterClockwise.times shouldBe 3
    }
    "have exactly three values in this order" in {
      Turn.values.toList shouldBe List(Turn.Clockwise, Turn.Double, Turn.CounterClockwise)
    }
    "have different times for every value" in {
      Turn.values.map(_.times).toSet shouldBe Set(1, 2, 3)
    }
  }

  // ---------- Move ----------

  "Move" should {
    "store face and turn" in {
      val move = Move(Face.R, Turn.Double)
      move.face shouldBe Face.R
      move.turn shouldBe Turn.Double
    }
    "be equal for same face and turn" in {
      Move(Face.U, Turn.Clockwise) shouldBe Move(Face.U, Turn.Clockwise)
    }
    "differ for different face" in {
      Move(Face.U, Turn.Clockwise) should not be Move(Face.D, Turn.Clockwise)
    }
    "differ for different turn" in {
      Move(Face.U, Turn.Clockwise) should not be Move(Face.U, Turn.CounterClockwise)
    }
  }

  // ---------- fromString: valid ----------

  "Move.fromString" when {

    "given a single face letter" should {
      "return a clockwise move for every face" in {
        Move.fromString("F") shouldBe Some(Move(Face.F, Turn.Clockwise))
        Move.fromString("R") shouldBe Some(Move(Face.R, Turn.Clockwise))
        Move.fromString("U") shouldBe Some(Move(Face.U, Turn.Clockwise))
        Move.fromString("B") shouldBe Some(Move(Face.B, Turn.Clockwise))
        Move.fromString("L") shouldBe Some(Move(Face.L, Turn.Clockwise))
        Move.fromString("D") shouldBe Some(Move(Face.D, Turn.Clockwise))
      }
    }

    "given a prime move" should {
      "return a counter clockwise move for every face" in {
        Move.fromString("F'") shouldBe Some(Move(Face.F, Turn.CounterClockwise))
        Move.fromString("R'") shouldBe Some(Move(Face.R, Turn.CounterClockwise))
        Move.fromString("U'") shouldBe Some(Move(Face.U, Turn.CounterClockwise))
        Move.fromString("B'") shouldBe Some(Move(Face.B, Turn.CounterClockwise))
        Move.fromString("L'") shouldBe Some(Move(Face.L, Turn.CounterClockwise))
        Move.fromString("D'") shouldBe Some(Move(Face.D, Turn.CounterClockwise))
      }
    }

    "given a double move" should {
      "return a double move for every face" in {
        Move.fromString("F2") shouldBe Some(Move(Face.F, Turn.Double))
        Move.fromString("R2") shouldBe Some(Move(Face.R, Turn.Double))
        Move.fromString("U2") shouldBe Some(Move(Face.U, Turn.Double))
        Move.fromString("B2") shouldBe Some(Move(Face.B, Turn.Double))
        Move.fromString("L2") shouldBe Some(Move(Face.L, Turn.Double))
        Move.fromString("D2") shouldBe Some(Move(Face.D, Turn.Double))
      }
    }

    "given all 18 valid moves" should {
      "return 18 different moves" in {
        val all = for
          face   <- List("F", "R", "U", "B", "L", "D")
          suffix <- List("", "'", "2")
        yield Move.fromString(face + suffix)
        all.flatten.distinct.length shouldBe 18
      }
      "cover every face and turn combination" in {
        val all = (for
          face   <- List("F", "R", "U", "B", "L", "D")
          suffix <- List("", "'", "2")
        yield Move.fromString(face + suffix)).flatten.toSet
        for
          face <- Face.values
          turn <- Turn.values
        do all should contain(Move(face, turn))
      }
    }

    // ---------- fromString: invalid ----------

    "given an empty string" should {
      "return None" in {
        Move.fromString("") shouldBe None
      }
    }

    "given a wrong letter" should {
      "return None" in {
        Move.fromString("X") shouldBe None
        Move.fromString("A") shouldBe None
        Move.fromString("M") shouldBe None
        Move.fromString("X'") shouldBe None
        Move.fromString("X2") shouldBe None
      }
    }

    "given a lowercase face" should {
      "return None" in {
        Move.fromString("r")  shouldBe None
        Move.fromString("u'") shouldBe None
        Move.fromString("f2") shouldBe None
      }
    }

    "given a wrong suffix" should {
      "return None" in {
        Move.fromString("R3")  shouldBe None
        Move.fromString("R1")  shouldBe None
        Move.fromString("R0")  shouldBe None
        Move.fromString("R\"") shouldBe None
        Move.fromString("R`")  shouldBe None
      }
    }

    "given too many suffixes" should {
      "return None" in {
        Move.fromString("R''") shouldBe None
        Move.fromString("R22") shouldBe None
        Move.fromString("R2'") shouldBe None
        Move.fromString("R'2") shouldBe None
      }
    }

    "given two faces" should {
      "return None" in {
        Move.fromString("RR") shouldBe None
        Move.fromString("RU") shouldBe None
        Move.fromString("R U") shouldBe None
      }
    }

    "given only a suffix" should {
      "return None" in {
        Move.fromString("'") shouldBe None
        Move.fromString("2") shouldBe None
      }
    }

    "given a suffix before the face" should {
      "return None" in {
        Move.fromString("2R") shouldBe None
        Move.fromString("'R") shouldBe None
      }
    }

    "given surrounding spaces" should {
      "return None" in {
        Move.fromString(" R")  shouldBe None
        Move.fromString("R ")  shouldBe None
        Move.fromString(" R' ") shouldBe None
      }
    }

    "given a command" should {
      "return None" in {
        Move.fromString("q") shouldBe None
        Move.fromString("help") shouldBe None
        Move.fromString("undo") shouldBe None
        Move.fromString("scramble") shouldBe None
      }
    }
  }
