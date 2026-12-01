package project.model

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.controller.logic.*

class CubeSpec extends AnyWordSpec with Matchers:

  val solved = Cube.solvedCube
  val start  = Cube.scrambledCube   // non-uniform, so every rotation is visible

  def faces(c: Cube): List[List[List[Color]]] = List(c.w, c.y, c.g, c.b, c.r, c.o)

  def uniform(color: Color): List[List[Color]] = List.fill(3)(List.fill(3)(color))

  def rotationFor(face: Face): Cube => Cube = face match
    case Face.U => rotationU
    case Face.D => rotationD
    case Face.F => rotationF
    case Face.B => rotationB
    case Face.L => rotationL
    case Face.R => rotationR

  // ---------- enums ----------

  "Color" should {
    "have exactly six values in this order" in {
      Color.values.toList shouldBe
        List(Color.Red, Color.Orange, Color.White, Color.Yellow, Color.Blue, Color.Green)
    }
  }

  "Face" should {
    "have exactly six values in this order" in {
      Face.values.toList shouldBe List(Face.D, Face.U, Face.B, Face.F, Face.L, Face.R)
    }
  }

  // ---------- solvedCube ----------

  "solvedCube" should {
    "have a white w face"   in { solved.w shouldBe uniform(Color.White) }
    "have a yellow y face"  in { solved.y shouldBe uniform(Color.Yellow) }
    "have a green g face"   in { solved.g shouldBe uniform(Color.Green) }
    "have a blue b face"    in { solved.b shouldBe uniform(Color.Blue) }
    "have a red r face"     in { solved.r shouldBe uniform(Color.Red) }
    "have an orange o face" in { solved.o shouldBe uniform(Color.Orange) }

    "have six 3x3 faces" in {
      faces(solved).foreach { face =>
        face.length shouldBe 3
        face.foreach(_.length shouldBe 3)
      }
    }
    "contain every color exactly 9 times" in {
      Color.values.foreach { color =>
        faces(solved).flatten.flatten.count(_ == color) shouldBe 9
      }
    }
    "be equal to itself" in {
      solved shouldBe Cube.solvedCube
    }
  }

  // ---------- scrambledCube ----------

  "scrambledCube" should {
    "have the correct center colors" in {
      start.w(1)(1) shouldBe Color.White
      start.y(1)(1) shouldBe Color.Yellow
      start.g(1)(1) shouldBe Color.Green
      start.b(1)(1) shouldBe Color.Blue
      start.r(1)(1) shouldBe Color.Red
      start.o(1)(1) shouldBe Color.Orange
    }
    "have six 3x3 faces" in {
      faces(start).foreach { face =>
        face.length shouldBe 3
        face.foreach(_.length shouldBe 3)
      }
    }
    "have the exact w face" in {
      start.w shouldBe List(
        List(Color.Red, Color.Blue, Color.Green),
        List(Color.Yellow, Color.White, Color.Orange),
        List(Color.Green, Color.Red, Color.Blue))
    }
    "have the exact o face" in {
      start.o shouldBe List(
        List(Color.White, Color.Yellow, Color.Red),
        List(Color.Green, Color.Orange, Color.Blue),
        List(Color.Red, Color.White, Color.Yellow))
    }
    "not be solved" in {
      start should not be solved
    }
  }

  // ---------- applyMove: correct rotation ----------

  "applyMove" when {

    "turning clockwise" should {
      Face.values.foreach { face =>
        s"call the rotation for $face exactly once" in {
          start.applyMove(Move(face, Turn.Clockwise)) shouldBe rotationFor(face)(start)
        }
      }
    }

    "turning double" should {
      Face.values.foreach { face =>
        s"call the rotation for $face exactly twice" in {
          val rot = rotationFor(face)
          start.applyMove(Move(face, Turn.Double)) shouldBe rot(rot(start))
        }
      }
    }

    "turning counter clockwise" should {
      Face.values.foreach { face =>
        s"call the rotation for $face exactly three times" in {
          val rot = rotationFor(face)
          start.applyMove(Move(face, Turn.CounterClockwise)) shouldBe rot(rot(rot(start)))
        }
      }
    }

    "turning different faces" should {
      "give different results for every face" in {
        Face.values.map(f => start.applyMove(Move(f, Turn.Clockwise))).toSet.size shouldBe 6
      }
      "give different results for every turn" in {
        Turn.values.map(t => start.applyMove(Move(Face.R, t))).toSet.size shouldBe 3
      }
    }

    // ---------- applyMove: cube properties ----------

    "applying a move and its inverse" should {
      Face.values.foreach { face =>
        s"return to the start for $face" in {
          start
            .applyMove(Move(face, Turn.Clockwise))
            .applyMove(Move(face, Turn.CounterClockwise)) shouldBe start
        }
      }
    }

    "applying a double move twice" should {
      Face.values.foreach { face =>
        s"return to the start for $face" in {
          start
            .applyMove(Move(face, Turn.Double))
            .applyMove(Move(face, Turn.Double)) shouldBe start
        }
      }
    }

    "applying any move" should {
      "change the cube" in {
        for
          face <- Face.values
          turn <- Turn.values
        do
          withClue(s"$face $turn: ") {
            start.applyMove(Move(face, turn)) should not be start
          }
      }
      "keep 9 stickers of every color on the solved cube" in {
        for
          face <- Face.values
          turn <- Turn.values
        do
          val after = solved.applyMove(Move(face, turn))
          Color.values.foreach { color =>
            faces(after).flatten.flatten.count(_ == color) shouldBe 9
          }
      }
      "keep the center stickers" in {
        for
          face <- Face.values
          turn <- Turn.values
        do
          val after = start.applyMove(Move(face, turn))
          faces(after).map(_(1)(1)) shouldBe faces(start).map(_(1)(1))
      }
      "not change the original cube" in {
        val before = start
        start.applyMove(Move(Face.R, Turn.Clockwise))
        start shouldBe before
      }
    }
  }
