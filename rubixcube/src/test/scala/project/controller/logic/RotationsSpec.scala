package project.controller.logic

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class RotationSpec extends AnyWordSpec with Matchers:

  val W = Color.White
  val Y = Color.Yellow
  val G = Color.Green
  val B = Color.Blue
  val R = Color.Red
  val O = Color.Orange

  val solved = Cube.solvedCube

  def applySeq(cube: Cube, moves: String): Cube =
    moves.split(" ").toList
      .flatMap(Move.fromString)
      .foldLeft(cube)((c, m) => c.applyMove(m))

  val mixed = applySeq(solved, "R U F' L2 D B' R2 U'")

  def faces(c: Cube): List[List[List[Color]]] = List(c.w, c.y, c.g, c.b, c.r, c.o)

  // name, rotation, the face it turns, its opposite face
  val rotations: List[(String, Cube => Cube, Cube => List[List[Color]], Cube => List[List[Color]])] = List(
    ("U", rotationU, _.w, _.y),
    ("D", rotationD, _.y, _.w),
    ("F", rotationF, _.g, _.b),
    ("B", rotationB, _.b, _.g),
    ("L", rotationL, _.o, _.r),
    ("R", rotationR, _.r, _.o)
  )

  // ---------- rotateClockwise ----------

  "rotateClockwise" should {
    "rotate a 3x3 face exactly" in {
      val face = List(
        List(W, Y, G),
        List(B, R, O),
        List(G, W, Y))
      rotateClockwise(face) shouldBe List(
        List(G, B, W),
        List(W, R, Y),
        List(Y, O, G))
    }
    "keep the center" in {
      val face = List(List(W, Y, G), List(B, R, O), List(G, W, Y))
      rotateClockwise(face)(1)(1) shouldBe R
    }
    "move the top left corner to the top right" in {
      val face = List(List(R, W, W), List(W, W, W), List(W, W, W))
      rotateClockwise(face) shouldBe List(List(W, W, R), List(W, W, W), List(W, W, W))
    }
    "move the top row to the right column" in {
      val face = List(List(R, G, B), List(W, W, W), List(W, W, W))
      rotateClockwise(face).map(_.last) shouldBe List(R, G, B)
    }
    "rotate a non square face (2x3 -> 3x2)" in {
      val face = List(List(W, Y, G), List(B, R, O))
      rotateClockwise(face) shouldBe List(List(B, W), List(R, Y), List(O, G))
    }
    "return to the start after four rotations" in {
      val face = List(List(W, Y, G), List(B, R, O), List(G, W, Y))
      (1 to 4).foldLeft(face)((f, _) => rotateClockwise(f)) shouldBe face
    }
    "not return to the start after two rotations" in {
      val face = List(List(W, Y, G), List(B, R, O), List(G, W, Y))
      rotateClockwise(rotateClockwise(face)) should not be face
    }
    "not change a uniform face" in {
      val face = List.fill(3)(List.fill(3)(R))
      rotateClockwise(face) shouldBe face
    }
    "return Nil for an empty face" in {
      rotateClockwise(Nil) shouldBe Nil
    }
  }

  // ---------- every rotation ----------

  rotations.foreach { (name, rot, ownFace, oppositeFace) =>

    s"rotation$name" should {

      "return to the start after 4 turns (solved)" in {
        (1 to 4).foldLeft(solved)((c, _) => rot(c)) shouldBe solved
      }
      "return to the start after 4 turns (mixed)" in {
        (1 to 4).foldLeft(mixed)((c, _) => rot(c)) shouldBe mixed
      }
      "not return to the start after 1, 2 or 3 turns" in {
        rot(mixed) should not be mixed
        rot(rot(mixed)) should not be mixed
        rot(rot(rot(mixed))) should not be mixed
      }
      "rotate its own face clockwise" in {
        ownFace(rot(mixed)) shouldBe rotateClockwise(ownFace(mixed))
      }
      "not touch the opposite face" in {
        oppositeFace(rot(mixed)) shouldBe oppositeFace(mixed)
      }
      "keep all center stickers" in {
        faces(rot(mixed)).map(_(1)(1)) shouldBe faces(mixed).map(_(1)(1))
      }
      "keep 9 stickers of every color" in {
        Color.values.foreach { color =>
          faces(rot(mixed)).flatten.flatten.count(_ == color) shouldBe 9
        }
      }
      "keep every face 3x3" in {
        faces(rot(mixed)).foreach { face =>
          face.length shouldBe 3
          face.foreach(_.length shouldBe 3)
        }
      }
      "change exactly 20 stickers on the solved cube or less" in {
        val before = faces(mixed).flatten.flatten
        val after  = faces(rot(mixed)).flatten.flatten
        before.zip(after).count((a, b) => a != b) should be <= 20
      }
    }
  }

  // ---------- real cube identities ----------

  "The sexy move (A B A' B') x6" should {
    val pairs = List("R" -> "U", "U" -> "F", "F" -> "R", "L" -> "D",
                     "D" -> "B", "B" -> "L", "R" -> "D", "U" -> "L",
                     "F" -> "L", "B" -> "R", "U" -> "B", "D" -> "F")
    pairs.foreach { (a, b) =>
      s"return to solved for $a/$b" in {
        applySeq(solved, List.fill(6)(s"$a $b $a' $b'").mkString(" ")) shouldBe solved
      }
    }
  }

  "Opposite faces" should {
    "commute" in {
      List("U" -> "D", "F" -> "B", "L" -> "R").foreach { (a, b) =>
        applySeq(mixed, s"$a $b") shouldBe applySeq(mixed, s"$b $a")
      }
    }
  }

  "Neighbour faces" should {
    "not commute" in {
      List("R" -> "U", "F" -> "L", "D" -> "B").foreach { (a, b) =>
        applySeq(mixed, s"$a $b") should not be applySeq(mixed, s"$b $a")
      }
    }
  }
