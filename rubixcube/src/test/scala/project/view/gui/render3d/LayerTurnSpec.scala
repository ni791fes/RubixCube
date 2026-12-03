package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class LayerTurnSpec extends AnyWordSpec with Matchers:

  val eps = 1e-9
  def m(s: String): Move = Move.fromString(s).get

  def key(v: Vec3): (Long, Long, Long) = (math.round(v.x), math.round(v.y), math.round(v.z))

  // colors of the cube after turning one layer by angle (only full quarter turns)
  def turnedColors(cube: Cube, face: Face, angle: Double): Map[((Long, Long, Long), (Long, Long, Long)), Color] =
    Cubies.build(cube).flatMap { c =>
      c.faces.flatMap { f =>
        f.color.map { color =>
          val (p, n) =
            if Cubies.inLayer(c.position, face) then
              val axis = Cubies.faceNormal(face)
              (Rotation.around(c.position, axis, angle), Rotation.around(f.normal, axis, angle))
            else (c.position, f.normal)
          (key(p), key(n)) -> color
        }
      }
    }.toMap

  def colors(cube: Cube) = turnedColors(cube, Face.U, 0)

  "fullAngle" should {
    "be -90 degrees for clockwise" in {
      LayerTurn.fullAngle(m("R")) shouldBe -math.Pi / 2
    }
    "be -180 degrees for double" in {
      LayerTurn.fullAngle(m("R2")) shouldBe -math.Pi
    }
    "be +90 degrees for counter clockwise" in {
      LayerTurn.fullAngle(m("R'")) shouldBe math.Pi / 2
    }
  }

  "ease" should {
    "start at 0 and end at 1" in {
      LayerTurn.ease(0) shouldBe 0.0
      LayerTurn.ease(1) shouldBe 1.0
    }
    "be 0.5 in the middle" in {
      LayerTurn.ease(0.5) shouldBe 0.5
    }
    "be slow at the start and the end" in {
      LayerTurn.ease(0.1) should be < 0.1
      LayerTurn.ease(0.9) should be > 0.9
    }
    "follow 3t^2 - 2t^3" in {
      LayerTurn.ease(0.25) shouldBe (0.15625 +- eps)
    }
    "stay between 0 and 1" in {
      LayerTurn.ease(-1) shouldBe 0.0
      LayerTurn.ease(2) shouldBe 1.0
    }
    "always grow" in {
      val values = (0 to 20).map(i => LayerTurn.ease(i / 20.0))
      values.zip(values.tail).foreach((a, b) => b should be >= a)
    }
  }

  "at" should {
    "turn the face of the move" in {
      LayerTurn.at(m("F"), 0.5).face shouldBe Face.F
    }
    "start at angle 0" in {
      LayerTurn.at(m("R"), 0).angle shouldBe 0.0
    }
    "end at the full angle" in {
      LayerTurn.at(m("R'"), 1).angle shouldBe math.Pi / 2
      LayerTurn.at(m("U2"), 1).angle shouldBe -math.Pi
    }
    "be half way in the middle" in {
      LayerTurn.at(m("R"), 0.5).angle shouldBe -math.Pi / 4
    }
  }

  // the most important test: the animation ends exactly where the model is after the move
  "A finished layer turn" should {
    val start = SequenceScramble("R U F' L2 D B' R2 U'").scramble(Cube.solvedCube)
    for
      face   <- List("U", "D", "F", "B", "L", "R")
      suffix <- List("", "'", "2")
    do
      val move = face + suffix
      s"look exactly like the cube after $move" in {
        val mv = m(move)
        turnedColors(start, mv.face, LayerTurn.fullAngle(mv)) shouldBe colors(start.applyMove(mv))
      }
  }

  "A turn in the wrong direction" should {
    "not look like the cube after the move" in {
      val start = Cube.solvedCube
      turnedColors(start, Face.R, math.Pi / 2) should not be colors(start.applyMove(m("R")))
    }
  }
