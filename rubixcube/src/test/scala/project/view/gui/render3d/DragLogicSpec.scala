package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class DragLogicSpec extends AnyWordSpec with Matchers:

  val cam   = Camera.default
  val up    = Vec2(0, 1)
  val down  = Vec2(0, -1)
  val right = Vec2(1, 0)
  val left  = Vec2(-1, 0)
  val front = Vec3(0, 0, 1)
  val top   = Vec3(0, 1, 0)
  val side  = Vec3(1, 0, 0)

  def m(s: String): Option[Move] = Move.fromString(s)

  "DragLogic" should {
    "need at least 10 pixels" in {
      DragLogic.minDrag shouldBe 10.0
    }
  }

  "faceFor" should {
    "find every face by its normal" in {
      Face.values.foreach(f => DragLogic.faceFor(Cubies.faceNormal(f)) shouldBe Some(f))
    }
    "return None for other directions" in {
      DragLogic.faceFor(Vec3(1, 1, 0)) shouldBe None
      DragLogic.faceFor(Vec3(0, 0, 0)) shouldBe None
      DragLogic.faceFor(Vec3(2, 0, 0)) shouldBe None
    }
  }

  "Dragging on the front face" should {
    "turn R when the right column goes up" in {
      DragLogic.moveFor(Vec3(1, 0, 1), front, up * 30, cam) shouldBe m("R")
    }
    "turn R' when the right column goes down" in {
      DragLogic.moveFor(Vec3(1, 0, 1), front, down * 30, cam) shouldBe m("R'")
    }
    "turn L' when the left column goes up" in {
      DragLogic.moveFor(Vec3(-1, 0, 1), front, up * 30, cam) shouldBe m("L'")
    }
    "turn L when the left column goes down" in {
      DragLogic.moveFor(Vec3(-1, -1, 1), front, down * 30, cam) shouldBe m("L")
    }
    "turn U' when the top row goes right" in {
      DragLogic.moveFor(Vec3(0, 1, 1), front, right * 30, cam) shouldBe m("U'")
    }
    "turn U when the top row goes left" in {
      DragLogic.moveFor(Vec3(0, 1, 1), front, left * 30, cam) shouldBe m("U")
    }
    "turn D when the bottom row goes right" in {
      DragLogic.moveFor(Vec3(0, -1, 1), front, right * 30, cam) shouldBe m("D")
    }
    "do nothing in the middle layer" in {
      DragLogic.moveFor(Vec3(0, 0, 1), front, up * 30, cam) shouldBe None
      DragLogic.moveFor(Vec3(0, 0, 1), front, right * 30, cam) shouldBe None
      DragLogic.moveFor(Vec3(0, -1, 1), front, up * 30, cam) shouldBe None
    }
    "do nothing without a drag" in {
      DragLogic.moveFor(Vec3(1, 0, 1), front, Vec2(0, 0), cam) shouldBe None
    }
    "use the stronger direction for diagonal drags" in {
      DragLogic.moveFor(Vec3(1, 1, 1), front, Vec2(3, 30), cam) shouldBe m("R")
      DragLogic.moveFor(Vec3(1, 1, 1), front, Vec2(30, 3), cam) shouldBe m("U'")
    }
    "not depend on the drag length" in {
      DragLogic.moveFor(Vec3(1, 0, 1), front, up * 12, cam) shouldBe
        DragLogic.moveFor(Vec3(1, 0, 1), front, up * 300, cam)
    }
  }

  "Dragging on the top face" should {
    "turn F when the front row goes right" in {
      DragLogic.moveFor(Vec3(0, 1, 1), top, Vec2(1, -0.3) * 30, cam) shouldBe m("F")
    }
    "turn F' when the front row goes left" in {
      DragLogic.moveFor(Vec3(0, 1, 1), top, Vec2(-1, 0.3) * 30, cam) shouldBe m("F'")
    }
  }

  "Dragging on the right face" should {
    "turn F when the front column goes down" in {
      DragLogic.moveFor(Vec3(1, 0, 1), side, down * 30, cam) shouldBe m("F")
    }
    "turn F' when the front column goes up" in {
      DragLogic.moveFor(Vec3(1, 0, 1), side, up * 30, cam) shouldBe m("F'")
    }
  }

  "The same drag from the other side" should {
    "give the matching move for the back face" in {
      val back = Camera(3 * math.Pi / 4, math.Pi / 6)
      DragLogic.moveFor(Vec3(-1, 0, -1), Vec3(0, 0, -1), up * 30, back) shouldBe m("L")
    }
  }

  "Unusual input" should {
    "ignore a face direction that points straight at the camera" in {
      // sticker center at (0,0,0): its z direction is the viewing direction of
      // Camera(0, 0), so it is skipped. Only y is left: dragging up turns
      // around z, and the sticker is in the middle z layer -> no move
      DragLogic.moveFor(Vec3(-0.5, 0, 0), Vec3(1, 0, 0), up * 30, Camera(0, 0)) shouldBe None
    }
    "use the other face direction if one is skipped" in {
      // center (0,0,1): moving the sticker up turns around +z in the front layer
      DragLogic.moveFor(Vec3(-0.5, 0, 1), Vec3(1, 0, 0), up * 30, Camera(0, 0)) shouldBe m("F'")
    }
    "return None for a normal that is not along an axis" in {
      DragLogic.moveFor(Vec3(1, 1, 1), Vec3(1, 1, 1).normalized, up * 30, cam) shouldBe None
    }
  }
