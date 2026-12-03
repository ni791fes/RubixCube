package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers

class Vec2Spec extends AnyWordSpec with Matchers:

  val v1 = Vec2(1, 2)
  val v2 = Vec2(4, -6)

  "Vec2" should {
    "store x and y" in {
      v1.x shouldBe 1.0
      v1.y shouldBe 2.0
    }
    "add component wise" in {
      v1 + v2 shouldBe Vec2(5, -4)
      v2 + v1 shouldBe Vec2(5, -4)
    }
    "subtract component wise" in {
      v1 - v2 shouldBe Vec2(-3, 8)
      v2 - v1 shouldBe Vec2(3, -8)
    }
    "scale by a number" in {
      v1 * 3 shouldBe Vec2(3, 6)
      v1 * -1 shouldBe Vec2(-1, -2)
      v1 * 0 shouldBe Vec2(0, 0)
      v1 * 0.5 shouldBe Vec2(0.5, 1)
    }
    "compute the length" in {
      Vec2(3, 4).length shouldBe 5.0
      Vec2(-6, 8).length shouldBe 10.0
      Vec2(0, -2).length shouldBe 2.0
      Vec2(0, 0).length shouldBe 0.0
    }
    "normalize to length 1 in the same direction" in {
      val n = Vec2(3, 4).normalized
      n.x shouldBe (0.6 +- 1e-12)
      n.y shouldBe (0.8 +- 1e-12)
      Vec2(0, -5).normalized shouldBe Vec2(0, -1)
      Vec2(7, 0).normalized shouldBe Vec2(1, 0)
      v2.normalized.length shouldBe (1.0 +- 1e-12)
    }
    "not change the original vector" in {
      val v = Vec2(1, 2)
      v + Vec2(5, 5)
      v * 3
      v.normalized
      v shouldBe Vec2(1, 2)
    }
  }
