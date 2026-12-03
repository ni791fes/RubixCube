package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers

class Vec3Spec extends AnyWordSpec with Matchers:

  val v1 = Vec3(1, 2, 3)
  val v2 = Vec3(4, -5, 6)

  "Vec3" should {
    "store x, y and z" in {
      v1.x shouldBe 1.0
      v1.y shouldBe 2.0
      v1.z shouldBe 3.0
    }
    "add component wise" in {
      v1 + v2 shouldBe Vec3(5, -3, 9)
      v2 + v1 shouldBe Vec3(5, -3, 9)
    }
    "subtract component wise" in {
      v1 - v2 shouldBe Vec3(-3, 7, -3)
      v2 - v1 shouldBe Vec3(3, -7, 3)
    }
    "scale by a number" in {
      v1 * 2 shouldBe Vec3(2, 4, 6)
      v1 * -1 shouldBe Vec3(-1, -2, -3)
      v1 * 0 shouldBe Vec3(0, 0, 0)
      v1 * 0.5 shouldBe Vec3(0.5, 1, 1.5)
    }
    "compute the dot product" in {
      v1.dot(v2) shouldBe 12.0
      v2.dot(v1) shouldBe 12.0
      Vec3(1, 0, 0).dot(Vec3(0, 1, 0)) shouldBe 0.0
      Vec3(2, 0, 0).dot(Vec3(3, 0, 0)) shouldBe 6.0
      Vec3(0, 2, 0).dot(Vec3(0, 3, 0)) shouldBe 6.0
      Vec3(0, 0, 2).dot(Vec3(0, 0, 3)) shouldBe 6.0
    }
    "compute the cross product" in {
      v1.cross(v2) shouldBe Vec3(27, 6, -13)
      Vec3(1, 0, 0).cross(Vec3(0, 1, 0)) shouldBe Vec3(0, 0, 1)
      Vec3(0, 1, 0).cross(Vec3(0, 0, 1)) shouldBe Vec3(1, 0, 0)
      Vec3(0, 0, 1).cross(Vec3(1, 0, 0)) shouldBe Vec3(0, 1, 0)
      Vec3(0, 1, 0).cross(Vec3(1, 0, 0)) shouldBe Vec3(0, 0, -1)
    }
    "give a cross product perpendicular to both" in {
      val c = v1.cross(v2)
      c.dot(v1) shouldBe 0.0
      c.dot(v2) shouldBe 0.0
    }
    "give zero as cross product of parallel vectors" in {
      v1.cross(v1 * 2) shouldBe Vec3(0, 0, 0)
    }
    "compute the length" in {
      Vec3(3, 4, 0).length shouldBe 5.0
      Vec3(0, 0, -2).length shouldBe 2.0
      Vec3(2, 3, 6).length shouldBe 7.0
      Vec3(0, 0, 0).length shouldBe 0.0
    }
    "normalize to length 1 in the same direction" in {
      val n = Vec3(3, 4, 0).normalized
      n.x shouldBe (0.6 +- 1e-12)
      n.y shouldBe (0.8 +- 1e-12)
      n.z shouldBe 0.0
      Vec3(0, 0, -5).normalized shouldBe Vec3(0, 0, -1)
      v1.normalized.length shouldBe (1.0 +- 1e-12)
    }
    "not change the original vector" in {
      val v = Vec3(1, 2, 3)
      v + Vec3(5, 5, 5)
      v * 3
      v.normalized
      v shouldBe Vec3(1, 2, 3)
    }
  }
