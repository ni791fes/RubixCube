package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers

class RotationSpec extends AnyWordSpec with Matchers:

  val eps = 1e-9
  val half = math.Pi / 2

  def near(a: Vec3, b: Vec3): Unit =
    a.x shouldBe (b.x +- eps)
    a.y shouldBe (b.y +- eps)
    a.z shouldBe (b.z +- eps)

  "Rotation.around" should {
    "turn x to y around z by +90 degrees (counter clockwise)" in {
      near(Rotation.around(Vec3(1, 0, 0), Vec3(0, 0, 1), half), Vec3(0, 1, 0))
    }
    "turn x to -y around z by -90 degrees (clockwise)" in {
      near(Rotation.around(Vec3(1, 0, 0), Vec3(0, 0, 1), -half), Vec3(0, -1, 0))
    }
    "turn y to z around x by +90 degrees" in {
      near(Rotation.around(Vec3(0, 1, 0), Vec3(1, 0, 0), half), Vec3(0, 0, 1))
    }
    "turn z to x around y by +90 degrees" in {
      near(Rotation.around(Vec3(0, 0, 1), Vec3(0, 1, 0), half), Vec3(1, 0, 0))
    }
    "flip a point by 180 degrees" in {
      near(Rotation.around(Vec3(1, 2, 0), Vec3(0, 0, 1), math.Pi), Vec3(-1, -2, 0))
    }
    "not move points on the axis" in {
      near(Rotation.around(Vec3(0, 0, 5), Vec3(0, 0, 1), 1.234), Vec3(0, 0, 5))
    }
    "keep the coordinate along the axis" in {
      Rotation.around(Vec3(1, 2, 3), Vec3(0, 0, 1), 0.7).z shouldBe (3.0 +- eps)
    }
    "do nothing for angle 0 and a full turn" in {
      near(Rotation.around(Vec3(1, 2, 3), Vec3(0, 1, 0), 0), Vec3(1, 2, 3))
      near(Rotation.around(Vec3(1, 2, 3), Vec3(0, 1, 0), 2 * math.Pi), Vec3(1, 2, 3))
    }
    "keep the length" in {
      Rotation.around(Vec3(1, 2, 3), Vec3(1, 0, 0), 0.9).length shouldBe (Vec3(1, 2, 3).length +- eps)
    }
    "be undone by the opposite angle" in {
      val p = Rotation.around(Vec3(1, -2, 3), Vec3(0, 1, 0), 0.8)
      near(Rotation.around(p, Vec3(0, 1, 0), -0.8), Vec3(1, -2, 3))
    }
    "rotate by 45 degrees exactly" in {
      val s = math.sqrt(0.5)
      near(Rotation.around(Vec3(1, 0, 0), Vec3(0, 0, 1), math.Pi / 4), Vec3(s, s, 0))
    }
  }
