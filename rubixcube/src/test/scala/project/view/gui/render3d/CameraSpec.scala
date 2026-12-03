package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers

class CameraSpec extends AnyWordSpec with Matchers:

  val eps = 1e-9
  val straight = Camera(0, 0)

  def near(a: Vec3, b: Vec3): Unit =
    a.x shouldBe (b.x +- eps)
    a.y shouldBe (b.y +- eps)
    a.z shouldBe (b.z +- eps)

  "Camera" should {
    "have the exact constants" in {
      Camera.distance shouldBe 10.0
      Camera.focal shouldBe 4.0
      Camera.sensitivity shouldBe 0.01
      Camera.maxPitch shouldBe 1.5
      Camera.position shouldBe Vec3(0, 0, 10)
    }
    "look at the U-F-R corner by default" in {
      Camera.default shouldBe Camera(-math.Pi / 4, math.Pi / 6)
    }
  }

  "toCamera" should {
    "not change anything without yaw and pitch" in {
      near(straight.toCamera(Vec3(1, 2, 3)), Vec3(1, 2, 3))
    }
    "turn x to -z with yaw 90 degrees" in {
      near(Camera(math.Pi / 2, 0).toCamera(Vec3(1, 0, 0)), Vec3(0, 0, -1))
    }
    "turn z to x with yaw 90 degrees" in {
      near(Camera(math.Pi / 2, 0).toCamera(Vec3(0, 0, 1)), Vec3(1, 0, 0))
    }
    "turn y to z with pitch 90 degrees" in {
      near(Camera(0, math.Pi / 2).toCamera(Vec3(0, 1, 0)), Vec3(0, 0, 1))
    }
    "turn z to -y with pitch 90 degrees" in {
      near(Camera(0, math.Pi / 2).toCamera(Vec3(0, 0, 1)), Vec3(0, -1, 0))
    }
    "apply yaw first, then pitch" in {
      // yaw 90: x -> -z, then pitch 90: -z -> y
      near(Camera(math.Pi / 2, math.Pi / 2).toCamera(Vec3(1, 0, 0)), Vec3(0, 1, 0))
    }
    "keep lengths" in {
      Camera.default.toCamera(Vec3(1, 2, 3)).length shouldBe (Vec3(1, 2, 3).length +- eps)
    }
    "put the U-F-R corner straight in front by default" in {
      val c = Camera.default.toCamera(Vec3(1, 0, 1))
      c.x shouldBe (0.0 +- eps)
    }
  }

  "project" should {
    "put the center in the middle" in {
      straight.project(Vec3(0, 0, 0)) shouldBe Vec2(0, 0)
    }
    "scale with focal / distance" in {
      val p = straight.project(Vec3(1, 2, 0))
      p.x shouldBe (0.4 +- eps)
      p.y shouldBe (0.8 +- eps)
    }
    "make nearer points bigger (perspective)" in {
      straight.project(Vec3(1, 0, 1)).x shouldBe (4.0 / 9.0 +- eps)
      straight.project(Vec3(1, 0, -1)).x shouldBe (4.0 / 11.0 +- eps)
    }
    "keep y up" in {
      straight.project(Vec3(0, 1, 0)).y should be > 0.0
    }
    "show red right and green left by default" in {
      Camera.default.project(Vec3(1.5, 0, 0)).x should be > 0.0
      Camera.default.project(Vec3(0, 0, 1.5)).x should be < 0.0
    }
  }

  "sees" should {
    "see the front face, not the back face" in {
      straight.sees(Vec3(0, 0, 1.5), Vec3(0, 0, 1)) shouldBe true
      straight.sees(Vec3(0, 0, -1.5), Vec3(0, 0, -1)) shouldBe false
    }
    "not see a face that is exactly edge on" in {
      // the camera looks along the face: normal and view direction are perpendicular
      straight.sees(Vec3(0, 0, 0), Vec3(0, 1, 0)) shouldBe false
      straight.sees(Vec3(0, 0, 0), Vec3(1, 0, 0)) shouldBe false
    }
    "not see a face that points away even if it is in front" in {
      straight.sees(Vec3(0, 0, 1.5), Vec3(0, 0, -1)) shouldBe false
    }
    "see U, F and R by default but not D, B and L" in {
      val cam = Camera.default
      cam.sees(Vec3(0, 1.5, 0), Vec3(0, 1, 0)) shouldBe true
      cam.sees(Vec3(0, 0, 1.5), Vec3(0, 0, 1)) shouldBe true
      cam.sees(Vec3(1.5, 0, 0), Vec3(1, 0, 0)) shouldBe true
      cam.sees(Vec3(0, -1.5, 0), Vec3(0, -1, 0)) shouldBe false
      cam.sees(Vec3(0, 0, -1.5), Vec3(0, 0, -1)) shouldBe false
      cam.sees(Vec3(-1.5, 0, 0), Vec3(-1, 0, 0)) shouldBe false
    }
    "see a side face from the side, thanks to perspective" in {
      // from straight ahead, the right side of the cube is not visible
      straight.sees(Vec3(1.5, 0, 0), Vec3(1, 0, 0)) shouldBe false
      // but a face off to the right that points left is
      straight.sees(Vec3(3, 0, 0), Vec3(-1, 0, 0)) shouldBe true
    }
  }

  "rotatedBy" should {
    "change yaw with dx" in {
      Camera(0, 0).rotatedBy(10, 0).yaw shouldBe (0.1 +- eps)
      Camera(0, 0).rotatedBy(-20, 0).yaw shouldBe (-0.2 +- eps)
      Camera(0, 0).rotatedBy(10, 0).pitch shouldBe 0.0
    }
    "change pitch with dy" in {
      Camera(0, 0).rotatedBy(0, 30).pitch shouldBe (0.3 +- eps)
      Camera(0, 0).rotatedBy(0, 30).yaw shouldBe 0.0
      Camera(0, 0).rotatedBy(0, -30).pitch shouldBe (-0.3 +- eps)
    }
    "keep the pitch inside the limits" in {
      Camera(0, 1.4).rotatedBy(0, 100).pitch shouldBe 1.5
      Camera(0, -1.4).rotatedBy(0, -100).pitch shouldBe -1.5
    }
    "not limit the yaw" in {
      Camera(0, 0).rotatedBy(1000, 0).yaw shouldBe (10.0 +- eps)
    }
    "not change the original camera" in {
      val c = Camera(0.2, 0.3)
      c.rotatedBy(50, 50)
      c shouldBe Camera(0.2, 0.3)
    }
  }
