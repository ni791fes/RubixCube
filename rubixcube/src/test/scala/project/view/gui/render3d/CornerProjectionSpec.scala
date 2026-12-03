package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers

class CornerProjectionSpec extends AnyWordSpec with Matchers:

  val eps = 1e-9

  def angleTo(p: Vec3): Double = math.acos(p.normalized.dot(CornerProjection.viewDir))

  "The view directions" should {
    "look at the U-F-R corner" in {
      CornerProjection.viewDir shouldBe Vec3(1, 1, 1).normalized
    }
    "have unit length" in {
      CornerProjection.viewDir.length shouldBe (1.0 +- eps)
      CornerProjection.screenRight.length shouldBe (1.0 +- eps)
      CornerProjection.screenUp.length shouldBe (1.0 +- eps)
    }
    "be perpendicular to each other" in {
      CornerProjection.screenRight.dot(CornerProjection.viewDir) shouldBe (0.0 +- eps)
      CornerProjection.screenUp.dot(CornerProjection.viewDir) shouldBe (0.0 +- eps)
      CornerProjection.screenRight.dot(CornerProjection.screenUp) shouldBe (0.0 +- eps)
    }
    "have screen up pointing up and screen right flat" in {
      CornerProjection.screenUp.y should be > 0.0
      CornerProjection.screenRight.y shouldBe (0.0 +- eps)
    }
    "have red (+x) on the right side" in {
      CornerProjection.screenRight.x should be > 0.0
    }
  }

  "project" should {
    "put the front corner in the center" in {
      val p = CornerProjection.project(Vec3(1.5, 1.5, 1.5))
      p.x shouldBe (0.0 +- eps)
      p.y shouldBe (0.0 +- eps)
    }
    "put the white center straight up" in {
      val p = CornerProjection.project(Vec3(0, 1.5, 0))
      p.x shouldBe (0.0 +- eps)
      p.y shouldBe (angleTo(Vec3(0, 1, 0)) / math.Pi +- eps)
    }
    "put the green center down left and red down right, mirrored" in {
      val g = CornerProjection.project(Vec3(0, 0, 1.5))
      val r = CornerProjection.project(Vec3(1.5, 0, 0))
      g.x should be < 0.0
      g.y should be < 0.0
      r.x should be > 0.0
      g.x shouldBe (-r.x +- eps)
      g.y shouldBe (r.y +- eps)
    }
    "put the yellow center straight down" in {
      val p = CornerProjection.project(Vec3(0, -1.5, 0))
      p.x shouldBe (0.0 +- eps)
      p.y should be < 0.0
    }
    "put the back faces further out than the front faces" in {
      val front = List(Vec3(0, 1.5, 0), Vec3(0, 0, 1.5), Vec3(1.5, 0, 0))
      val back  = List(Vec3(0, -1.5, 0), Vec3(0, 0, -1.5), Vec3(-1.5, 0, 0))
      front.map(p => CornerProjection.project(p).length).max should be <
        back.map(p => CornerProjection.project(p).length).min
    }
    "use angle / pi as radius by default" in {
      val p = Vec3(0, -1.5, 0)
      CornerProjection.project(p).length shouldBe (angleTo(p) / math.Pi +- eps)
    }
    "use (angle / pi) ^ power as radius" in {
      val p = Vec3(0, -1.5, 0)
      CornerProjection.project(p, 0.5).length shouldBe (math.pow(angleTo(p) / math.Pi, 0.5) +- eps)
      CornerProjection.project(p, 2.0).length shouldBe (math.pow(angleTo(p) / math.Pi, 2.0) +- eps)
    }
    "keep the direction when the power changes" in {
      val a = CornerProjection.project(Vec3(0, 0, 1.5), 1.0).normalized
      val b = CornerProjection.project(Vec3(0, 0, 1.5), 0.8).normalized
      a.x shouldBe (b.x +- eps)
      a.y shouldBe (b.y +- eps)
    }
    "make front points bigger with power < 1" in {
      val p = Vec3(0, 1.5, 0)
      CornerProjection.project(p, 0.8).length should be > CornerProjection.project(p).length
    }
    "only depend on the direction, not the distance" in {
      val a = CornerProjection.project(Vec3(1, 2, 3))
      val b = CornerProjection.project(Vec3(2, 4, 6))
      a.x shouldBe (b.x +- eps)
      a.y shouldBe (b.y +- eps)
    }
    "keep everything inside the unit disk" in {
      for
        x <- List(-1.5, -0.7, 0.0, 0.7, 1.5)
        y <- List(-1.5, -0.7, 0.0, 0.7, 1.5)
        z <- List(-1.5, 1.5)
      do CornerProjection.project(Vec3(x, y, z)).length should be <= 1.0
    }
    "put the exact back corner on the outer circle" in {
      CornerProjection.project(Vec3(-1, -1, -1)).length shouldBe (1.0 +- 1e-6)
    }
    "put a point between front and back corner half way out" in {
      // perpendicular to the view direction: angle 90 degrees -> radius 0.5
      CornerProjection.project(Vec3(1, -1, 0)).length shouldBe (0.5 +- eps)
      CornerProjection.project(Vec3(1, -1, 0), 2.0).length shouldBe (0.25 +- eps)
    }
    "use the screen directions for the angle around the center" in {
      val p = CornerProjection.project(Vec3(1, -1, 0))
      val d = Vec3(1, -1, 0).normalized
      math.atan2(p.y, p.x) shouldBe (math.atan2(d.dot(CornerProjection.screenUp), d.dot(CornerProjection.screenRight)) +- eps)
    }
  }
