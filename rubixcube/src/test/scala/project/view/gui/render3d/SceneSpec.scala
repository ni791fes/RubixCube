package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class SceneSpec extends AnyWordSpec with Matchers:

  val eps = 1e-9
  val cam = Camera.default
  def m(s: String): Move = Move.fromString(s).get

  def centerOf(points: List[Vec2]): Vec2 = points.reduce(_ + _) * (1.0 / points.length)

  val solvedPolys = Scene.polygons(Cube.solvedCube, cam)
  def stickers(polys: List[Polygon]) = polys.filter(_.color.isDefined)

  "Scene" should {
    "have the exact sizes" in {
      Scene.bodyHalf shouldBe 0.5
      Scene.stickerHalf shouldBe 0.42
    }
  }

  "tangents" should {
    "be empty for a direction that is not along an axis" in {
      Scene.tangents(Vec3(1, 1, 0)) shouldBe List(Vec3(0, 0, 1))
      Scene.tangents(Vec3(1, 1, 1)) shouldBe Nil
    }
    "be the two other axes, in x, y, z order" in {
      Scene.tangents(Vec3(0, 1, 0)) shouldBe List(Vec3(1, 0, 0), Vec3(0, 0, 1))
      Scene.tangents(Vec3(-1, 0, 0)) shouldBe List(Vec3(0, 1, 0), Vec3(0, 0, 1))
      Scene.tangents(Vec3(0, 0, 1)) shouldBe List(Vec3(1, 0, 0), Vec3(0, 1, 0))
    }
  }

  "square" should {
    "give the 4 corners in order around the square" in {
      Scene.square(Vec3(0, 1.5, 0), Vec3(0, 1, 0), 0.5) shouldBe List(
        Vec3(-0.5, 1.5, -0.5), Vec3(0.5, 1.5, -0.5), Vec3(0.5, 1.5, 0.5), Vec3(-0.5, 1.5, 0.5))
    }
    "use the given size" in {
      val sq = Scene.square(Vec3(0, 0, 0), Vec3(0, 0, 1), 0.42)
      (sq(1) - sq(0)).length shouldBe (0.84 +- eps)
      (sq(2) - sq(1)).length shouldBe (0.84 +- eps)
    }
  }

  "contains" should {
    val sq = List(Vec2(0, 0), Vec2(2, 0), Vec2(2, 2), Vec2(0, 2))
    "find points inside" in {
      Scene.contains(sq, Vec2(1, 1)) shouldBe true
      Scene.contains(sq, Vec2(0.1, 1.9)) shouldBe true
    }
    "reject points outside" in {
      Scene.contains(sq, Vec2(3, 1)) shouldBe false
      Scene.contains(sq, Vec2(-1, 1)) shouldBe false
      Scene.contains(sq, Vec2(1, 3)) shouldBe false
      Scene.contains(sq, Vec2(1, -1)) shouldBe false
    }
    "be false for an empty polygon" in {
      Scene.contains(Nil, Vec2(0, 0)) shouldBe false
    }
    "work for a concave polygon" in {
      // L shape: the inner corner at (1, 1) is cut out
      val l = List(Vec2(0, 0), Vec2(2, 0), Vec2(2, 1), Vec2(1, 1), Vec2(1, 2), Vec2(0, 2))
      Scene.contains(l, Vec2(0.5, 1.5)) shouldBe true
      Scene.contains(l, Vec2(1.5, 0.5)) shouldBe true
      Scene.contains(l, Vec2(1.5, 1.5)) shouldBe false
    }
    "work for a triangle" in {
      val tri = List(Vec2(0, 0), Vec2(4, 0), Vec2(0, 4))
      Scene.contains(tri, Vec2(1, 1)) shouldBe true
      Scene.contains(tri, Vec2(3, 3)) shouldBe false
    }
  }

  "polygons" should {
    "show exactly 27 stickers by default (U, F and R)" in {
      stickers(solvedPolys).length shouldBe 27
      stickers(solvedPolys).flatMap(_.color).toSet shouldBe Set(Color.White, Color.Green, Color.Red)
    }
    "draw a black body under every sticker" in {
      stickers(solvedPolys).foreach { s =>
        solvedPolys.exists(b => b.color.isEmpty && b.cubie == s.cubie && b.normal == s.normal) shouldBe true
      }
    }
    "only draw faces turned to the camera" in {
      solvedPolys.foreach(p => cam.sees(p.cubie + p.normal * 0.5, p.normal) shouldBe true)
    }
    "draw the nearest cubie last" in {
      solvedPolys.last.cubie shouldBe Vec3(1, 1, 1)
    }
    "draw the body before the sticker" in {
      solvedPolys.zipWithIndex.filter(_._1.color.isDefined).foreach { (s, i) =>
        val bodyIndex = solvedPolys.indexWhere(b => b.color.isEmpty && b.cubie == s.cubie && b.normal == s.normal)
        bodyIndex should be < i
      }
    }
    "project the sticker corners with the camera" in {
      val s = stickers(solvedPolys).find(p => p.cubie == Vec3(0, 1, 0)).get
      s.points shouldBe Scene.square(Vec3(0, 1.5, 0), Vec3(0, 1, 0), 0.42).map(cam.project)
    }
    "show other faces from another side" in {
      val back = Scene.polygons(Cube.solvedCube, Camera(3 * math.Pi / 4, -math.Pi / 6))
      stickers(back).flatMap(_.color).toSet shouldBe Set(Color.Yellow, Color.Blue, Color.Orange)
    }
    "use the colors of the cube" in {
      val mixed = SequenceScramble("R U F' L2 D B' R2 U'").scramble(Cube.solvedCube)
      val polys = stickers(Scene.polygons(mixed, cam))
      val cubies = Cubies.build(mixed)
      polys.foreach { p =>
        val face = cubies.find(_.position == p.cubie).get.faces.find(_.normal == p.normal).get
        p.color shouldBe face.color
      }
    }
  }

  "polygons with a layer turn" should {
    val start = SequenceScramble("R U F' L2").scramble(Cube.solvedCube)

    "look like the static cube for angle 0" in {
      Scene.polygons(start, cam, Some(LayerTurn(Face.R, 0))).flatMap(_.points) shouldBe
        Scene.polygons(start, cam).flatMap(_.points)
    }
    "look like the cube after the move at the full angle" in {
      for mv <- List("U", "R'", "F2", "D", "L", "B'").map(m) do
        val turned = Scene.polygons(start, cam, Some(LayerTurn(mv.face, LayerTurn.fullAngle(mv))))
        stickers(Scene.polygons(start.applyMove(mv), cam)).foreach { s =>
          withClue(s"$mv sticker ${s.cubie} ${s.normal}: ") {
            Scene.stickerAt(turned, centerOf(s.points)).flatMap(_.color) shouldBe s.color
          }
        }
    }
    "move only the stickers of the turning layer" in {
      val half = Scene.polygons(start, cam, Some(LayerTurn(Face.R, -math.Pi / 4)))
      val still = Scene.polygons(start, cam)
      stickers(still).filter(_.cubie.x < 0.5).foreach { s =>
        half.exists(p => p.cubie == s.cubie && p.normal == s.normal && p.points == s.points) shouldBe true
      }
      stickers(still).filter(_.cubie.x > 0.5).foreach { s =>
        half.exists(p => p.cubie == s.cubie && p.normal == s.normal && p.points == s.points) shouldBe false
      }
    }
    "turn the layer polygons around the face normal" in {
      val angle = -math.Pi / 4
      val half = Scene.polygons(Cube.solvedCube, cam, Some(LayerTurn(Face.U, angle)))
      val top = half.find(p => p.color.isDefined && p.cubie == Vec3(0, 1, 0)).get
      top.points shouldBe Scene.square(Vec3(0, 1.5, 0), Vec3(0, 1, 0), 0.42)
        .map(p => cam.project(Rotation.around(p, Vec3(0, 1, 0), angle)))
    }
    "keep the bodies of the other layers in place while turning" in {
      val half = Scene.polygons(Cube.solvedCube, cam, Some(LayerTurn(Face.U, -math.Pi / 4)))
      val middle = solvedPolys.filter(p => p.color.isEmpty && p.cubie.y == 0.0)
      middle.foreach { b =>
        half.exists(p => p.color.isEmpty && p.cubie == b.cubie && p.normal == b.normal && p.points == b.points) shouldBe true
      }
    }
  }

  "stickerAt" should {
    "find the sticker under a point" in {
      val s = stickers(solvedPolys).find(p => p.cubie == Vec3(1, 0, 1) && p.normal == Vec3(0, 0, 1)).get
      Scene.stickerAt(solvedPolys, centerOf(s.points)) shouldBe Some(s)
    }
    "find every visible sticker at its center" in {
      stickers(solvedPolys).foreach { s =>
        Scene.stickerAt(solvedPolys, centerOf(s.points)) shouldBe Some(s)
      }
    }
    "return None outside the cube" in {
      Scene.stickerAt(solvedPolys, Vec2(5, 5)) shouldBe None
    }
    "ignore black bodies" in {
      val bodies = solvedPolys.filter(_.color.isEmpty)
      Scene.stickerAt(bodies, centerOf(bodies.last.points)) shouldBe None
    }
    "take the front most polygon" in {
      val sq = List(Vec2(0, 0), Vec2(1, 0), Vec2(1, 1), Vec2(0, 1))
      val back  = Polygon(sq, Some(Color.Red), Vec3(0, 0, 0), Vec3(0, 0, 1))
      val front = Polygon(sq, Some(Color.Blue), Vec3(1, 0, 0), Vec3(0, 0, 1))
      Scene.stickerAt(List(back, front), Vec2(0.5, 0.5)) shouldBe Some(front)
    }
  }
