package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class CubeGeometrySpec extends AnyWordSpec with Matchers:

  val eps = 1e-9

  def center(s: Sticker3D): Vec3 = s.corners.reduce(_ + _) * 0.25

  def near(a: Vec3, b: Vec3): Boolean = (a - b).length < eps

  def stickerAt(stickers: List[Sticker3D], c: Vec3): Sticker3D =
    stickers.find(s => near(center(s), c)).getOrElse(fail(s"no sticker at $c"))

  val solvedStickers = CubeGeometry.stickers(Cube.solvedCube)

  // ---------- toStandard ----------

  "toStandard" should {
    "turn the net front (white) up" in {
      CubeGeometry.toStandard(Vec3(0, 0, 1)) shouldBe Vec3(0, 1, 0)
    }
    "turn the net left (green) to the front" in {
      CubeGeometry.toStandard(Vec3(-1, 0, 0)) shouldBe Vec3(0, 0, 1)
    }
    "turn the net down (red) to the right" in {
      CubeGeometry.toStandard(Vec3(0, -1, 0)) shouldBe Vec3(1, 0, 0)
    }
    "map a general point exactly" in {
      CubeGeometry.toStandard(Vec3(1, 2, 3)) shouldBe Vec3(-2, 3, -1)
    }
    "keep lengths (it is a rotation)" in {
      CubeGeometry.toStandard(Vec3(1, 2, 3)).length shouldBe Vec3(1, 2, 3).length
    }
  }

  // ---------- stickers ----------

  "stickers" should {
    "create exactly 54 stickers" in {
      solvedStickers.length shouldBe 54
    }
    "give every sticker 4 corners" in {
      solvedStickers.foreach(_.corners.length shouldBe 4)
    }
    "put every sticker at a different place" in {
      solvedStickers.map(center)
        .map(v => (math.round(v.x * 10), math.round(v.y * 10), math.round(v.z * 10)))
        .distinct.length shouldBe 54
    }
    "put every sticker on the surface of the cube" in {
      solvedStickers.foreach { s =>
        s.corners.foreach(c => List(c.x.abs, c.y.abs, c.z.abs).max shouldBe (1.5 +- eps))
      }
    }
    "make every sticker a square with side 1 by default" in {
      solvedStickers.foreach { s =>
        val List(p0, p1, p2, p3) = s.corners: @unchecked
        (p1 - p0).length shouldBe (1.0 +- eps)
        (p2 - p1).length shouldBe (1.0 +- eps)
        (p3 - p2).length shouldBe (1.0 +- eps)
        (p0 - p3).length shouldBe (1.0 +- eps)
        (p2 - p0).length shouldBe (math.sqrt(2) +- eps)
      }
    }
    "put sticker centers on a grid of 1 by default" in {
      solvedStickers.foreach { s =>
        val c = center(s)
        List(c.x, c.y, c.z).foreach { v =>
          List(-1.5, -1.0, 0.0, 1.0, 1.5).exists(g => (v - g).abs < eps) shouldBe true
        }
      }
    }
    "give every sticker the normal of its face" in {
      solvedStickers.foreach { s =>
        s.normal.length shouldBe (1.0 +- eps)
        center(s).dot(s.normal) shouldBe (1.5 +- eps)
      }
    }
    "use 6 different normals, 9 stickers each" in {
      solvedStickers.groupBy(_.normal).values.map(_.length).toList shouldBe List.fill(6)(9)
    }
  }

  "stickers with a faceScale" should {
    val scaled = CubeGeometry.stickers(Cube.solvedCube, 0.8)

    "make every sticker smaller" in {
      scaled.foreach(s => (s.corners(1) - s.corners(0)).length shouldBe (0.8 +- eps))
    }
    "keep the middle sticker of every face in place" in {
      Color.values.foreach { color =>
        val face = scaled.filter(_.color == color)
        face.map(center).exists(c => near(c, scaled.find(_.color == color).get.normal * 1.5)) shouldBe true
      }
    }
    "let stickers of one face touch each other" in {
      // sticker (0,0) and (0,1) of the first face share an edge
      val first  = scaled(0).corners
      val second = scaled(1).corners
      near(first(1), second(0)) shouldBe true
      near(first(2), second(3)) shouldBe true
    }
    "leave a gap at the border of the face" in {
      scaled.foreach { s =>
        s.corners.foreach { c =>
          val coords = List(c.x.abs, c.y.abs, c.z.abs).sorted
          coords(1) should be <= 1.5 * 0.8 + eps
        }
      }
    }
  }

  // ---------- orientation ----------

  "The orientation" should {
    "put white on top (y = 1.5)" in {
      solvedStickers.filter(_.color == Color.White).foreach(s => center(s).y shouldBe (1.5 +- eps))
    }
    "put yellow at the bottom (y = -1.5)" in {
      solvedStickers.filter(_.color == Color.Yellow).foreach(s => center(s).y shouldBe (-1.5 +- eps))
    }
    "put green in front (z = 1.5)" in {
      solvedStickers.filter(_.color == Color.Green).foreach(s => center(s).z shouldBe (1.5 +- eps))
    }
    "put blue in the back (z = -1.5)" in {
      solvedStickers.filter(_.color == Color.Blue).foreach(s => center(s).z shouldBe (-1.5 +- eps))
    }
    "put red on the right (x = 1.5)" in {
      solvedStickers.filter(_.color == Color.Red).foreach(s => center(s).x shouldBe (1.5 +- eps))
    }
    "put orange on the left (x = -1.5)" in {
      solvedStickers.filter(_.color == Color.Orange).foreach(s => center(s).x shouldBe (-1.5 +- eps))
    }
    "use 9 stickers per color" in {
      Color.values.foreach(c => solvedStickers.count(_.color == c) shouldBe 9)
    }
  }

  // ---------- single stickers (from the net layout) ----------

  "Single stickers" should {
    val red = Color.Red

    "map white (0,0) to the top front left" in {
      val cube = Cube.solvedCube.copy(w = Cube.solvedCube.w.updated(0, List(red, Color.White, Color.White)))
      stickerAt(CubeGeometry.stickers(cube), Vec3(-1, 1.5, 1)).color shouldBe red
    }
    "map white (0,2) to the top back left" in {
      val cube = Cube.solvedCube.copy(w = Cube.solvedCube.w.updated(0, List(Color.White, Color.White, red)))
      stickerAt(CubeGeometry.stickers(cube), Vec3(-1, 1.5, -1)).color shouldBe red
    }
    "map white (2,0) to the top front right" in {
      val cube = Cube.solvedCube.copy(w = Cube.solvedCube.w.updated(2, List(red, Color.White, Color.White)))
      stickerAt(CubeGeometry.stickers(cube), Vec3(1, 1.5, 1)).color shouldBe red
    }
    "map green (0,2) next to white (0,0)" in {
      val cube = Cube.solvedCube.copy(g = Cube.solvedCube.g.updated(0, List(Color.Green, Color.Green, red)))
      stickerAt(CubeGeometry.stickers(cube), Vec3(-1, 1, 1.5)).color shouldBe red
    }
    "map yellow (0,0) next to blue" in {
      val cube = Cube.solvedCube.copy(y = Cube.solvedCube.y.updated(0, List(red, Color.Yellow, Color.Yellow)))
      stickerAt(CubeGeometry.stickers(cube), Vec3(-1, -1.5, -1)).color shouldBe red
    }
    "take every color from the cube" in {
      val mixed = SequenceScramble("R U F' L2 D B' R2 U'").scramble(Cube.solvedCube)
      val stickers = CubeGeometry.stickers(mixed)
      Color.values.foreach(c => stickers.count(_.color == c) shouldBe 9)
      stickers.map(_.color) should not be solvedStickers.map(_.color)
    }
  }

  // ---------- turning works like the real cube ----------

  "A turn of the top layer (U)" should {
    val turned = CubeGeometry.stickers(Cube.solvedCube.applyMove(Move.fromString("U").get))

    "only change stickers of the top layer" in {
      turned.zip(solvedStickers).foreach { (after, before) =>
        if center(before).y < 1.0 - eps then after.color shouldBe before.color
      }
    }
    "move the front (green) top row to the left (orange)" in {
      stickerAt(turned, Vec3(-1.5, 1, 0)).color shouldBe Color.Green
    }
  }

  "A turn of the right layer (R)" should {
    "move the front (green) right column up (white)" in {
      val turned = CubeGeometry.stickers(Cube.solvedCube.applyMove(Move.fromString("R").get))
      stickerAt(turned, Vec3(1, 1.5, 0)).color shouldBe Color.Green
    }
  }

  "A turn of the front layer (F)" should {
    "move the top (white) front row to the right (red)" in {
      val turned = CubeGeometry.stickers(Cube.solvedCube.applyMove(Move.fromString("F").get))
      stickerAt(turned, Vec3(1.5, 1, 1)).color shouldBe Color.White
    }
  }
