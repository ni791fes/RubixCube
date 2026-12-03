package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.awt.geom.Path2D
import project.model.*

class CubeLayoutSpec extends AnyWordSpec with Matchers:

  val eps = 1e-9

  val nUp    = Vec3(0, 1, 0)
  val nDown  = Vec3(0, -1, 0)
  val nFront = Vec3(0, 0, 1)
  val nBack  = Vec3(0, 0, -1)
  val nRight = Vec3(1, 0, 0)
  val nLeft  = Vec3(-1, 0, 0)

  val mixed = SequenceScramble("R U F' L2 D B' R2 U'").scramble(Cube.solvedCube)

  def center(s: Sticker3D): Vec3 = s.corners.reduce(_ + _) * 0.25

  def shape(points: List[Vec2]): Path2D.Double =
    val path = new Path2D.Double()
    path.moveTo(points.head.x, points.head.y)
    points.tail.foreach(p => path.lineTo(p.x, p.y))
    path.closePath()
    path

  def nearVec(p: Vec2, q: Vec2): Unit =
    p.x shouldBe (q.x +- eps)
    p.y shouldBe (q.y +- eps)

  // ---------- constants ----------

  "CubeLayout" should {
    "have the exact constants" in {
      CubeLayout.power shouldBe 0.8
      CubeLayout.faceScale shouldBe 0.94
      CubeLayout.frontPush shouldBe 0.05
      CubeLayout.backPush shouldBe 0.04
      CubeLayout.backBend shouldBe 0.22
      CubeLayout.farRadius shouldBe 1.15
      CubeLayout.samplesPerEdge shouldBe 12
    }
  }

  // ---------- project ----------

  "project" should {
    "use the corner projection with the layout power" in {
      val p = Vec3(0.3, -1.5, 0.7)
      CubeLayout.project(p) shouldBe CornerProjection.project(p, 0.8)
    }
    "differ from the plain projection" in {
      val p = Vec3(0, 1.5, 0)
      CubeLayout.project(p) should not be CornerProjection.project(p)
    }
  }

  // ---------- front / back ----------

  "isFront" should {
    "be true for U, F and R" in {
      List(nUp, nFront, nRight).foreach(n => CubeLayout.isFront(n) shouldBe true)
    }
    "be false for D, B and L" in {
      List(nDown, nBack, nLeft).foreach(n => CubeLayout.isFront(n) shouldBe false)
    }
    "be false for a direction exactly sideways to the view" in {
      CubeLayout.isFront(Vec3(1, -1, 0)) shouldBe false
    }
  }

  "faceDirection" should {
    val s = math.sqrt(3) / 2
    "point up for U and down for D" in {
      nearVec(CubeLayout.faceDirection(nUp), Vec2(0, 1))
      nearVec(CubeLayout.faceDirection(nDown), Vec2(0, -1))
    }
    "point down left for F and down right for R" in {
      nearVec(CubeLayout.faceDirection(nFront), Vec2(-s, -0.5))
      nearVec(CubeLayout.faceDirection(nRight), Vec2(s, -0.5))
    }
    "point up left for L and up right for B" in {
      nearVec(CubeLayout.faceDirection(nLeft), Vec2(-s, 0.5))
      nearVec(CubeLayout.faceDirection(nBack), Vec2(s, 0.5))
    }
    "have length 1" in {
      List(nUp, nDown, nFront, nBack, nLeft, nRight).foreach { n =>
        CubeLayout.faceDirection(n).length shouldBe (1.0 +- eps)
      }
    }
  }

  "push" should {
    "move front faces by frontPush away from the center" in {
      nearVec(CubeLayout.push(nUp), Vec2(0, 0.05))
      CubeLayout.push(nFront).length shouldBe (0.05 +- eps)
    }
    "move back faces by backPush away from the center" in {
      nearVec(CubeLayout.push(nDown), Vec2(0, -0.04))
      CubeLayout.push(nBack).length shouldBe (0.04 +- eps)
    }
  }

  // ---------- faceCorners ----------

  "faceCorners" should {
    "give 4 different corners" in {
      CubeLayout.faceCorners(nUp).distinct.length shouldBe 4
    }
    "put all corners on the face" in {
      List(nUp, nDown, nFront, nBack, nLeft, nRight).foreach { n =>
        CubeLayout.faceCorners(n).foreach { c =>
          c.dot(n) shouldBe (1.5 +- eps)
          List(c.x.abs, c.y.abs, c.z.abs).foreach(_ shouldBe (1.5 +- eps))
        }
      }
    }
    "give the exact corners of the top face" in {
      CubeLayout.faceCorners(nUp).toSet shouldBe Set(
        Vec3(-1.5, 1.5, -1.5), Vec3(-1.5, 1.5, 1.5), Vec3(1.5, 1.5, -1.5), Vec3(1.5, 1.5, 1.5))
    }
    "give the exact corners of the right face" in {
      CubeLayout.faceCorners(nRight).toSet shouldBe Set(
        Vec3(1.5, -1.5, -1.5), Vec3(1.5, -1.5, 1.5), Vec3(1.5, 1.5, -1.5), Vec3(1.5, 1.5, 1.5))
    }
  }

  // ---------- mapper ----------

  "mapper" should {
    "be the plain projection for front faces" in {
      val p = Vec3(0.4, 1.5, -0.9)
      CubeLayout.mapper(nUp)(p) shouldBe CubeLayout.project(p)
    }
    "put the near corner of a back face at its projection" in {
      // the bottom corner next to F and R
      val nearCorner = Vec3(1.5, -1.5, 1.5)
      nearVec(CubeLayout.mapper(nDown)(nearCorner), CubeLayout.project(nearCorner))
    }
    "put the far corner of a back face at the outer tip" in {
      val farCorner = Vec3(-1.5, -1.5, -1.5)
      nearVec(CubeLayout.mapper(nDown)(farCorner), Vec2(0, -1.15))
    }
    "bend the side corners of a back face outwards" in {
      val side1 = Vec3(-1.5, -1.5, 1.5)
      val side2 = Vec3(1.5, -1.5, -1.5)
      nearVec(CubeLayout.mapper(nDown)(side1), CubeLayout.project(side1) + Vec2(0, -0.22))
      nearVec(CubeLayout.mapper(nDown)(side2), CubeLayout.project(side2) + Vec2(0, -0.22))
    }
    "follow the real cube edge (bent) between near and side corner" in {
      val nearCorner = Vec3(1.5, -1.5, 1.5)
      val side = Vec3(-1.5, -1.5, 1.5)
      val mid = nearCorner + (side - nearCorner) * 0.5
      nearVec(CubeLayout.mapper(nDown)(mid), CubeLayout.project(mid) + Vec2(0, -0.11))
    }
    "put the outer border on a straight line to the tip" in {
      val side = Vec3(-1.5, -1.5, 1.5)
      val farCorner = Vec3(-1.5, -1.5, -1.5)
      val mid = side + (farCorner - side) * 0.5
      val p0 = CubeLayout.mapper(nDown)(side)
      val p1 = CubeLayout.mapper(nDown)(farCorner)
      nearVec(CubeLayout.mapper(nDown)(mid), p0 + (p1 - p0) * 0.5)
    }
    "put the back face center between near corner and tip" in {
      val p = CubeLayout.mapper(nDown)(Vec3(0, -1.5, 0))
      p.x shouldBe (0.0 +- eps)
      p.y should be < CubeLayout.project(Vec3(1.5, -1.5, 1.5)).y
      p.y should be > -1.15
    }
  }

  "place" should {
    "add the push to the mapped point" in {
      val p = Vec3(0, 1.5, 0)
      nearVec(CubeLayout.place(p, nUp), CubeLayout.project(p) + Vec2(0, 0.05))
      val q = Vec3(0, -1.5, 0)
      nearVec(CubeLayout.place(q, nDown), CubeLayout.mapper(nDown)(q) + Vec2(0, -0.04))
    }
  }

  // ---------- outlines ----------

  "outline" should {
    val sticker = CubeGeometry.stickers(Cube.solvedCube, CubeLayout.faceScale).head

    "have samplesPerEdge points per edge" in {
      CubeLayout.outline(sticker).length shouldBe 4 * 12
    }
    "start at the placed first corner" in {
      nearVec(CubeLayout.outline(sticker).head, CubeLayout.place(sticker.corners.head, sticker.normal))
    }
    "hit every corner" in {
      val points = CubeLayout.outline(sticker)
      sticker.corners.zipWithIndex.foreach { (c, i) =>
        nearVec(points(i * 12), CubeLayout.place(c, sticker.normal))
      }
    }
    "put points between the corners" in {
      val points = CubeLayout.outline(sticker)
      val c0 = sticker.corners(0)
      val c1 = sticker.corners(1)
      nearVec(points(6), CubeLayout.place(c0 + (c1 - c0) * 0.5, sticker.normal))
      nearVec(points(3), CubeLayout.place(c0 + (c1 - c0) * 0.25, sticker.normal))
    }
  }

  "stickers" should {
    val outlines   = CubeLayout.stickers(mixed)
    val stickers3d = CubeGeometry.stickers(mixed, CubeLayout.faceScale)

    "create 54 outlines with the colors of the cube" in {
      outlines.length shouldBe 54
      outlines.map(_._2) shouldBe stickers3d.map(_.color)
    }
    "use the outline of every sticker" in {
      outlines.map(_._1) shouldBe stickers3d.map(CubeLayout.outline)
    }
    "stay inside the outer tips" in {
      outlines.flatMap(_._1).foreach(_.length should be <= 1.15 + 0.04 + eps)
    }
    "leave the center free" in {
      outlines.foreach { (outline, _) => shape(outline).contains(0, 0) shouldBe false }
    }
    "contain the center of their own sticker and no other" in {
      val shapes = outlines.map((o, _) => shape(o))
      stickers3d.zipWithIndex.foreach { (s, i) =>
        val c = CubeLayout.place(center(s), s.normal)
        shapes.zipWithIndex.foreach { (sh, j) =>
          withClue(s"center of sticker $i in shape $j: ") {
            sh.contains(c.x, c.y) shouldBe (i == j)
          }
        }
      }
    }
    "put every face in its own direction" in {
      stickers3d.zip(outlines).foreach { case (s, (outline, _)) =>
        val avg = outline.reduce(_ + _) * (1.0 / outline.length)
        val dir = CubeLayout.faceDirection(s.normal)
        (avg.x * dir.x + avg.y * dir.y) should be > 0.0
      }
    }
  }
