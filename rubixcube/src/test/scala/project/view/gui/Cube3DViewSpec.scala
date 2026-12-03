package project.view.gui

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*
import project.view.gui.render3d.{CubeGeometry, CubeLayout, Sticker3D, Vec2, Vec3}
import ViewTestHelpers.*

class Cube3DViewSpec extends AnyWordSpec with Matchers:

  val width  = CubeView.width
  val height = CubeView.height
  val scale  = math.min(width, height) * Cube3DView.scaleFactor
  val cx = width / 2.0
  val cy = height / 2.0

  val mixed = SequenceScramble("R U F' L2 D B' R2 U'").scramble(Cube.solvedCube)

  def view(cube: Cube): Cube3DView =
    val v = Cube3DView()
    v.show(Game(cube))
    v

  def center(s: Sticker3D): Vec3 = s.corners.reduce(_ + _) * 0.25

  def pixelOf(s: Sticker3D, cx: Double, cy: Double, scale: Double): (Int, Int) =
    val (x, y) = Cube3DView.toScreen(CubeLayout.place(center(s), s.normal), cx, cy, scale)
    (x.round.toInt, y.round.toInt)

  def allStickersMatch(cube: Cube, img: java.awt.image.BufferedImage,
                       cx: Double, cy: Double, scale: Double): Unit =
    CubeGeometry.stickers(cube, CubeLayout.faceScale).foreach { s =>
      val (x, y) = pixelOf(s, cx, cy, scale)
      withClue(s"sticker at ${center(s)}: ") {
        img.getRGB(x, y) shouldBe GuiColors.toAwt(s.color).getRGB
      }
    }

  // ---------- companion ----------

  "Cube3DView" should {
    "have the exact scale factor" in {
      Cube3DView.scaleFactor shouldBe 0.38
    }
    "be a CubeView" in {
      Cube3DView() shouldBe a[CubeView]
    }
  }

  "toScreen" should {
    "scale, move and flip y" in {
      Cube3DView.toScreen(Vec2(2, 3), 100, 50, 10) shouldBe (120.0, 20.0)
      Cube3DView.toScreen(Vec2(-1, -1), 0, 0, 5) shouldBe (-5.0, 5.0)
      Cube3DView.toScreen(Vec2(0, 0), 7, 8, 99) shouldBe (7.0, 8.0)
    }
  }

  "toPath" should {
    "go through all points" in {
      val path = Cube3DView.toPath(List((0.0, 0.0), (10.0, 0.0), (10.0, 10.0), (0.0, 10.0)))
      path.contains(5, 5) shouldBe true
      path.contains(15, 5) shouldBe false
      path.getBounds2D.getWidth shouldBe 10.0
      path.getBounds2D.getHeight shouldBe 10.0
    }
    "create an empty path for no points" in {
      Cube3DView.toPath(Nil).getBounds2D.isEmpty shouldBe true
    }
  }

  // ---------- painting ----------

  "Painting a Cube3DView" should {
    "draw every sticker of a mixed cube in its color" in {
      allStickersMatch(mixed, paint(view(mixed)), cx, cy, scale)
    }
    "draw every sticker of the solved cube in its color" in {
      allStickersMatch(Cube.solvedCube, paint(view(Cube.solvedCube)), cx, cy, scale)
    }
    "draw white above the center and yellow below" in {
      val img = paint(view(Cube.solvedCube))
      val (wx, wy) = Cube3DView.toScreen(CubeLayout.place(Vec3(0, 1.5, 0), Vec3(0, 1, 0)), cx, cy, scale)
      val (yx, yy) = Cube3DView.toScreen(CubeLayout.place(Vec3(0, -1.5, 0), Vec3(0, -1, 0)), cx, cy, scale)
      img.getRGB(wx.toInt, wy.toInt) shouldBe GuiColors.toAwt(Color.White).getRGB
      img.getRGB(yx.toInt, yy.toInt) shouldBe GuiColors.toAwt(Color.Yellow).getRGB
      wy should be < cy
      yy should be > cy
    }
    "leave the center and the corners of the view empty" in {
      val img = paint(view(Cube.solvedCube))
      val bg = GuiColors.background.getRGB
      img.getRGB(cx.toInt, cy.toInt) shouldBe bg
      img.getRGB(0, 0) shouldBe bg
      img.getRGB(width - 1, 0) shouldBe bg
      img.getRGB(0, height - 1) shouldBe bg
      img.getRGB(width - 1, height - 1) shouldBe bg
    }
    "draw dark borders around stickers" in {
      val img = paint(view(Cube.solvedCube))
      // around the corner of a sticker there must be (almost) black pixels
      val s = CubeGeometry.stickers(Cube.solvedCube, CubeLayout.faceScale).head
      val corner = CubeLayout.place(s.corners.head, s.normal)
      val (x, y) = Cube3DView.toScreen(corner, cx, cy, scale)
      val dark = for
        dx <- -2 to 2
        dy <- -2 to 2
        c = new java.awt.Color(img.getRGB(x.round.toInt + dx, y.round.toInt + dy))
        if c.getRed < 60 && c.getGreen < 60 && c.getBlue < 60
      yield c
      dark should not be empty
    }
    "draw the new cube after show" in {
      val v = view(Cube.solvedCube)
      paint(v)
      v.show(Game(mixed))
      allStickersMatch(mixed, paint(v), cx, cy, scale)
    }
    "scale with the size of the view" in {
      val img = paintSized(view(mixed), 300, 300)
      allStickersMatch(mixed, img, 150, 150, 300 * Cube3DView.scaleFactor)
      img.getRGB(0, 0) shouldBe GuiColors.background.getRGB
    }
  }
