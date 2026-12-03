package project.view.gui

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.awt.image.BufferedImage
import project.model.*
import ViewTestHelpers.*

class NetViewSpec extends AnyWordSpec with Matchers:

  val cell = NetView.cellSize

  val solved = Cube.solvedCube
  val mixed  = SequenceScramble("R U F' L2 D B' R2 U'").scramble(solved)

  // face name, face getter, originRow, originCol
  val layout: List[(String, Cube => List[List[Color]], Int, Int)] = List(
    ("green",  _.g, 4, 1),
    ("white",  _.w, 4, 4),
    ("blue",   _.b, 4, 7),
    ("yellow", _.y, 4, 10),
    ("orange", _.o, 1, 4),
    ("red",    _.r, 7, 4)
  )

  def viewWith(cube: Cube): NetView =
    val v = NetView()
    v.show(Game(cube))
    v

  def rgbAt(img: BufferedImage, row: Int, col: Int): Int =
    img.getRGB(col * cell + cell / 2, row * cell + cell / 2)

  def allStickersMatch(cube: Cube, img: BufferedImage): Unit =
    layout.foreach { (name, face, originRow, originCol) =>
      for
        r <- 0 until 3
        c <- 0 until 3
      do
        withClue(s"$name ($r,$c): ") {
          rgbAt(img, originRow + r, originCol + c) shouldBe
            GuiColors.toAwt(face(cube)(r)(c)).getRGB
        }
    }

  "NetView.cellSize" should {
    "be 40" in {
      NetView.cellSize shouldBe 40
    }
    "make the net fit exactly into the view" in {
      14 * NetView.cellSize shouldBe CubeView.width
      11 * NetView.cellSize shouldBe CubeView.height
    }
  }

  "A NetView" should {
    "be a CubeView" in {
      NetView() shouldBe a[CubeView]
    }
    "show move buttons" in {
      NetView().showsMoveButtons shouldBe true
    }
  }

  "Painting a NetView" should {
    "draw the solved cube with one color per face" in {
      allStickersMatch(solved, paint(NetView()))
    }
    "draw every sticker of a mixed cube at the right place" in {
      allStickersMatch(mixed, paint(viewWith(mixed)))
    }
    "draw the new cube after show" in {
      val v = NetView()
      paint(v)
      v.show(Game(mixed))
      allStickersMatch(mixed, paint(v))
    }
    "draw exactly 54 colored cells" in {
      val img = paint(NetView())
      val bg = GuiColors.background.getRGB
      val colored = for
        row <- 0 until 11
        col <- 0 until 14
        if rgbAt(img, row, col) != bg
      yield (row, col)
      colored.length shouldBe 54
    }
    "leave the corners of the net empty" in {
      val img = paint(NetView())
      val bg = GuiColors.background.getRGB
      List((0, 0), (0, 13), (10, 0), (10, 13), (1, 3), (1, 7), (7, 3), (7, 7)).foreach {
        (row, col) =>
          withClue(s"cell ($row,$col): ") { rgbAt(img, row, col) shouldBe bg }
      }
    }
    "draw black borders around stickers" in {
      val img = paint(NetView())
      val black = GuiColors.border.getRGB
      img.getRGB(4 * cell, 4 * cell + cell / 2) shouldBe black
      img.getRGB(4 * cell + cell / 2, 4 * cell) shouldBe black
    }
    "fill the inside of a sticker without border" in {
      val img = paint(NetView())
      val white = GuiColors.toAwt(Color.White).getRGB
      img.getRGB(4 * cell + 5, 4 * cell + 5) shouldBe white
      img.getRGB(5 * cell - 5, 5 * cell - 5) shouldBe white
    }
    "draw no placeholder text" in {
      // white stickers exist, but no white pixels outside the white face
      val img = paint(NetView())
      val white = GuiColors.text.getRGB
      val outsideWhiteFace = for
        x <- 0 until img.getWidth
        y <- 0 until img.getHeight
        if img.getRGB(x, y) == white
        if !(x >= 4 * cell && x < 7 * cell && y >= 4 * cell && y < 7 * cell)
      yield (x, y)
      outsideWhiteFace shouldBe empty
    }
  }
