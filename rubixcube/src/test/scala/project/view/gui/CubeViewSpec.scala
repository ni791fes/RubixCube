package project.view.gui

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.awt.Graphics2D
import java.awt.image.BufferedImage
import project.model.*
import ViewTestHelpers.*

class CubeViewSpec extends AnyWordSpec with Matchers:

  def m(s: String): Move = Move.fromString(s).get

  val afterR = Game().move(m("R"))

  // view without overriding anything (uses the default onShow hook)
  class PlainView extends CubeView

  // records every call of the onShow hook
  class RecordingView extends CubeView:
    var shown: List[Game] = Nil
    override protected def onShow(newGame: Game): Unit = shown = shown :+ newGame

  class TextView(text: String) extends CubeView:
    override protected def paintComponent(g: Graphics2D): Unit =
      super.paintComponent(g)
      drawCenteredText(g, text)

  // all pixel positions in the text color
  def textPixels(img: BufferedImage): Seq[(Int, Int)] =
    val white = GuiColors.text.getRGB
    for
      x <- 0 until img.getWidth
      y <- 0 until img.getHeight
      if img.getRGB(x, y) == white
    yield (x, y)

  // where drawCenteredText should put the text, computed from the font
  def expectedTextBox(view: CubeView, text: String, width: Int, height: Int): (Int, Int, Int, Int) =
    val g = new BufferedImage(1, 1, BufferedImage.TYPE_INT_RGB).createGraphics()
    val metrics = g.getFontMetrics(view.peer.getFont)
    g.dispose()
    val x = (width - metrics.stringWidth(text)) / 2
    val baseline = height / 2
    (x, x + metrics.stringWidth(text), baseline - metrics.getAscent, baseline)

  // ---------- CubeView companion ----------

  "CubeView" should {
    "have a fixed size of 560 x 440" in {
      CubeView.width shouldBe 560
      CubeView.height shouldBe 440
    }
  }

  // ---------- new view ----------

  "A new CubeView" should {
    "show an empty game" in {
      PlainView().currentGame shouldBe Game()
    }
    "have the preferred size" in {
      val v = PlainView()
      v.preferredSize.width shouldBe 560
      v.preferredSize.height shouldBe 440
    }
    "use the background color" in {
      PlainView().background shouldBe GuiColors.background
    }
    "paint only the background" in {
      val img = paint(PlainView())
      val bg = GuiColors.background.getRGB
      img.getRGB(0, 0) shouldBe bg
      img.getRGB(CubeView.width / 2, CubeView.height / 2) shouldBe bg
      img.getRGB(CubeView.width - 1, CubeView.height - 1) shouldBe bg
      textPixels(img) shouldBe empty
    }
    "show move buttons" in {
      PlainView().showsMoveButtons shouldBe true
    }
    "have a move handler that does nothing" in {
      noException should be thrownBy PlainView().moveHandler(m("R"))
    }
  }

  // ---------- moveHandler ----------

  "moveHandler" should {
    "be replaceable" in {
      var moves = List.empty[Move]
      val v = PlainView()
      v.moveHandler = mv => moves = moves :+ mv
      v.moveHandler(m("R"))
      v.moveHandler(m("U'"))
      moves shouldBe List(m("R"), m("U'"))
    }
  }

  // ---------- show ----------

  "show" should {
    "store the game with the default hook" in {
      val v = PlainView()
      v.show(afterR)
      v.currentGame shouldBe afterR
    }
    "replace the previous game" in {
      val v = PlainView()
      v.show(afterR)
      v.show(Game())
      v.currentGame shouldBe Game()
    }
    "call the onShow hook exactly once with the game" in {
      val v = RecordingView()
      v.show(afterR)
      v.shown shouldBe List(afterR)
    }
    "call the hook again for every show" in {
      val v = RecordingView()
      v.show(afterR)
      v.show(Game())
      v.shown shouldBe List(afterR, Game())
    }
    "not call the hook without show" in {
      RecordingView().shown shouldBe Nil
    }
    "store the game before calling the hook" in {
      var seen: Option[Game] = None
      val v = new CubeView {
        override protected def onShow(newGame: Game): Unit = seen = Some(currentGame)
      }
      v.show(afterR)
      seen shouldBe Some(afterR)
    }
  }

  // ---------- drawCenteredText ----------

  "drawCenteredText" should {
    val text = "Hello"

    "draw nothing for an empty text" in {
      textPixels(paint(TextView(""))) shouldBe empty
    }

    "draw text in the text color" in {
      textPixels(paint(TextView(text))) should not be empty
    }

    "center the text horizontally (default size)" in {
      val v = TextView(text)
      val (left, right, _, _) = expectedTextBox(v, text, CubeView.width, CubeView.height)
      val xs = textPixels(paint(v)).map(_._1)
      xs.min should (be >= left and be <= left + 2)
      xs.max should be <= right
    }

    "put the baseline at the vertical center (default size)" in {
      val v = TextView(text)
      val (_, _, top, baseline) = expectedTextBox(v, text, CubeView.width, CubeView.height)
      val ys = textPixels(paint(v)).map(_._2)
      ys.max should (be >= baseline - 3 and be < baseline)
      ys.min should be >= top
    }

    "use the real size of the view (other size)" in {
      val v = TextView(text)
      val (left, right, top, baseline) = expectedTextBox(v, text, 300, 200)
      val pixels = textPixels(paintSized(v, 300, 200))
      pixels.map(_._1).min should (be >= left and be <= left + 2)
      pixels.map(_._1).max should be <= right
      pixels.map(_._2).max should (be >= baseline - 3 and be < baseline)
      pixels.map(_._2).min should be >= top
    }

    "move the text when the view gets wider" in {
      val small = textPixels(paintSized(TextView(text), 300, 200)).map(_._1).min
      val wide  = textPixels(paintSized(TextView(text), 500, 200)).map(_._1).min
      wide - small should be (100 +- 1)
    }

    "move the text when the view gets higher" in {
      val low  = textPixels(paintSized(TextView(text), 300, 200)).map(_._2).max
      val high = textPixels(paintSized(TextView(text), 300, 400)).map(_._2).max
      high - low shouldBe 100
    }

    "make a longer text start further left" in {
      val short = textPixels(paint(TextView("Hi"))).map(_._1).min
      val long  = textPixels(paint(TextView("Hello World"))).map(_._1).min
      long should be < short
    }
  }

  // ---------- ViewType ----------

  "ViewType" should {
    "have exactly three values in this order" in {
      ViewType.values.toList shouldBe List(ViewType.Net, ViewType.ThreeD, ViewType.Animated)
    }
    "have the exact labels" in {
      ViewType.Net.label shouldBe "Cube net (2D)"
      ViewType.ThreeD.label shouldBe "3D cube"
      ViewType.Animated.label shouldBe "Animated 3D cube"
    }
    "create the matching view" in {
      ViewType.Net.create() shouldBe a[NetView]
      ViewType.ThreeD.create() shouldBe a[Cube3DView]
      ViewType.Animated.create() shouldBe an[AnimatedCubeView]
    }
    "not create a wrong view" in {
      ViewType.Net.create() should not be a[Cube3DView]
      ViewType.ThreeD.create() should not be an[AnimatedCubeView]
      ViewType.Animated.create() should not be a[NetView]
    }
    "create a new view every time" in {
      ViewType.Net.create() should not be theSameInstanceAs(ViewType.Net.create())
    }
    "build the exact menu" in {
      ViewType.menu shouldBe "1) Cube net (2D)  2) 3D cube  3) Animated 3D cube"
    }
  }

  "ViewType.fromInput" should {
    "map 1, 2, 3 to the views" in {
      ViewType.fromInput("1") shouldBe Some(ViewType.Net)
      ViewType.fromInput("2") shouldBe Some(ViewType.ThreeD)
      ViewType.fromInput("3") shouldBe Some(ViewType.Animated)
    }
    "trim the input" in {
      ViewType.fromInput("  2  ") shouldBe Some(ViewType.ThreeD)
    }
    "return None for numbers out of range" in {
      ViewType.fromInput("0") shouldBe None
      ViewType.fromInput("4") shouldBe None
      ViewType.fromInput("-1") shouldBe None
    }
    "return None for non numbers" in {
      ViewType.fromInput("") shouldBe None
      ViewType.fromInput("abc") shouldBe None
      ViewType.fromInput("1.5") shouldBe None
    }
  }
