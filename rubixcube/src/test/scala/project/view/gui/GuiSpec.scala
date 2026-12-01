package project.view.gui

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.awt.image.BufferedImage
import javax.swing.SwingUtilities
import project.model.*
import project.controller.*

class GuiSpec extends AnyWordSpec with Matchers:

  // wait until everything queued with Swing.onEDT has run
  def waitForEdt(): Unit = SwingUtilities.invokeAndWait(() => ())

  def m(s: String): Move = Move.fromString(s).get

  val solved = Cube.solvedCube
  val mixed  = SequenceScramble("R U F' L2 D B' R2 U'").scramble(solved)

  def setup(initial: Game = Game()): (Controller, Gui) =
    val c = Controller(initial)
    val gui = Gui(c)
    c.add(gui)
    (c, gui)

  // paint the panel into an image and read single pixels
  def paint(panel: CubePanel): BufferedImage =
    val w = 14 * CubePanel.cellSize
    val h = 11 * CubePanel.cellSize
    val img = new BufferedImage(w, h, BufferedImage.TYPE_INT_RGB)
    panel.peer.setSize(w, h)
    val g = img.createGraphics()
    panel.peer.paint(g)
    g.dispose()
    img

  def centerOf(row: Int, col: Int): (Int, Int) =
    val s = CubePanel.cellSize
    (col * s + s / 2, row * s + s / 2)

  // ---------- CubePanel.toAwt ----------

  "CubePanel.toAwt" should {
    "map every color exactly" in {
      CubePanel.toAwt(Color.White)  shouldBe java.awt.Color.WHITE
      CubePanel.toAwt(Color.Yellow) shouldBe java.awt.Color.YELLOW
      CubePanel.toAwt(Color.Green)  shouldBe new java.awt.Color(0, 170, 0)
      CubePanel.toAwt(Color.Blue)   shouldBe new java.awt.Color(0, 70, 200)
      CubePanel.toAwt(Color.Red)    shouldBe new java.awt.Color(200, 0, 0)
      CubePanel.toAwt(Color.Orange) shouldBe new java.awt.Color(255, 140, 0)
    }
    "give every color a different AWT color" in {
      Color.values.map(CubePanel.toAwt).toSet.size shouldBe 6
    }
  }

  // ---------- CubePanel ----------

  "A CubePanel" should {
    "start with the solved cube" in {
      new CubePanel().currentCube shouldBe solved
    }
    "store the shown cube" in {
      val p = new CubePanel
      p.show(mixed)
      p.currentCube shouldBe mixed
    }
    "have the preferred size of the net" in {
      val p = new CubePanel
      p.preferredSize.width  shouldBe 14 * 40
      p.preferredSize.height shouldBe 11 * 40
    }
    "have a dark gray background" in {
      new CubePanel().background shouldBe java.awt.Color.DARK_GRAY
    }
  }

  "Painting a CubePanel" should {
    val layout = List(
      ("green",  (c: Cube) => c.g, 4, 1),
      ("white",  (c: Cube) => c.w, 4, 4),
      ("blue",   (c: Cube) => c.b, 4, 7),
      ("yellow", (c: Cube) => c.y, 4, 10),
      ("orange", (c: Cube) => c.o, 1, 4),
      ("red",    (c: Cube) => c.r, 7, 4)
    )

    "draw every sticker in the right color at the right place" in {
      val p = new CubePanel
      p.show(mixed)
      val img = paint(p)
      layout.foreach { (name, face, originRow, originCol) =>
        for
          r <- 0 until 3
          c <- 0 until 3
        do
          val (x, y) = centerOf(originRow + r, originCol + c)
          withClue(s"$name ($r,$c): ") {
            img.getRGB(x, y) shouldBe CubePanel.toAwt(face(mixed)(r)(c)).getRGB
          }
      }
    }
    "leave empty cells in the background color" in {
      val img = paint(new CubePanel)
      val (x, y) = centerOf(0, 0)
      img.getRGB(x, y) shouldBe java.awt.Color.DARK_GRAY.getRGB
      val (x2, y2) = centerOf(10, 13)
      img.getRGB(x2, y2) shouldBe java.awt.Color.DARK_GRAY.getRGB
    }
    "draw black borders between stickers" in {
      val img = paint(new CubePanel)
      // left edge of the white top left sticker
      img.getRGB(4 * 40, 4 * 40 + 20) shouldBe java.awt.Color.BLACK.getRGB
    }
  }

  // ---------- Gui.update ----------

  "Gui.update" should {
    "show the cube in the panel" in {
      val (_, gui) = setup()
      gui.update(Game(mixed, Playing(3)))
      waitForEdt()
      gui.cubePanel.currentCube shouldBe mixed
    }
    "show the status message" in {
      val (_, gui) = setup()
      gui.update(Game(mixed, Playing(3)))
      waitForEdt()
      gui.statusLabel.text shouldBe "Moves: 3"
    }
    "show the solved message" in {
      val (_, gui) = setup()
      gui.update(Game())
      waitForEdt()
      gui.statusLabel.text shouldBe Solved.statusMessage
    }
  }

  // ---------- move buttons ----------

  "The move buttons" should {
    "be 18 in this exact order" in {
      val (_, gui) = setup()
      gui.moveButtons.map(_.text) shouldBe List(
        "U", "D", "F", "B", "L", "R",
        "U'", "D'", "F'", "B'", "L'", "R'",
        "U2", "D2", "F2", "B2", "L2", "R2")
    }
    "each apply their own move" in {
      gui18Check()
    }
    "update the gui through the observer" in {
      val (_, gui) = setup()
      gui.moveButtons.head.doClick()   // "U"
      waitForEdt()
      gui.cubePanel.currentCube shouldBe solved.applyMove(m("U"))
      gui.statusLabel.text shouldBe "Moves: 1"
    }
  }

  def gui18Check(): Unit =
    val (c, gui) = setup()
    gui.moveButtons.foreach { button =>
      val before = c.game
      button.doClick()
      withClue(s"button ${button.text}: ") {
        c.game shouldBe before.move(m(button.text))
      }
    }

  // ---------- control buttons ----------

  "The control buttons" should {
    "have the right labels" in {
      val (_, gui) = setup()
      gui.scrambleButton.text shouldBe "Scramble"
      gui.undoButton.text shouldBe "Undo"
      gui.resetButton.text shouldBe "Reset"
    }
    "scramble the cube" in {
      val (c, gui) = setup()
      gui.scrambleButton.doClick()
      c.game.state shouldBe Playing(0)
      c.game.history.length shouldBe 1
    }
    "undo the last move" in {
      val (c, gui) = setup(Game().move(m("R")))
      gui.undoButton.doClick()
      c.game shouldBe Game()
    }
    "reset the cube" in {
      val start = Game().move(m("R"))
      val (c, gui) = setup(start)
      gui.resetButton.doClick()
      c.game shouldBe start.reset
    }
  }
