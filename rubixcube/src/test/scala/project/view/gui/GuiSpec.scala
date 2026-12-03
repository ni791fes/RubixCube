package project.view.gui

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import javax.swing.SwingUtilities
import scala.swing.BorderPanel
import project.model.*
import project.controller.*

class GuiSpec extends AnyWordSpec with Matchers:

  // wait until everything queued with Swing.onEDT has run
  def waitForEdt(): Unit = SwingUtilities.invokeAndWait(() => ())

  def m(s: String): Move = Move.fromString(s).get

  val solved = Cube.solvedCube
  val mixed  = SequenceScramble("R U F' L2 D B' R2 U'").scramble(solved)

  def setup(initial: Game = Game(), view: CubeView = NetView()): (Controller, Gui) =
    val c = Controller(initial)
    val gui = Gui(c, view)
    c.add(gui)
    (c, gui)

  // ---------- view ----------

  "A Gui" should {
    "use a NetView by default" in {
      Gui(Controller()).cubeView shouldBe a[NetView]
    }
    "use the given view" in {
      val v = Cube3DView()
      Gui(Controller(), v).cubeView should be theSameInstanceAs v
    }
    "start with a status label containing one space" in {
      Gui(Controller()).statusLabel.text shouldBe " "
    }
  }

  // ---------- update ----------

  "Gui.update" should {
    "show the game in the view" in {
      val (_, gui) = setup()
      gui.update(Game(mixed, Playing(3)))
      waitForEdt()
      gui.cubeView.currentGame shouldBe Game(mixed, Playing(3))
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
    "pass the last move to an animated view" in {
      val view = AnimatedCubeView(animate = false)
      val (c, _) = setup(view = view)
      c.handle(Action.DoMove(m("F")))
      waitForEdt()
      view.currentAnimation shouldBe Some(m("F"))
    }
  }

  // ---------- move handler of the view ----------

  "The move handler of the view" should {
    "apply moves from the view to the controller" in {
      val (c, gui) = setup()
      gui.cubeView.moveHandler(m("R"))
      c.game shouldBe Game().move(m("R"))
    }
    "also work for the animated view" in {
      val view = AnimatedCubeView(animate = false)
      val (c, _) = setup(view = view)
      view.moveHandler(m("U'"))
      c.game shouldBe Game().move(m("U'"))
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
      val (c, gui) = setup()
      gui.moveButtons.foreach { button =>
        val before = c.game
        button.doClick()
        withClue(s"button ${button.text}: ") {
          c.game shouldBe before.move(m(button.text))
        }
      }
    }
    "update the gui through the observer" in {
      val (_, gui) = setup()
      gui.moveButtons.head.doClick()   // "U"
      waitForEdt()
      gui.cubeView.currentGame.cube shouldBe solved.applyMove(m("U"))
      gui.statusLabel.text shouldBe "Moves: 1"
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

  // ---------- layout ----------

  "The move panel" should {
    "contain exactly the 18 move buttons in order" in {
      val (_, gui) = setup()
      gui.movePanel.contents.toList shouldBe gui.moveButtons
    }
    "have 3 rows and 6 columns" in {
      val (_, gui) = setup()
      gui.movePanel.rows shouldBe 3
      gui.movePanel.columns shouldBe 6
    }
  }

  "The control panel" should {
    "contain scramble, undo and reset in this order" in {
      val (_, gui) = setup()
      gui.controlPanel.contents.toList shouldBe
        List(gui.scrambleButton, gui.undoButton, gui.resetButton)
    }
  }

  "The bottom panel" should {
    "show the move buttons above the control buttons for the net view" in {
      val (_, gui) = setup()
      gui.bottomPanel.contents.toList shouldBe List(gui.movePanel, gui.controlPanel)
    }
    "only show the control buttons for the animated view" in {
      val (_, gui) = setup(view = AnimatedCubeView(animate = false))
      gui.bottomPanel.contents.toList shouldBe List(gui.controlPanel)
    }
  }

  "The main panel" should {
    "put the status on top, the view in the center and the buttons below" in {
      val (_, gui) = setup()
      gui.mainPanel.layout(gui.statusLabel) shouldBe BorderPanel.Position.North
      gui.mainPanel.layout(gui.cubeView)    shouldBe BorderPanel.Position.Center
      gui.mainPanel.layout(gui.bottomPanel) shouldBe BorderPanel.Position.South
    }
    "contain exactly three components" in {
      val (_, gui) = setup()
      gui.mainPanel.contents.length shouldBe 3
    }
  }

  // ---------- window (needs a screen) ----------

  "The frame" should {
    "have the right title, size and content" in {
      assume(!java.awt.GraphicsEnvironment.isHeadless, "no screen available")
      val (_, gui) = setup()
      gui.frame.title shouldBe "Rubik's Cube"
      gui.frame.preferredSize shouldBe new java.awt.Dimension(900, 750)
      gui.frame.contents.head shouldBe gui.mainPanel
      gui.frame.dispose()
    }
  }

  "run" should {
    "show the window and the current game" in {
      assume(!java.awt.GraphicsEnvironment.isHeadless, "no screen available")
      val start = Game().move(m("R"))
      val (_, gui) = setup(start)
      gui.run()
      waitForEdt()
      gui.frame.visible shouldBe true
      gui.cubeView.currentGame shouldBe start
      gui.statusLabel.text shouldBe "Moves: 1"
      gui.frame.dispose()
    }
  }
