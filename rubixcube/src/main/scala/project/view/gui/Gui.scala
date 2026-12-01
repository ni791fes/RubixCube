package project.view.gui

import scala.swing.*
import project.model.{Game, Move, RandomScramble}
import project.controller.{Action, Controller}
import project.view.UI

class Gui(controller: Controller) extends UI:

  private lazy val cubePanel   = new CubePanel
  private lazy val statusLabel = new Label(" ")

  private def moveButton(name: String): Button =
    Button(name) {
      Move.fromString(name).foreach(move => controller.handle(Action.DoMove(move)))
    }

  // 3 rows: U D F B L R / U' D' ... / U2 D2 ...
  private lazy val movePanel = new GridPanel(3, 6) {
    contents ++= List("", "'", "2").flatMap { suffix =>
      List("U", "D", "F", "B", "L", "R").map(face => moveButton(face + suffix))
    }
  }

  private lazy val controlPanel = new FlowPanel {
    contents += Button("Scramble")(controller.handle(Action.Scramble(RandomScramble)))
    contents += Button("Undo")(controller.handle(Action.Undo))
    contents += Button("Reset")(controller.handle(Action.Reset))
  }

  private lazy val frame = new MainFrame {
    title = "Rubik's Cube"
    contents = new BorderPanel {
      layout(statusLabel) = BorderPanel.Position.North
      layout(cubePanel)   = BorderPanel.Position.Center
      layout(new BoxPanel(Orientation.Vertical) {
        contents += movePanel
        contents += controlPanel
      }) = BorderPanel.Position.South
    }
  }

  // called by the controller, maybe from the TUI thread -> switch to Swing thread
  def update(game: Game): Unit =
    Swing.onEDT {
      cubePanel.show(game.cube)
      statusLabel.text = game.state.statusMessage
    }

  def run(): Unit =
    Swing.onEDT {
      frame.pack()
      frame.centerOnScreen()
      frame.visible = true
    }
    update(controller.game)
