package project.view.gui

import scala.swing.*
import project.model.{Game, Move, RandomScramble}
import project.controller.{Action, Controller}
import project.view.UI

class Gui(controller: Controller) extends UI:

  private[gui] lazy val cubePanel   = new CubePanel
  private[gui] lazy val statusLabel = new Label(" ")

  private def moveButton(name: String): Button =
    Button(name) {
      Move.fromString(name).foreach(move => controller.handle(Action.DoMove(move)))
    }

  private[gui] lazy val moveButtons: List[Button] =
    List("", "'", "2").flatMap { suffix =>
      List("U", "D", "F", "B", "L", "R").map(face => moveButton(face + suffix))
    }

  private[gui] lazy val scrambleButton =
    Button("Scramble")(controller.handle(Action.Scramble(RandomScramble)))
  private[gui] lazy val undoButton  = Button("Undo")(controller.handle(Action.Undo))
  private[gui] lazy val resetButton = Button("Reset")(controller.handle(Action.Reset))

  private lazy val movePanel: GridPanel =
    val panel = new GridPanel(3, 6)
    panel.contents ++= moveButtons
    panel

  private lazy val controlPanel: FlowPanel =
    val panel = new FlowPanel
    panel.contents ++= List(scrambleButton, undoButton, resetButton)
    panel

  private lazy val bottomPanel: BoxPanel =
    val panel = new BoxPanel(Orientation.Vertical)
    panel.contents ++= List(movePanel, controlPanel)
    panel

  private lazy val mainPanel: BorderPanel =
    val panel = new BorderPanel
    panel.layout(statusLabel) = BorderPanel.Position.North
    panel.layout(cubePanel)   = BorderPanel.Position.Center
    panel.layout(bottomPanel) = BorderPanel.Position.South
    panel

  private lazy val frame: MainFrame =
    val f = new MainFrame
    f.title = "Rubik's Cube"
    f.contents = mainPanel
    f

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
