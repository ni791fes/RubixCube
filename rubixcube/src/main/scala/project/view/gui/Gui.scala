package project.view.gui

import scala.swing.*
import project.model.{Game, Move, RandomScramble}
import project.controller.{Action, Controller}
import project.view.UI

class Gui(controller: Controller, view: CubeView = NetView()) extends UI:

  // views like the animated 3D cube turn layers themselves
  view.moveHandler = move => controller.handle(Action.DoMove(move))

  private[gui] def cubeView: CubeView = view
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

  private[gui] lazy val movePanel: GridPanel =
    val panel = new GridPanel(3, 6)
    panel.contents ++= moveButtons
    panel

  private[gui] lazy val controlPanel: FlowPanel =
    val panel = new FlowPanel
    panel.contents ++= List(scrambleButton, undoButton, resetButton)
    panel

  private[gui] lazy val bottomPanel: BoxPanel =
    val panel = new BoxPanel(Orientation.Vertical)
    if view.showsMoveButtons then panel.contents += movePanel
    panel.contents += controlPanel
    panel

  private[gui] lazy val mainPanel: BorderPanel =
    val panel = new BorderPanel
    panel.layout(statusLabel) = BorderPanel.Position.North
    panel.layout(view)        = BorderPanel.Position.Center
    panel.layout(bottomPanel) = BorderPanel.Position.South
    panel

  private[gui] lazy val frame: MainFrame =
    val f = new MainFrame
    f.title = "Rubik's Cube"
    f.contents = mainPanel
    f.preferredSize = new Dimension(900, 750)
    f

  def update(game: Game): Unit =
    Swing.onEDT {
      view.show(game)
      statusLabel.text = game.state.statusMessage
    }

  def run(): Unit =
    Swing.onEDT {
      frame.pack()
      frame.centerOnScreen()
      frame.visible = true
    }
    update(controller.game)
