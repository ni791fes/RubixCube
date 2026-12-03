package project.view.gui

import java.awt.{Dimension, Graphics2D}
import scala.swing.Panel
import project.model.{Game, Move}

// Every way to display the cube in the GUI.
// show is a Template Method: fixed flow, views can hook in with onShow.
abstract class CubeView extends Panel:
  private var game: Game = Game()

  preferredSize = new Dimension(CubeView.width, CubeView.height)
  background = GuiColors.background

  // set by the Gui: called when the user turns a layer directly in the view
  var moveHandler: Move => Unit = _ => ()

  // false if the view has its own way to turn layers (then no move buttons are needed)
  def showsMoveButtons: Boolean = true

  def currentGame: Game = game

  final def show(newGame: Game): Unit =
    game = newGame
    onShow(newGame)
    repaint()

  // hook: e.g. start an animation for newGame.lastMove
  protected def onShow(newGame: Game): Unit = ()

  protected def drawCenteredText(g: Graphics2D, text: String): Unit =
    g.setColor(GuiColors.text)
    val metrics = g.getFontMetrics
    val x = (size.width - metrics.stringWidth(text)) / 2
    val y = size.height / 2
    g.drawString(text, x, y)

object CubeView:
  val width  = 560
  val height = 440
