package project.view.gui

import java.awt.Graphics2D
import project.model.{Game, Move}

// 3D cube with animated moves (placeholder)
class AnimatedCubeView extends CubeView:
  private var animating: Option[Move] = None

  def currentAnimation: Option[Move] = animating

  // later: start a timer that turns the layer of this move step by step
  override protected def onShow(newGame: Game): Unit =
    animating = newGame.lastMove

  override protected def paintComponent(g: Graphics2D): Unit =
    super.paintComponent(g)
    drawCenteredText(g, AnimatedCubeView.placeholder)

object AnimatedCubeView:
  val placeholder = "Animated 3D view - coming soon"
