package project.view.gui

import java.awt.Graphics2D

// 3D cube, rotatable with the mouse (placeholder)
class Cube3DView extends CubeView:
  override protected def paintComponent(g: Graphics2D): Unit =
    super.paintComponent(g)
    drawCenteredText(g, Cube3DView.placeholder)

object Cube3DView:
  val placeholder = "3D view - coming soon"
