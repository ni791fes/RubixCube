package project.view.gui

import java.awt.{BasicStroke, Graphics2D, RenderingHints}
import project.model.{Color, Cube}

// 2D cube net, same layout as the TUI
class NetView extends CubeView:
  import NetView.*

  // (face, originRow, originCol)
  private def layout(cube: Cube): List[(List[List[Color]], Int, Int)] = List(
    (cube.g, 4, 1), (cube.w, 4, 4), (cube.b, 4, 7),
    (cube.y, 4, 10), (cube.o, 1, 4), (cube.r, 7, 4)
  )

  override protected def paintComponent(g: Graphics2D): Unit =
    super.paintComponent(g)
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
    g.setStroke(new BasicStroke(2))
    for
      (face, originRow, originCol) <- layout(currentGame.cube)
      (row, r)                     <- face.zipWithIndex
      (color, c)                   <- row.zipWithIndex
    do
      val x = (originCol + c) * cellSize
      val y = (originRow + r) * cellSize
      g.setColor(GuiColors.toAwt(color))
      g.fillRect(x, y, cellSize, cellSize)
      g.setColor(GuiColors.border)
      g.drawRect(x, y, cellSize, cellSize)

object NetView:
  val cellSize = 40
