package project.view.gui

import java.awt.{BasicStroke, Dimension, Graphics2D, RenderingHints}
import scala.swing.Panel
import project.model.{Color, Cube}

// Placeholder: draws the 2D net. Will be replaced by the 3D cube later.
class CubePanel extends Panel:
  private val cellSize = 40
  private var cube: Cube = Cube.solvedCube

  preferredSize = new Dimension(14 * cellSize, 11 * cellSize)
  background = java.awt.Color.DARK_GRAY

  def show(newCube: Cube): Unit =
    cube = newCube
    repaint()

  // same layout as the TUI net: (face, originRow, originCol)
  private def layout: List[(List[List[Color]], Int, Int)] = List(
    (cube.g, 4, 1), (cube.w, 4, 4), (cube.b, 4, 7),
    (cube.y, 4, 10), (cube.o, 1, 4), (cube.r, 7, 4)
  )

  override protected def paintComponent(g: Graphics2D): Unit =
    super.paintComponent(g)
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
    g.setStroke(new BasicStroke(2))
    for
      (face, originRow, originCol) <- layout
      (row, r)                     <- face.zipWithIndex
      (color, c)                   <- row.zipWithIndex
    do
      val x = (originCol + c) * cellSize
      val y = (originRow + r) * cellSize
      g.setColor(toAwt(color))
      g.fillRect(x, y, cellSize, cellSize)
      g.setColor(java.awt.Color.BLACK)
      g.drawRect(x, y, cellSize, cellSize)

  private def toAwt(color: Color): java.awt.Color = color match
    case Color.White  => java.awt.Color.WHITE
    case Color.Yellow => java.awt.Color.YELLOW
    case Color.Green  => new java.awt.Color(0, 170, 0)
    case Color.Blue   => new java.awt.Color(0, 70, 200)
    case Color.Red    => new java.awt.Color(200, 0, 0)
    case Color.Orange => new java.awt.Color(255, 140, 0)
