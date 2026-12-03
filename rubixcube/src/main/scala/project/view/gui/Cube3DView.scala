package project.view.gui

import java.awt.{BasicStroke, Graphics2D, RenderingHints}
import java.awt.geom.Path2D
import project.view.gui.render3d.{CubeLayout, Vec2}

// Static 3D view: all 6 faces in one picture.
// Front faces (U, F, R) in the middle, back faces (D, B, L) around them.
class Cube3DView extends CubeView:
  import Cube3DView.*

  override protected def paintComponent(g: Graphics2D): Unit =
    super.paintComponent(g)
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
    g.setStroke(new BasicStroke(1.5f))
    val scale = math.min(size.width, size.height) * scaleFactor
    val cx = size.width / 2.0
    val cy = size.height / 2.0
    CubeLayout.stickers(currentGame.cube).foreach { (outline, color) =>
      val path = toPath(outline.map(p => toScreen(p, cx, cy, scale)))
      g.setColor(GuiColors.toAwt(color))
      g.fill(path)
      g.setColor(GuiColors.border)
      g.draw(path)
    }

object Cube3DView:
  val scaleFactor = 0.38

  // layout units (y up) -> pixels (y down)
  def toScreen(p: Vec2, cx: Double, cy: Double, scale: Double): (Double, Double) =
    (cx + p.x * scale, cy - p.y * scale)

  def toPath(points: List[(Double, Double)]): Path2D.Double =
    val path = new Path2D.Double()
    points match
      case (x0, y0) :: rest =>
        path.moveTo(x0, y0)
        rest.foreach((x, y) => path.lineTo(x, y))
        path.closePath()
      case Nil => ()
    path
