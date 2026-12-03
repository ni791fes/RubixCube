package project.view.gui

import java.awt.{BasicStroke, Graphics2D, RenderingHints}
import javax.swing.Timer
import scala.swing.event.{MouseDragged, MousePressed, MouseReleased}
import project.model.{Cube, Game, Move, Turn}
import project.view.gui.render3d.*

// Real 3D cube:
// - drag on the background: turn the camera around the cube
// - drag on a sticker: turn that layer (outer layers only)
// - every single move is animated
// animate = false is for tests: then the animation only runs with advance(...)
class AnimatedCubeView(animate: Boolean = true) extends CubeView:
  import AnimatedCubeView.*

  private var cameraState: Camera = Camera.default
  private var animation: Option[Animation] = None
  private var grab: Option[Grab] = None

  private val timer = new Timer(frameMillis, _ => advance(frameMillis))

  override def showsMoveButtons: Boolean = false

  def camera: Camera = cameraState
  def currentAnimation: Option[Move] = animation.map(_.move)
  def currentProgress: Option[Double] = animation.map(_.progress)
  def isGrabbingSticker: Boolean = grab.exists(_.sticker.isDefined)
  def isRunning: Boolean = timer.isRunning

  // ---------- animation ----------

  // a single move: animate from the cube before the move
  override protected def onShow(newGame: Game): Unit =
    (newGame.lastMove, newGame.history.headOption) match
      case (Some(move), Some((before, _))) =>
        animation = Some(Animation(before, move, 0.0))
        if animate then timer.start()
      case _ =>
        animation = None
        timer.stop()

  // moves the animation forward by ms milliseconds
  def advance(ms: Double): Unit =
    animation = animation.flatMap { a =>
      val next = a.progress + ms / durationFor(a.move)
      if next >= 1.0 then None else Some(a.copy(progress = next))
    }
    if animation.isEmpty then timer.stop()
    repaint()

  // everything that is drawn right now, back to front
  def currentPolygons: List[Polygon] = animation match
    case Some(a) => Scene.polygons(a.before, cameraState, Some(LayerTurn.at(a.move, a.progress)))
    case None    => Scene.polygons(currentGame.cube, cameraState)

  // ---------- screen <-> units ----------

  def scale: Double = math.min(size.width, size.height) * scaleFactor

  def toUnits(x: Int, y: Int): Vec2 =
    Vec2((x - size.width / 2.0) / scale, (size.height / 2.0 - y) / scale)

  def toPixels(p: Vec2): (Double, Double) =
    (size.width / 2.0 + p.x * scale, size.height / 2.0 - p.y * scale)

  // ---------- mouse ----------

  def pressAt(x: Int, y: Int): Unit =
    val hit = Scene.stickerAt(Scene.polygons(currentGame.cube, cameraState), toUnits(x, y))
    grab = Some(Grab(x, y, x, y, hit))

  def dragTo(x: Int, y: Int): Unit =
    grab.foreach { g =>
      if g.sticker.isEmpty then
        cameraState = cameraState.rotatedBy(x - g.lastX, y - g.lastY)
        repaint()
      grab = Some(g.copy(lastX = x, lastY = y))
    }

  def releaseAt(x: Int, y: Int): Unit =
    grab.foreach { g =>
      g.sticker.foreach { s =>
        val drag = Vec2(x - g.startX, g.startY - y)
        if drag.length >= DragLogic.minDrag then
          DragLogic.moveFor(s.cubie, s.normal, drag, cameraState).foreach(moveHandler)
      }
    }
    grab = None

  listenTo(mouse.clicks, mouse.moves)
  reactions += {
    case e: MousePressed  => pressAt(e.point.x, e.point.y)
    case e: MouseDragged  => dragTo(e.point.x, e.point.y)
    case e: MouseReleased => releaseAt(e.point.x, e.point.y)
  }

  // ---------- drawing ----------

  override protected def paintComponent(g: Graphics2D): Unit =
    super.paintComponent(g)
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
    g.setStroke(new BasicStroke(1.2f))
    currentPolygons.foreach { poly =>
      val path = Cube3DView.toPath(poly.points.map(toPixels))
      g.setColor(poly.color.map(GuiColors.toAwt).getOrElse(GuiColors.body))
      g.fill(path)
      g.setColor(GuiColors.border)
      g.draw(path)
    }

object AnimatedCubeView:
  val scaleFactor       = 0.33
  val frameMillis       = 15
  val quarterTurnMillis = 200.0

  def durationFor(move: Move): Double =
    if move.turn == Turn.Double then 1.5 * quarterTurnMillis else quarterTurnMillis

  case class Animation(before: Cube, move: Move, progress: Double)

  // a mouse press: where it started, where the mouse was last, which sticker (if any)
  case class Grab(startX: Int, startY: Int, lastX: Int, lastY: Int, sticker: Option[Polygon])
