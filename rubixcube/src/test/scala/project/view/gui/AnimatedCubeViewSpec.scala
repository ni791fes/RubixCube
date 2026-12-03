package project.view.gui

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*
import project.view.gui.render3d.*
import java.awt.event.{InputEvent, MouseEvent}
import ViewTestHelpers.*
import org.scalatest.concurrent.Eventually.*
import org.scalatest.time.{Millis, Seconds, Span}

class AnimatedCubeViewSpec extends AnyWordSpec with Matchers:

  val eps = 1e-9
  def m(s: String): Move = Move.fromString(s).get

  val afterR = Game().move(m("R"))

  // view without timer and with a fixed size
  def newView(): AnimatedCubeView =
    val v = AnimatedCubeView(animate = false)
    v.peer.setSize(CubeView.width, CubeView.height)
    v

  def centerOf(points: List[Vec2]): Vec2 = points.reduce(_ + _) * (1.0 / points.length)

  // pixel position of the center of a visible sticker
  def pixelOf(v: AnimatedCubeView, cubie: Vec3, normal: Vec3): (Int, Int) =
    val poly = v.currentPolygons.find(p => p.color.isDefined && p.cubie == cubie && p.normal == normal).get
    val (x, y) = v.toPixels(centerOf(poly.points))
    (x.round.toInt, y.round.toInt)

  // send a real AWT mouse event to the view (goes through listenTo / reactions)
  def mouse(v: AnimatedCubeView, id: Int, x: Int, y: Int): Unit =
    val modifiers = if id == MouseEvent.MOUSE_DRAGGED then InputEvent.BUTTON1_DOWN_MASK else 0
    v.peer.dispatchEvent(
      new MouseEvent(v.peer, id, System.currentTimeMillis, modifiers, x, y, 1, false, MouseEvent.BUTTON1))

  // ---------- constants ----------

  "AnimatedCubeView" should {
    "have the exact constants" in {
      AnimatedCubeView.scaleFactor shouldBe 0.33
      AnimatedCubeView.frameMillis shouldBe 15
      AnimatedCubeView.quarterTurnMillis shouldBe 200.0
    }
    "take 200 ms for a quarter turn and 300 ms for a double turn" in {
      AnimatedCubeView.durationFor(m("R")) shouldBe 200.0
      AnimatedCubeView.durationFor(m("R'")) shouldBe 200.0
      AnimatedCubeView.durationFor(m("R2")) shouldBe 300.0
    }
    "not need move buttons" in {
      newView().showsMoveButtons shouldBe false
    }
    "be a CubeView" in {
      newView() shouldBe a[CubeView]
    }
    "start with the default camera, no animation and no grab" in {
      val v = newView()
      v.camera shouldBe Camera.default
      v.currentAnimation shouldBe None
      v.currentProgress shouldBe None
      v.isGrabbingSticker shouldBe false
    }
  }

  // ---------- animation ----------

  "show" should {
    "start an animation for a single move" in {
      val v = newView()
      v.show(afterR)
      v.currentAnimation shouldBe Some(m("R"))
      v.currentProgress shouldBe Some(0.0)
    }
    "not animate a reset, scramble or undo" in {
      val v = newView()
      v.show(afterR.reset)
      v.currentAnimation shouldBe None
      v.show(Game().scramble(SequenceScramble("R U")))
      v.currentAnimation shouldBe None
      v.show(afterR.undo)
      v.currentAnimation shouldBe None
    }
    "stop a running animation when there is no move" in {
      val v = newView()
      v.show(afterR)
      v.show(afterR.reset)
      v.currentAnimation shouldBe None
    }
    "not animate without a history" in {
      val v = newView()
      v.show(Game(Cube.solvedCube, Solved, Nil, Some(m("R"))))
      v.currentAnimation shouldBe None
    }
    "restart with the next move" in {
      val v = newView()
      v.show(afterR)
      v.advance(100)
      v.show(afterR.move(m("U")))
      v.currentAnimation shouldBe Some(m("U"))
      v.currentProgress shouldBe Some(0.0)
    }
  }

  "The timer" should {
    "not run without an animation" in {
      AnimatedCubeView().isRunning shouldBe false
    }
    "start with an animation" in {
      val v = AnimatedCubeView()
      v.show(afterR)
      v.isRunning shouldBe true
      v.show(afterR.reset)
    }
    "not start in test mode (animate = false)" in {
      val v = newView()
      v.show(afterR)
      v.isRunning shouldBe false
    }
    "keep running while the animation is not finished" in {
      val v = AnimatedCubeView()
      v.show(afterR)
      v.advance(20)
      v.isRunning shouldBe true
      v.show(afterR.reset)
    }
    "stop when the animation is finished" in {
      val v = AnimatedCubeView()
      v.show(afterR)
      v.advance(500)
      v.isRunning shouldBe false
    }
    "stop when the next game has no move" in {
      val v = AnimatedCubeView()
      v.show(afterR)
      v.show(afterR.reset)
      v.isRunning shouldBe false
    }
    "run the animation by itself until it is finished" in {
      val v = AnimatedCubeView()
      v.peer.setSize(CubeView.width, CubeView.height)
      v.show(afterR)
      v.currentAnimation shouldBe Some(m("R"))
      // only the timer calls advance here, so it must tick until the end
      eventually(timeout(Span(2, Seconds)), interval(Span(20, Millis))) {
        v.currentAnimation shouldBe None
        v.isRunning shouldBe false
      }
    }
  }

  "advance" should {
    "move the progress forward" in {
      val v = newView()
      v.show(afterR)
      v.advance(50)
      v.currentProgress.get shouldBe (0.25 +- eps)
      v.advance(50)
      v.currentProgress.get shouldBe (0.5 +- eps)
    }
    "use the longer duration for double turns" in {
      val v = newView()
      v.show(Game().move(m("R2")))
      v.advance(150)
      v.currentProgress.get shouldBe (0.5 +- eps)
    }
    "end the animation after the full duration" in {
      val v = newView()
      v.show(afterR)
      v.advance(190)
      v.currentAnimation shouldBe Some(m("R"))
      v.advance(10)
      v.currentAnimation shouldBe None
    }
    "do nothing without an animation" in {
      val v = newView()
      v.advance(100)
      v.currentAnimation shouldBe None
    }
  }

  "currentPolygons" should {
    "draw the cube before the move at the start of the animation" in {
      val v = newView()
      v.show(afterR)
      v.currentPolygons shouldBe Scene.polygons(Cube.solvedCube, Camera.default, Some(LayerTurn.at(m("R"), 0)))
    }
    "draw the turning layer during the animation" in {
      val v = newView()
      v.show(afterR)
      v.advance(100)
      v.currentPolygons shouldBe Scene.polygons(Cube.solvedCube, Camera.default, Some(LayerTurn.at(m("R"), 0.5)))
    }
    "draw the new cube after the animation" in {
      val v = newView()
      v.show(afterR)
      v.advance(500)
      v.currentPolygons shouldBe Scene.polygons(afterR.cube, Camera.default)
    }
    "draw the current cube without animation" in {
      val v = newView()
      v.show(afterR.reset)
      v.currentPolygons shouldBe Scene.polygons(Cube.solvedCube, Camera.default)
    }
  }

  // ---------- screen <-> units ----------

  "toUnits and toPixels" should {
    "use the scale factor" in {
      newView().scale shouldBe 440 * 0.33
    }
    "put the center of the view at 0, 0" in {
      newView().toUnits(280, 220) shouldBe Vec2(0, 0)
      newView().toPixels(Vec2(0, 0)) shouldBe (280.0, 220.0)
    }
    "flip y" in {
      val v = newView()
      v.toUnits(280, 220 - 145).y should be > 0.0
      v.toPixels(Vec2(0, 1))._2 should be < 220.0
    }
    "be inverse to each other" in {
      val v = newView()
      val (x, y) = v.toPixels(v.toUnits(400, 100))
      x shouldBe (400.0 +- eps)
      y shouldBe (100.0 +- eps)
    }
  }

  // ---------- mouse ----------

  "Dragging on the background" should {
    "turn the camera" in {
      val v = newView()
      v.pressAt(5, 5)
      v.isGrabbingSticker shouldBe false
      v.dragTo(25, 15)
      v.camera shouldBe Camera.default.rotatedBy(20, 10)
    }
    "turn the camera step by step" in {
      val v = newView()
      v.pressAt(5, 5)
      v.dragTo(15, 5)
      v.dragTo(35, 5)
      v.camera.yaw shouldBe (Camera.default.rotatedBy(30, 0).yaw +- eps)
    }
    "not turn a layer" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      v.pressAt(5, 5)
      v.dragTo(5, 100)
      v.releaseAt(5, 100)
      moves shouldBe Nil
    }
    "stop after release" in {
      val v = newView()
      v.pressAt(5, 5)
      v.releaseAt(5, 5)
      v.dragTo(100, 100)
      v.camera shouldBe Camera.default
    }
  }

  "Dragging on a sticker" should {
    "grab the sticker" in {
      val v = newView()
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.isGrabbingSticker shouldBe true
    }
    "not turn the camera" in {
      val v = newView()
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.dragTo(x, y - 40)
      v.camera shouldBe Camera.default
    }
    "send R when the right column of the front is pulled up" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.dragTo(x, y - 40)
      v.releaseAt(x, y - 40)
      moves shouldBe List(m("R"))
    }
    "send U' when the top row of the front is pulled right" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      val (x, y) = pixelOf(v, Vec3(0, 1, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.releaseAt(x + 40, y)
      moves shouldBe List(m("U'"))
    }
    "send nothing for a too short drag" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.releaseAt(x, y - 9)
      moves shouldBe Nil
    }
    "send a move for a drag of exactly the minimum length" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.releaseAt(x, y - 10)
      moves shouldBe List(m("R"))
    }
    "send nothing for the middle layer" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      val (x, y) = pixelOf(v, Vec3(0, 0, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.releaseAt(x, y - 40)
      moves shouldBe Nil
    }
    "forget the grab after release" in {
      val v = newView()
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      v.pressAt(x, y)
      v.releaseAt(x, y)
      v.isGrabbingSticker shouldBe false
    }
  }

  "Release without press" should {
    "do nothing" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      v.releaseAt(100, 100)
      moves shouldBe Nil
    }
  }

  // ---------- drawing ----------

  "Painting" should {
    "draw every visible sticker in its color" in {
      val mixed = SequenceScramble("R U F' L2 D B'").scramble(Cube.solvedCube)
      val v = newView()
      v.show(Game(mixed))
      val img = paint(v)
      v.currentPolygons.filter(_.color.isDefined).foreach { p =>
        val (x, y) = v.toPixels(centerOf(p.points))
        withClue(s"sticker ${p.cubie} ${p.normal}: ") {
          img.getRGB(x.round.toInt, y.round.toInt) shouldBe GuiColors.toAwt(p.color.get).getRGB
        }
      }
    }
    "leave the corners of the view empty" in {
      val img = paint(newView())
      img.getRGB(0, 0) shouldBe GuiColors.background.getRGB
      img.getRGB(CubeView.width - 1, CubeView.height - 1) shouldBe GuiColors.background.getRGB
    }
    "draw black bodies while a layer turns" in {
      val v = newView()
      v.show(afterR)
      v.advance(100)
      val img = paint(v)
      val body = GuiColors.body.getRGB
      val found = for
        x <- 0 until img.getWidth by 2
        y <- 0 until img.getHeight by 2
        if img.getRGB(x, y) == body
      yield 1
      found should not be empty
    }
  }

  // ---------- real mouse events ----------

  "Real mouse events" should {
    "turn the camera when dragging the background" in {
      val v = newView()
      mouse(v, MouseEvent.MOUSE_PRESSED, 5, 5)
      mouse(v, MouseEvent.MOUSE_DRAGGED, 25, 15)
      mouse(v, MouseEvent.MOUSE_RELEASED, 25, 15)
      v.camera shouldBe Camera.default.rotatedBy(20, 10)
    }
    "turn a layer when dragging a sticker" in {
      var moves = List.empty[Move]
      val v = newView()
      v.moveHandler = mv => moves = moves :+ mv
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      mouse(v, MouseEvent.MOUSE_PRESSED, x, y)
      mouse(v, MouseEvent.MOUSE_DRAGGED, x, y - 20)
      mouse(v, MouseEvent.MOUSE_RELEASED, x, y - 40)
      moves shouldBe List(m("R"))
      v.camera shouldBe Camera.default
    }
    "grab a sticker on press and forget it on release" in {
      val v = newView()
      val (x, y) = pixelOf(v, Vec3(1, 0, 1), Vec3(0, 0, 1))
      mouse(v, MouseEvent.MOUSE_PRESSED, x, y)
      v.isGrabbingSticker shouldBe true
      mouse(v, MouseEvent.MOUSE_RELEASED, x, y)
      v.isGrabbingSticker shouldBe false
    }
  }
