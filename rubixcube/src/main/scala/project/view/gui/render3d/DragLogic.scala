package project.view.gui.render3d

import project.model.{Face, Move, Turn}

// Which move does a mouse drag on a sticker mean?
object DragLogic:

  // minimum drag length in pixels
  val minDrag = 10.0

  // cubie, normal: the grabbed sticker. drag: mouse movement on the screen (y up)
  def moveFor(cubie: Vec3, normal: Vec3, drag: Vec2, camera: Camera): Option[Move] =
    val center = cubie + normal * 0.5
    // the two directions along the face, and how much the drag goes along each
    // (a direction that points straight at the camera is skipped)
    val scored = Scene.tangents(normal).flatMap { t =>
      val s = camera.project(center + t * 0.5) - camera.project(center)
      if s.length == 0 then None
      else Some((t, (drag.x * s.x + drag.y * s.y) / s.length))
    }
    scored.maxByOption((_, sc) => math.abs(sc)).flatMap { (tangent, score) =>
      val direction  = tangent * math.signum(score)        // where the sticker moves
      val axis       = normal.cross(direction)             // turning around this axis
      val layerAxis  = absolute(axis)
      // middle layer or no drag: faceNormal is (0, 0, 0) -> no face -> no move
      val faceNormal = layerAxis * math.signum(cubie.dot(layerAxis))
      val turn = if axis == faceNormal then Turn.CounterClockwise else Turn.Clockwise
      faceFor(faceNormal).map(face => Move(face, turn))
    }

  private def absolute(v: Vec3): Vec3 = Vec3(math.abs(v.x), math.abs(v.y), math.abs(v.z))

  def faceFor(normal: Vec3): Option[Face] =
    Face.values.find(f => Cubies.faceNormal(f) == normal)
