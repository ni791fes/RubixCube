package project.view.gui.render3d

import project.model.{Face, Move, Turn}

// A layer that is turned by an angle (radians, around the outward face normal)
case class LayerTurn(face: Face, angle: Double)

object LayerTurn:

  // clockwise (seen from outside) = negative angle around the outward normal
  def fullAngle(move: Move): Double = move.turn match
    case Turn.Clockwise        => -math.Pi / 2
    case Turn.Double           => -math.Pi
    case Turn.CounterClockwise => math.Pi / 2

  // slow start, slow end (progress 0..1)
  def ease(progress: Double): Double =
    val t = math.max(0.0, math.min(1.0, progress))
    t * t * (3 - 2 * t)

  def at(move: Move, progress: Double): LayerTurn =
    LayerTurn(move.face, fullAngle(move) * ease(progress))
