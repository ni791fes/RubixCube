package project.view.gui.render3d

import project.model.{Color, Cube, Face}

// One face of a small cube: its outward normal and the sticker color
// (None = inner face, drawn black)
case class CubieFace(normal: Vec3, color: Option[Color])

// One of the 27 small cubes. position: every coordinate is -1, 0 or 1
case class Cubie(position: Vec3, faces: List[CubieFace])

object Cubies:

  val normals: List[Vec3] = List(
    Vec3(1, 0, 0), Vec3(-1, 0, 0), Vec3(0, 1, 0),
    Vec3(0, -1, 0), Vec3(0, 0, 1), Vec3(0, 0, -1)
  )

  // outward normal of the face a move turns (white up, green front, red right)
  def faceNormal(face: Face): Vec3 = face match
    case Face.U => Vec3(0, 1, 0)
    case Face.D => Vec3(0, -1, 0)
    case Face.F => Vec3(0, 0, 1)
    case Face.B => Vec3(0, 0, -1)
    case Face.R => Vec3(1, 0, 0)
    case Face.L => Vec3(-1, 0, 0)

  // does the cubie at this position turn with this face?
  def inLayer(position: Vec3, face: Face): Boolean =
    position.dot(faceNormal(face)) == 1

  private def key(v: Vec3): (Long, Long, Long) =
    (math.round(v.x), math.round(v.y), math.round(v.z))

  def build(cube: Cube): List[Cubie] =
    val colors = CubeGeometry.stickers(cube).map { s =>
      val center = s.corners.reduce(_ + _) * 0.25
      (key(center - s.normal * 0.5), key(s.normal)) -> s.color
    }.toMap
    for
      x <- List(-1, 0, 1)
      y <- List(-1, 0, 1)
      z <- List(-1, 0, 1)
    yield
      val position = Vec3(x, y, z)
      Cubie(position, normals.map(n => CubieFace(n, colors.get((key(position), key(n))))))
