package project.view.gui.render3d

import project.model.{Color, Cube}

// One sticker in 3D: 4 corners (in order around the sticker), its color
// and the outward normal of the face it belongs to
case class Sticker3D(corners: List[Vec3], color: Color, normal: Vec3)

// Builds the 54 stickers of a cube in 3D.
// The cube goes from -1.5 to 1.5 on every axis, every cubie has size 1.
// Orientation: white up (+y), green front (+z), red right (+x).
object CubeGeometry:

  // Same layout as the 2D net (white in front):
  // (face getter, normal, direction of the columns, direction of the rows)
  private val netFaces: List[(Cube => List[List[Color]], Vec3, Vec3, Vec3)] = List(
    (_.w, Vec3(0, 0, 1),  Vec3(1, 0, 0),  Vec3(0, -1, 0)),
    (_.o, Vec3(0, 1, 0),  Vec3(1, 0, 0),  Vec3(0, 0, 1)),
    (_.r, Vec3(0, -1, 0), Vec3(1, 0, 0),  Vec3(0, 0, -1)),
    (_.g, Vec3(-1, 0, 0), Vec3(0, 0, 1),  Vec3(0, -1, 0)),
    (_.b, Vec3(1, 0, 0),  Vec3(0, 0, -1), Vec3(0, -1, 0)),
    (_.y, Vec3(0, 0, -1), Vec3(-1, 0, 0), Vec3(0, -1, 0))
  )

  // net coordinates (white front) -> standard orientation (white up, green front)
  def toStandard(v: Vec3): Vec3 = Vec3(-v.y, v.z, -v.x)

  // faceScale < 1 shrinks every face around its center:
  // stickers of one face still touch, but there is a gap between faces
  def stickers(cube: Cube, faceScale: Double = 1.0): List[Sticker3D] =
    for
      (face, normal, right, down) <- netFaces
      r                           <- (0 until 3).toList
      c                           <- (0 until 3).toList
    yield
      val half   = 0.5 * faceScale
      val center = normal * 1.5 + (right * (c - 1) + down * (r - 1)) * faceScale
      val corners = List(
        center - right * half - down * half,
        center + right * half - down * half,
        center + right * half + down * half,
        center - right * half + down * half
      ).map(toStandard)
      Sticker3D(corners, face(cube)(r)(c), toStandard(normal))
