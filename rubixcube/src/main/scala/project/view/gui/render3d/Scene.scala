package project.view.gui.render3d

import java.awt.geom.Path2D
import project.model.{Color, Cube}

// A polygon on the screen. color None = black cubie body.
// cubie and normal tell which sticker it is (in the unturned cube).
case class Polygon(points: List[Vec2], color: Option[Color], cubie: Vec3, normal: Vec3)

object Scene:
  val bodyHalf    = 0.5
  val stickerHalf = 0.42

  // the two positive axis directions that lie in a face with this normal
  def tangents(normal: Vec3): List[Vec3] =
    List(Vec3(1, 0, 0), Vec3(0, 1, 0), Vec3(0, 0, 1)).filter(t => t.dot(normal) == 0)

  // the 4 corners of a square with this center and normal
  def square(center: Vec3, normal: Vec3, half: Double): List[Vec3] =
    val t1 = tangents(normal)(0)
    val t2 = tangents(normal)(1)
    List(
      center - t1 * half - t2 * half,
      center + t1 * half - t2 * half,
      center + t1 * half + t2 * half,
      center - t1 * half + t2 * half
    )

  // all visible polygons, ordered from back to front
  def polygons(cube: Cube, camera: Camera, turn: Option[LayerTurn] = None): List[Polygon] =
    val placed = Cubies.build(cube).map { cubie =>
      val move: Vec3 => Vec3 = turn match
        case Some(t) if Cubies.inLayer(cubie.position, t.face) =>
          p => Rotation.around(p, Cubies.faceNormal(t.face), t.angle)
        case _ => p => p
      val depth = (Camera.position - camera.toCamera(move(cubie.position))).length
      (depth, cubiePolygons(cubie, camera, move))
    }
    placed.sortBy(-_._1).flatMap(_._2)

  private def cubiePolygons(cubie: Cubie, camera: Camera, move: Vec3 => Vec3): List[Polygon] =
    cubie.faces.flatMap { face =>
      val center = cubie.position + face.normal * 0.5
      val turnedCenter = move(center)
      val turnedNormal = move(cubie.position + face.normal) - move(cubie.position)
      if !camera.sees(turnedCenter, turnedNormal) then Nil
      else
        def poly(half: Double, color: Option[Color]) =
          Polygon(square(center, face.normal, half).map(p => camera.project(move(p))),
                  color, cubie.position, face.normal)
        poly(bodyHalf, None) :: face.color.map(c => poly(stickerHalf, Some(c))).toList
    }

  // is the point inside the polygon?
  def contains(points: List[Vec2], p: Vec2): Boolean = points match
    case Nil => false
    case first :: rest =>
      val path = new Path2D.Double()
      path.moveTo(first.x, first.y)
      rest.foreach(q => path.lineTo(q.x, q.y))
      path.closePath()
      path.contains(p.x, p.y)

  // the front most sticker under the point
  def stickerAt(polygons: List[Polygon], p: Vec2): Option[Polygon] =
    polygons.filter(_.color.isDefined).findLast(poly => contains(poly.points, p))
