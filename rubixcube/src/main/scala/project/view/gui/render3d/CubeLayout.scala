package project.view.gui.render3d

import project.model.{Color, Cube}

// Where every sticker is drawn in the 3D view (in units, before scaling).
// Front faces (U, F, R): curved, around the center.
// Back faces (D, L, B): pulled outwards into the gaps between the front faces,
// so the whole cube looks like a triangle and every face can be seen.
object CubeLayout:

  val power      = 0.8    // bigger front faces
  val faceScale  = 0.94   // gap between faces
  val frontPush  = 0.05   // front faces move away from the center
  val backPush   = 0.04   // back faces move away from the front faces
  val backBend   = 0.22   // how much the back faces are pulled outwards
  val farRadius  = 1.15   // where the outer tip of a back face is
  val samplesPerEdge = 12

  def project(p: Vec3): Vec2 = CornerProjection.project(p, power)

  def isFront(normal: Vec3): Boolean = normal.dot(CornerProjection.viewDir) > 0

  // screen direction from the center to the face
  def faceDirection(normal: Vec3): Vec2 = project(normal * 1.5).normalized

  def push(normal: Vec3): Vec2 =
    faceDirection(normal) * (if isFront(normal) then frontPush else backPush)

  // the 4 corners of the face with this outward normal
  def faceCorners(normal: Vec3): List[Vec3] =
    val axes = List(Vec3(1, 0, 0), Vec3(0, 1, 0), Vec3(0, 0, 1)).filter(a => a.dot(normal) == 0)
    for
      s1 <- List(-1.5, 1.5)
      s2 <- List(-1.5, 1.5)
    yield normal * 1.5 + axes(0) * s1 + axes(1) * s2

  // point on a face -> point on the screen (without push)
  def mapper(normal: Vec3): Vec3 => Vec2 =
    if isFront(normal) then project else backMapper(normal)

  // A back face is drawn as a patch between 4 borders (Coons patch):
  // two borders start at the corner next to the front faces ("near") and
  // follow the real cube edges, bent outwards; the outer tip is fixed.
  private def backMapper(normal: Vec3): Vec3 => Vec2 =
    val corners    = faceCorners(normal)
    val near       = corners.maxBy(_.dot(CornerProjection.viewDir))
    val neighbours = corners.filter(c => (c - near).length == 3)
    val a   = neighbours(0) - near
    val b   = neighbours(1) - near
    val dir = faceDirection(normal)

    def edgeA(t: Double): Vec2 = project(near + a * t) + dir * (backBend * t)
    def edgeB(t: Double): Vec2 = project(near + b * t) + dir * (backBend * t)

    val p00 = edgeA(0)
    val p10 = edgeA(1)
    val p01 = edgeB(1)
    val p11 = dir * farRadius

    p =>
      val u = (p - near).dot(a) / a.dot(a)
      val w = (p - near).dot(b) / b.dot(b)
      val c0 = edgeA(u)
      val c1 = p01 + (p11 - p01) * u
      val d0 = edgeB(w)
      val d1 = p10 + (p11 - p10) * w
      c0 * (1 - w) + c1 * w + d0 * (1 - u) + d1 * u -
        (p00 * ((1 - u) * (1 - w)) + p10 * (u * (1 - w)) + p01 * ((1 - u) * w) + p11 * (u * w))

  // screen position of any point on a face (with push)
  def place(p: Vec3, normal: Vec3): Vec2 = mapper(normal)(p) + push(normal)

  // the curved outline of a sticker
  def outline(sticker: Sticker3D): List[Vec2] =
    val m = mapper(sticker.normal)
    val offset = push(sticker.normal)
    val cs = sticker.corners
    for
      i <- (0 until 4).toList
      a = cs(i)
      b = cs((i + 1) % 4)
      k <- (0 until samplesPerEdge).toList
    yield m(a + (b - a) * (k.toDouble / samplesPerEdge)) + offset

  // all stickers of the cube with their outlines
  def stickers(cube: Cube): List[(List[Vec2], Color)] =
    CubeGeometry.stickers(cube, faceScale).map(s => (outline(s), s.color))
