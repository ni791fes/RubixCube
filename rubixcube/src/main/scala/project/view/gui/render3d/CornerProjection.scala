package project.view.gui.render3d

// Looks at the U-F-R corner. The cube is "inflated" to a sphere, then the
// sphere is flattened onto a disk (like a world map).
// The front corner lands in the center.
object CornerProjection:

  val viewDir: Vec3 = Vec3(1, 1, 1).normalized

  private val up = Vec3(0, 1, 0)

  val screenRight: Vec3 = up.cross(viewDir).normalized
  val screenUp: Vec3    = viewDir.cross(screenRight)

  // point on the cube -> point on the screen (x to the right, y up)
  // radius = (angle to the view direction / pi) ^ power
  // power < 1 makes the front faces bigger
  def project(p: Vec3, power: Double = 1.0): Vec2 =
    val d = p.normalized
    val angle = math.acos(math.max(-1.0, math.min(1.0, d.dot(viewDir))))
    val direction = math.atan2(d.dot(screenUp), d.dot(screenRight))
    Vec2(math.cos(direction), math.sin(direction)) * math.pow(angle / math.Pi, power)
