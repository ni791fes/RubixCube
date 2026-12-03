package project.view.gui.render3d

// Camera that looks at the cube center from a fixed distance.
// yaw turns the cube around the vertical axis, pitch tilts it.
case class Camera(yaw: Double, pitch: Double):
  import Camera.*

  // world -> camera space (camera looks along -z)
  def toCamera(p: Vec3): Vec3 =
    val x1 = p.x * math.cos(yaw) + p.z * math.sin(yaw)
    val z1 = -p.x * math.sin(yaw) + p.z * math.cos(yaw)
    val y2 = p.y * math.cos(pitch) - z1 * math.sin(pitch)
    val z2 = p.y * math.sin(pitch) + z1 * math.cos(pitch)
    Vec3(x1, y2, z2)

  // world -> screen (perspective, y up)
  def project(p: Vec3): Vec2 =
    val c = toCamera(p)
    val f = focal / (distance - c.z)
    Vec2(c.x * f, c.y * f)

  // is a face with this center and outward normal turned towards the camera?
  def sees(faceCenter: Vec3, normal: Vec3): Boolean =
    val n = toCamera(faceCenter + normal) - toCamera(faceCenter)
    n.dot(position - toCamera(faceCenter)) > 0

  // mouse moved by (dx, dy) pixels (dy > 0 = down)
  def rotatedBy(dx: Double, dy: Double): Camera =
    Camera(yaw + dx * sensitivity, math.max(-maxPitch, math.min(maxPitch, pitch + dy * sensitivity)))

object Camera:
  val distance    = 10.0
  val focal       = 4.0
  val sensitivity = 0.01
  val maxPitch    = 1.5
  val position    = Vec3(0, 0, distance)    // in camera space

  // looking at the U-F-R corner: white on top, green left, red right
  val default: Camera = Camera(-math.Pi / 4, math.Pi / 6)
