package project.view.gui.render3d

// A point or direction in 3D
case class Vec3(x: Double, y: Double, z: Double):
  def +(o: Vec3): Vec3 = Vec3(x + o.x, y + o.y, z + o.z)
  def -(o: Vec3): Vec3 = Vec3(x - o.x, y - o.y, z - o.z)
  def *(s: Double): Vec3 = Vec3(x * s, y * s, z * s)

  def dot(o: Vec3): Double = x * o.x + y * o.y + z * o.z

  def cross(o: Vec3): Vec3 =
    Vec3(y * o.z - z * o.y, z * o.x - x * o.z, x * o.y - y * o.x)

  def length: Double = math.sqrt(this.dot(this))

  def normalized: Vec3 = this * (1.0 / length)
