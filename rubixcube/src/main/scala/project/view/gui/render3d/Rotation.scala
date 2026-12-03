package project.view.gui.render3d

object Rotation:
  // rotates p around the unit vector axis (through the origin) by angle (radians).
  // positive angle = counter clockwise when looking from the tip of the axis
  def around(p: Vec3, axis: Vec3, angle: Double): Vec3 =
    val cos = math.cos(angle)
    val sin = math.sin(angle)
    p * cos + axis.cross(p) * sin + axis * (axis.dot(p) * (1 - cos))
