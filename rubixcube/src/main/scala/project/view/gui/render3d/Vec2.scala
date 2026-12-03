package project.view.gui.render3d

// A point or direction on the screen (y points up)
case class Vec2(x: Double, y: Double):
  def +(o: Vec2): Vec2 = Vec2(x + o.x, y + o.y)
  def -(o: Vec2): Vec2 = Vec2(x - o.x, y - o.y)
  def *(s: Double): Vec2 = Vec2(x * s, y * s)

  def length: Double = math.hypot(x, y)

  def normalized: Vec2 = this * (1.0 / length)
