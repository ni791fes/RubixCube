package project.view.gui

// All available cube views (chosen in the start menu)
enum ViewType(val label: String):
  case Net      extends ViewType("Cube net (2D)")
  case ThreeD   extends ViewType("3D cube")
  case Animated extends ViewType("Animated 3D cube")

  def create(): CubeView = this match
    case Net      => NetView()
    case ThreeD   => Cube3DView()
    case Animated => AnimatedCubeView()

object ViewType:
  // "1" -> Net, "2" -> ThreeD, "3" -> Animated, anything else -> None
  def fromInput(input: String): Option[ViewType] =
    input.trim.toIntOption.flatMap(i => values.lift(i - 1))

  def menu: String =
    values.zipWithIndex.map((v, i) => s"${i + 1}) ${v.label}").mkString("  ")
