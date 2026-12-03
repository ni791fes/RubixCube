package project.view.gui

import project.model.Color

// Colors shared by all cube views
object GuiColors:
  val background: java.awt.Color = java.awt.Color.DARK_GRAY
  val border: java.awt.Color      = java.awt.Color.BLACK
  val text: java.awt.Color        = java.awt.Color.WHITE
  val body: java.awt.Color        = new java.awt.Color(20, 20, 20)

  def toAwt(color: Color): java.awt.Color = color match
    case Color.White  => java.awt.Color.WHITE
    case Color.Yellow => java.awt.Color.YELLOW
    case Color.Green  => new java.awt.Color(0, 170, 0)
    case Color.Blue   => new java.awt.Color(0, 70, 200)
    case Color.Red    => new java.awt.Color(200, 0, 0)
    case Color.Orange => new java.awt.Color(255, 140, 0)
