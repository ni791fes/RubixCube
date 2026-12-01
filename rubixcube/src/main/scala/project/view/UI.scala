package project.view

import project.model.Game
import project.util.Observer

// Common interface for TUI and GUI
trait UI extends Observer[Game]:
  def run(): Unit
