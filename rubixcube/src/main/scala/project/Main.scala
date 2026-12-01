package project

import project.model.*
import project.controller.*
import project.view.*

@main def run(): Unit =
  val start = Cube.solvedCube
  val controller = new Controller(List(Tui))
  Tui.update(start)
  Tui.loop(start, Solved, Nil, controller)



