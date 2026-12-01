package project

import scala.io.StdIn.readLine
import project.controller.Controller
import project.view.{RendererBuilder, Tui}
import project.view.gui.Gui

@main def startCube(): Unit =
  val controller = Controller()
  ask("Choose interface: 1) TUI  2) GUI  3) both") match
    case "2" =>
      startGui(controller)              // Swing keeps the program alive
    case "3" =>
      startGui(controller)
      startTui(controller)
      sys.exit(0)                       // q in the TUI also closes the GUI
    case _ =>
      startTui(controller)

def ask(question: String): String =
  Option(readLine(question + "\n> ")).map(_.trim).getOrElse("")

def askYesNo(question: String): Boolean =
  ask(question + " (y/n)").toLowerCase == "y"

def startTui(controller: Controller): Unit =
  val renderer = RendererBuilder()
    .withBorder(askYesNo("Show border?"))
    .withLegend(askYesNo("Show legend?"))
    .withSolved(askYesNo("Show solved marker?"))
    .build()
  val tui = Tui(controller, renderer)
  controller.add(tui)
  tui.run()

def startGui(controller: Controller): Unit =
  val gui = Gui(controller)
  controller.add(gui)
  gui.run()
