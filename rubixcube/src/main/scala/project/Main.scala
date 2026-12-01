package project

import project.controller.Controller
import project.view.{Interface, StartMenu, Tui, quit}
import project.view.gui.Gui

@main def startCube(): Unit =
  val controller = Controller()
  StartMenu.askInterface() match
    case Some(Interface.TuiOnly) =>
      startTui(controller)
    case Some(Interface.GuiOnly) =>
      startGui(controller)              // Swing keeps the program alive
    case Some(Interface.Both) =>
      startGui(controller)
      startTui(controller)
      sys.exit(0)                       // q in the TUI also closes the GUI
    case None =>
      quit()

def startTui(controller: Controller): Unit =
  StartMenu.askRenderer() match
    case Some(builder) =>
      val tui = Tui(controller, builder.build())
      controller.add(tui)
      tui.run()
    case None =>
      quit()

def startGui(controller: Controller): Unit =
  StartMenu.askView() match
    case Some(viewType) =>
      val guiView = Gui(controller, viewType.create())
      controller.add(guiView)
      guiView.run()
    case None =>
      quit()
