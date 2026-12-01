package project.view

import scala.annotation.tailrec
import project.model.*
import project.controller.*

class Tui(controller: Controller, renderer: Renderer) extends UI:

  def update(game: Game): Unit =
    println(renderer.render(game.cube))
    statusPrint(game.state)
    printPrompt()

  def run(): Unit =
    update(controller.game)
    loop()

  // returns false if the program should stop
  def processLine(line: String): Boolean =
    InputParser.parse(line) match
      case Some(Action.Quit) =>
        false
      case Some(Action.Help) =>
        helpMenu()
        printPrompt()
        true
      case Some(action) =>
        controller.handle(action)   // update prints the prompt
        true
      case None =>
        typo(line.trim)
        printPrompt()
        true

  private def printPrompt(): Unit =
    print(Tui.prompt)
    Console.flush()

  @tailrec
  private def loop(): Unit =
    Option(scala.io.StdIn.readLine()) match
      case Some(line) if processLine(line) => loop()
      case _                               => quit()

object Tui:
  val prompt = "next Move:  "
