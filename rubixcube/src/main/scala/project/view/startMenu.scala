package project.view

import scala.annotation.tailrec
import scala.io.StdIn.readLine
import project.view.gui.ViewType

enum Interface:
  case TuiOnly, GuiOnly, Both

object StartMenu:

  val interfaceQuestion = "Choose interface: 1) TUI  2) GUI  3) both"
  val borderQuestion    = "Show border? (y/n)"
  val legendQuestion    = "Show legend? (y/n)"
  val solvedQuestion    = "Show solved marker? (y/n)"
  def viewQuestion: String = "GUI view: " + ViewType.menu

  // ---------- parsing (pure) ----------

  def parseInterface(input: String): Option[Interface] = input match
    case "1" => Some(Interface.TuiOnly)
    case "2" => Some(Interface.GuiOnly)
    case "3" => Some(Interface.Both)
    case _   => None

  def parseYesNo(input: String): Option[Boolean] = input.toLowerCase match
    case "y" | "yes" => Some(true)
    case "n" | "no"  => Some(false)
    case _           => None

  // ---------- asking ----------

  // asks again until parse succeeds; None only at end of input
  @tailrec
  def askUntilValid[A](question: String, parse: String => Option[A]): Option[A] =
    Option(readLine(question + "\n> ")) match
      case None => None
      case Some(line) =>
        val input = line.trim
        parse(input) match
          case Some(value) => Some(value)
          case None =>
            typo(input)
            askUntilValid(question, parse)

  def askInterface(): Option[Interface] =
    askUntilValid(interfaceQuestion, parseInterface)

  def askRenderer(): Option[RendererBuilder] =
    for
      border <- askUntilValid(borderQuestion, parseYesNo)
      legend <- askUntilValid(legendQuestion, parseYesNo)
      solved <- askUntilValid(solvedQuestion, parseYesNo)
    yield RendererBuilder(border, legend, solved)

  def askView(): Option[ViewType] =
    askUntilValid(viewQuestion, ViewType.fromInput)
