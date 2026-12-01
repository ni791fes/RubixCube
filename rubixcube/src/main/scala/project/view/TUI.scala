package project.view

import scala.annotation.tailrec
import project.model.*
import project.controller.*
import project.util.*

object Tui extends Observer:
  private val renderer: Renderer =
    BorderDecorator(LegendDecorator(SolvedDecorator(NetRenderer)))

  def update(cube: Cube): Unit = println(renderer.render(cube))

  def processInput(input: String, cube: Cube, state: GameState,
                   history: List[Snapshot], controller: Controller
                  ): Option[(Cube, GameState, List[Snapshot])] =

    def next(result: (Cube, GameState)): Option[(Cube, GameState, List[Snapshot])] =
      Some((result._1, result._2, (cube, state) :: history))

    input match
      case "q" =>
        None
      case "help" =>
        helpMenu()
        Some((cube, state, history))
      case "undo" =>
        Some(controller.undo(cube, state, history))
      case "reset" =>
        next(controller.reset())
      case "scramble" =>
        next(controller.scramble(RandomScramble, cube))
      case s if s.startsWith("scramble ") && controller.isValidSequence(s.drop(9)) =>
        next(controller.scramble(SequenceScramble(s.drop(9)), cube))
      case s if s.startsWith("solve ") && controller.isValidSequence(s.drop(6)) =>
        next(controller.handleSequence(cube, state, s.drop(6)))
      case _ =>
        Move.fromString(input) match
          case Some(move) => next(controller.handleMove(cube, state, move))
          case None =>
            typo(input)
            Some((cube, state, history))

  @tailrec
  def loop(cube: Cube, state: GameState, history: List[Snapshot], controller: Controller): Unit =
    statusPrint(state)
    val input = Option(scala.io.StdIn.readLine("next Move:  ")).map(_.trim).getOrElse("q")
    processInput(input, cube, state, history, controller) match
      case Some((c, s, h)) => loop(c, s, h, controller)
      case None            => quit()
