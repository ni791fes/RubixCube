package project.view

import project.model.*
import project.view.*
import project.controller.*
import project.util.*


object Tui extends Observer:
  private val renderer: Renderer =
    BorderDecorator(LegendDecorator(SolvedDecorator(NetRenderer)))

  def update(cube: Cube): Unit = println(renderer.render(cube))
  
  def loop(cube: Cube, state: GameState, history: List[(Cube, GameState)], controller: Controller): Unit =
    statusPrint(state)

    def next(result: (Cube, GameState)): Unit = 
      loop(result._1, result._2, (cube, state) :: history, controller)

    val input = scala.io.StdIn.readLine("next Move:  ").trim
    input match
      case "q" =>
        quit()
      case "help" =>
        helpMenu()
        loop(cube, state, history, controller)
      case "undo" =>
        val (c, s, h) = controller.undo(cube, state, history)
        loop(c, s, h, controller)
      case "reset" => 
        next(controller.reset())
      case "scramble" =>
        next(controller.scramble(RandomScramble, cube))
      case s if s.startsWith("scramble ") && controller.isValidSequence(s.drop(9)) =>
        next(controller.scramble(SequenceScramble(s.drop(9)), cube))
      case str if str.startsWith("solve ") && controller.isValidSequence(str.drop(6)) =>
        next(controller.handleSequence(cube, state, str.drop(6)))
      case _ =>
        Move.fromString(input) match
          case Some(move) => next(controller.handleMove(cube, state, move))
          case None =>
            typo(input)
            loop(cube, state, history, controller)
