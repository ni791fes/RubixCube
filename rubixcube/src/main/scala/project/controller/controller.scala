package project.controller

import project.model.*
import project.util.Observable

// Holds the current game. This is the ONLY place with mutable game state.
class Controller(initial: Game = Game()) extends Observable[Game]:

  private var current: Game = initial

  def game: Game = synchronized(current)

  def handle(action: Action): Unit = action match
    case Action.DoMove(move)       => update(_.move(move))
    case Action.DoMoves(moves)     => update(_.moves(moves))
    case Action.Scramble(strategy) => update(_.scramble(strategy))
    case Action.Reset              => update(_.reset)
    case Action.Undo               => update(_.undo)
    case Action.Help | Action.Quit => ()   // handled by the views

  // synchronized: TUI and GUI run on different threads
  private def update(change: Game => Game): Unit =
    val next = synchronized {
      current = change(current)
      current
    }
    notifyObservers(next)
