package project.controller

import project.model.*
import project.view.*
import project.controller.logic.*
import project.util.*

class Controller(val observers: List[Observer]) extends Observable:

  def handleMove(cube: Cube, state: GameState, move: Move): (Cube, GameState) = 
    val (newCube, newState) = state.onMove(cube, move)
    notifyObservers(newCube)
    (newCube, newState)

  def handleSequence(cube: Cube, state: GameState, sequence: String): (Cube, GameState) =
    val (newCube, newState) = sequence.split(" ").toList
      .flatMap(Move.fromString)
      .foldLeft((cube, state)) { case ((c, s), m) => s.onMove(c, m) }
    notifyObservers(newCube)
    (newCube, newState)
  def isValidMove(input: String): Boolean =
    Move.fromString(input).isDefined

  def isValidSequence(sequence: String): Boolean =
    val moves = sequence.split(" ").filter(_.nonEmpty)
    moves.nonEmpty && moves.forall(isValidMove)

  def scramble(strategy: ScrambleStrategy, cube: Cube): (Cube, GameState)=
    val newCube = strategy.scramble(cube)
    notifyObservers(newCube)
    (newCube, Playing(0))

  def reset(): (Cube, GameState) =
    notifyObservers(Cube.solvedCube)
    (Cube.solvedCube, Solved)

  type Snapshot = (Cube, GameState)

  def undo(cube: Cube, state: GameState, history: List[Snapshot]): (Cube, GameState, List[Snapshot]) =
    history match
      case Nil =>
        (cube, state, Nil)                       // nothing to undo
      case (prevCube, prevState) :: rest =>
        notifyObservers(prevCube)
        (prevCube, prevState, rest)




