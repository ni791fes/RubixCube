package project.model


type Snapshot = (Cube, GameState)

sealed trait GameState:
  def onMove(cube: Cube, move: Move): (Cube, GameState)
  def statusMessage: String

case object Solved extends GameState:
  def onMove(cube: Cube, move: Move): (Cube, GameState) =
    (cube.applyMove(move), Playing(1))
  def statusMessage: String = "Cube is solved. Type 'scramble' to start."

case class Playing(moveCount: Int) extends GameState:
  def onMove(cube: Cube, move: Move): (Cube, GameState) =
    val newCube = cube.applyMove(move)
    if newCube == Cube.solvedCube then (newCube, Finished(moveCount + 1))
    else (newCube, Playing(moveCount + 1))
  def statusMessage: String = s"Moves: $moveCount"

case class Finished(moveCount: Int) extends GameState:
  def onMove(cube: Cube, move: Move): (Cube, GameState) =
    (cube.applyMove(move), Playing(1))
  def statusMessage: String = s"Solved in $moveCount moves!"
