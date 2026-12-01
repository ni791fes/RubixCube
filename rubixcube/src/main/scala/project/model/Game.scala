package project.model

// The complete game state: cube, state and undo history.
// Only pure functions: every method returns a new Game.
case class Game(
  cube: Cube = Cube.solvedCube,
  state: GameState = Solved,
  history: List[Snapshot] = Nil
):

  // remember the current snapshot, then continue with the new one
  private def push(next: (Cube, GameState)): Game =
    Game(next._1, next._2, (cube, state) :: history)

  def move(move: Move): Game =
    push(state.onMove(cube, move))

  def moves(moves: List[Move]): Game =
    push(moves.foldLeft((cube, state)) { case ((c, s), m) => s.onMove(c, m) })

  def scramble(strategy: ScrambleStrategy): Game =
    push((strategy.scramble(cube), Playing(0)))

  def reset: Game =
    push((Cube.solvedCube, Solved))

  def undo: Game = history match
    case Nil            => this
    case (c, s) :: rest => Game(c, s, rest)
