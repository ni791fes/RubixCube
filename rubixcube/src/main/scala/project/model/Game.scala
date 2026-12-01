package project.model

// The complete game state: cube, state, undo history and the last move.
// Only pure functions: every method returns a new Game.
case class Game(
  cube: Cube = Cube.solvedCube,
  state: GameState = Solved,
  history: List[Snapshot] = Nil,
  lastMove: Option[Move] = None    // only set by a single move (for animations)
):

  // remember the current snapshot, then continue with the new one
  private def push(next: (Cube, GameState)): Game =
    Game(next._1, next._2, (cube, state) :: history)

  def move(move: Move): Game =
    push(state.onMove(cube, move)).copy(lastMove = Some(move))

  def moves(moves: List[Move]): Game =
    push(moves.foldLeft((cube, state)) { case ((c, s), m) => s.onMove(c, m) })

  def scramble(strategy: ScrambleStrategy): Game =
    push((strategy.scramble(cube), Playing(0)))

  def reset: Game =
    push((Cube.solvedCube, Solved))

  def undo: Game = history match
    case Nil            => copy(lastMove = None)
    case (c, s) :: rest => Game(c, s, rest)
