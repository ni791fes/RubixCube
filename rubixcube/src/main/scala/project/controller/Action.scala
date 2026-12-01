package project.controller

import project.model.{Move, ScrambleStrategy}

// Everything a user can do, no matter if from TUI or GUI.
enum Action:
  case DoMove(move: Move)
  case DoMoves(moves: List[Move])
  case Scramble(strategy: ScrambleStrategy)
  case Reset, Undo, Help, Quit
