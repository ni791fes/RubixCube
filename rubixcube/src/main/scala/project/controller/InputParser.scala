package project.controller

import project.model.*

// Text input -> Action. Used by the TUI (and later e.g. a GUI text field).
object InputParser:

  def parse(input: String): Option[Action] = input.trim match
    case "q"        => Some(Action.Quit)
    case "help"     => Some(Action.Help)
    case "undo"     => Some(Action.Undo)
    case "reset"    => Some(Action.Reset)
    case "scramble" => Some(Action.Scramble(RandomScramble))
    case s if s.startsWith("scramble ") =>
      val sequence = s.drop(9)
      parseMoves(sequence).map(_ => Action.Scramble(SequenceScramble(sequence)))
    case s if s.startsWith("solve ") =>
      parseMoves(s.drop(6)).map(Action.DoMoves(_))
    case s =>
      Move.fromString(s).map(Action.DoMove(_))

  // Some(moves) only if there is at least one move and every move is valid
  def parseMoves(sequence: String): Option[List[Move]] =
    val parts = sequence.split(" ").toList.filter(_.nonEmpty)
    val moves = parts.flatMap(Move.fromString)
    if parts.nonEmpty && moves.length == parts.length then Some(moves) else None
