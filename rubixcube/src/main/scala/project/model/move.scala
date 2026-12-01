package project.model

import project.model.*

enum Turn(val times: Int):
  case Clockwise        extends Turn(1)
  case Double           extends Turn(2)
  case CounterClockwise extends Turn(3)

case class Move(face: Face, turn: Turn)


object Move:
  def fromString(input: String): Option[Move] =
    if !input.matches("[FRUBLD](2|')?") then None
    else
      val face = Face.valueOf(input.head.toString)
      val turn = input.drop(1) match
        case "'" => Turn.CounterClockwise
        case "2" => Turn.Double
        case _   => Turn.Clockwise
      Some(Move(face, turn))
