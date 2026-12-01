package project.model

import scala.util.Random

trait ScrambleStrategy:
  def scramble(cube: Cube): Cube

object RandomScramble extends ScrambleStrategy:
  val moves: List[String] = List("U", "U'", "U2", "D", "D'", "D2", "F", "F'", "F2",
                                 "B", "B'", "B2", "L", "L'", "L2", "R", "R'", "R2")
  val length: Int = 20

  def scramble(cube: Cube): Cube = scrambleWith(cube, Random)

  def scrambleWith(cube: Cube, random: Random): Cube =
    List.fill(length)(moves(random.nextInt(moves.length)))
      .flatMap(Move.fromString)
      .foldLeft(cube)((c, m) => c.applyMove(m))

case class SequenceScramble(sequence: String) extends ScrambleStrategy:
  def scramble(cube: Cube): Cube =
    sequence.split(" ").toList
      .flatMap(Move.fromString)
      .foldLeft(cube)((c, m) => c.applyMove(m))
