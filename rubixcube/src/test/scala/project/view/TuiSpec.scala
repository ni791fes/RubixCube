package project.view

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.io.{ByteArrayOutputStream, StringReader}
import project.model.*
import project.controller.*

class TuiSpec extends AnyWordSpec with Matchers:

  // renderer with a short, exact output
  object StubRenderer extends Renderer:
    def render(cube: Cube): String =
      if cube == Cube.solvedCube then "SOLVED-CUBE" else "OTHER-CUBE"

  def capture[A](block: => A): (A, String) =
    val out = ByteArrayOutputStream()
    val result = Console.withOut(out)(block)
    (result, out.toString)

  val nl = System.lineSeparator

  def m(s: String): Move = Move.fromString(s).get

  def setup(initial: Game = Game()): (Controller, Tui) =
    val c = Controller(initial)
    (c, Tui(c, StubRenderer))

  // like setup, but the Tui is registered as observer (like in Main)
  def setupRegistered(): (Controller, Tui) =
    val (c, tui) = setup()
    c.add(tui)
    (c, tui)

  def runWith(input: String, tui: Tui): String =
    capture(Console.withIn(StringReader(input))(tui.run()))._2

  val afterR = Game().move(m("R"))

  // ---------- update ----------

  "update" should {
    "print the rendered cube and the status" in {
      val (_, tui) = setup()
      capture(tui.update(Game()))._2 shouldBe
        "SOLVED-CUBE" + nl + Solved.statusMessage + nl
    }
    "print the given game, not the controller game" in {
      val (_, tui) = setup()
      capture(tui.update(afterR))._2 shouldBe
        "OTHER-CUBE" + nl + "Moves: 1" + nl
    }
  }

  // ---------- processLine ----------

  "processLine" when {

    "given q" should {
      "return false and change nothing" in {
        val (c, tui) = setup(afterR)
        val (result, out) = capture(tui.processLine("q"))
        result shouldBe false
        out shouldBe ""
        c.game shouldBe afterR
      }
    }

    "given help" should {
      "print the help menu and continue" in {
        val (c, tui) = setup(afterR)
        val (result, out) = capture(tui.processLine("help"))
        result shouldBe true
        out shouldBe capture(helpMenu())._2
        c.game shouldBe afterR
      }
    }

    "given a move" should {
      "apply it and continue" in {
        val (c, tui) = setup()
        val (result, out) = capture(tui.processLine("R"))
        result shouldBe true
        out shouldBe ""
        c.game shouldBe afterR
      }
    }

    "given commands" should {
      "undo" in {
        val (c, tui) = setup(afterR)
        tui.processLine("undo") shouldBe true
        c.game shouldBe Game()
      }
      "reset" in {
        val (c, tui) = setup(afterR)
        tui.processLine("reset") shouldBe true
        c.game shouldBe afterR.reset
      }
      "scramble randomly" in {
        val (c, tui) = setup(afterR)
        tui.processLine("scramble") shouldBe true
        c.game.state shouldBe Playing(0)
        c.game.history.length shouldBe 2
      }
      "scramble with a sequence" in {
        val (c, tui) = setup()
        tui.processLine("scramble R") shouldBe true
        c.game shouldBe Game().scramble(SequenceScramble("R"))
      }
      "solve with a sequence" in {
        val (c, tui) = setup(afterR)
        tui.processLine("solve R'") shouldBe true
        c.game shouldBe afterR.moves(List(m("R'")))
        c.game.state shouldBe Finished(2)
      }
    }

    "given invalid input" should {
      "print typo and continue" in {
        val (c, tui) = setup(afterR)
        val (result, out) = capture(tui.processLine("xyz"))
        result shouldBe true
        out shouldBe capture(typo("xyz"))._2
        c.game shouldBe afterR
      }
      "print the trimmed input in the typo" in {
        val (_, tui) = setup()
        capture(tui.processLine("   xyz   "))._2 shouldBe capture(typo("xyz"))._2
      }
      "print typo for an invalid sequence" in {
        val (c, tui) = setup()
        capture(tui.processLine("solve X"))._2 shouldBe capture(typo("solve X"))._2
        c.game shouldBe Game()
      }
    }

    "given input with spaces" should {
      "trim it" in {
        val (c, tui) = setup()
        tui.processLine("   R   ") shouldBe true
        c.game shouldBe afterR
      }
    }
  }

  // ---------- run ----------

  "run" should {
    "print the start game, the prompt and bye on q" in {
      val (_, tui) = setup()
      runWith("q\n", tui) shouldBe
        "SOLVED-CUBE" + nl + Solved.statusMessage + nl +
        "next Move:  " +
        "bye" + nl
    }
    "print the prompt before every input" in {
      val (_, tui) = setupRegistered()
      val out = runWith("R\nU\nq\n", tui)
      "next Move:  ".r.findAllIn(out).length shouldBe 3
    }
    "show the new cube after every move (as observer)" in {
      val (c, tui) = setupRegistered()
      val out = runWith("R\nq\n", tui)
      out should include("OTHER-CUBE" + nl + "Moves: 1" + nl)
      c.game shouldBe afterR
    }
    "run several commands in order" in {
      val (c, tui) = setupRegistered()
      val out = runWith("R\nR'\nq\n", tui)
      out should include(Finished(2).statusMessage)
      c.game.state shouldBe Finished(2)
    }
    "keep going after a typo" in {
      val (c, tui) = setupRegistered()
      val out = runWith("xyz\nR\nq\n", tui)
      out should include(capture(typo("xyz"))._2)
      c.game shouldBe afterR
    }
    "stop at end of input without q" in {
      val (c, tui) = setupRegistered()
      val out = runWith("R\n", tui)
      c.game shouldBe afterR
      out should endWith("bye" + nl)
    }
  }
