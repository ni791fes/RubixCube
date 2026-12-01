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
  val prompt = Tui.prompt

  def m(s: String): Move = Move.fromString(s).get

  def setup(initial: Game = Game()): (Controller, Tui) =
    val c = Controller(initial)
    (c, Tui(c, StubRenderer))

  // like setup, but the Tui is registered as observer (like in Main)
  def setupRegistered(initial: Game = Game()): (Controller, Tui) =
    val (c, tui) = setup(initial)
    c.add(tui)
    (c, tui)

  def runWith(input: String, tui: Tui): String =
    capture(Console.withIn(StringReader(input))(tui.run()))._2

  def count(text: String, part: String): Int =
    part.r.findAllIn(text).length

  val afterR = Game().move(m("R"))

  val startOutput = "SOLVED-CUBE" + nl + Solved.statusMessage + nl + prompt

  // ---------- prompt ----------

  "Tui.prompt" should {
    "be exactly 'next Move:  '" in {
      Tui.prompt shouldBe "next Move:  "
    }
  }

  // ---------- update ----------

  "update" should {
    "print the rendered cube, the status and the prompt" in {
      val (_, tui) = setup()
      capture(tui.update(Game()))._2 shouldBe startOutput
    }
    "print the given game, not the controller game" in {
      val (_, tui) = setup()
      capture(tui.update(afterR))._2 shouldBe
        "OTHER-CUBE" + nl + "Moves: 1" + nl + prompt
    }
    "print the finished message" in {
      val (_, tui) = setup()
      capture(tui.update(Game(Cube.solvedCube, Finished(7))))._2 shouldBe
        "SOLVED-CUBE" + nl + "Solved in 7 moves!" + nl + prompt
    }
    "print the prompt exactly once" in {
      val (_, tui) = setup()
      count(capture(tui.update(afterR))._2, prompt) shouldBe 1
    }
  }

  // ---------- processLine ----------

  "processLine" when {

    "given q" should {
      "return false and print nothing" in {
        val (c, tui) = setup(afterR)
        val (result, out) = capture(tui.processLine("q"))
        result shouldBe false
        out shouldBe ""
        c.game shouldBe afterR
      }
      "return false for q with spaces" in {
        val (_, tui) = setup()
        capture(tui.processLine("  q  "))._1 shouldBe false
      }
    }

    "given help" should {
      "print the help menu and the prompt and continue" in {
        val (c, tui) = setup(afterR)
        val (result, out) = capture(tui.processLine("help"))
        result shouldBe true
        out shouldBe capture(helpMenu())._2 + prompt
        c.game shouldBe afterR
      }
    }

    "given a move" should {
      "apply it and continue" in {
        val (c, tui) = setup()
        capture(tui.processLine("R"))._1 shouldBe true
        c.game shouldBe afterR
      }
      "print nothing itself if not registered" in {
        val (_, tui) = setup()
        capture(tui.processLine("R"))._2 shouldBe ""
      }
      "print the new game and the prompt via the observer if registered" in {
        val (_, tui) = setupRegistered()
        capture(tui.processLine("R"))._2 shouldBe
          "OTHER-CUBE" + nl + "Moves: 1" + nl + prompt
      }
    }

    "given commands" should {
      "undo" in {
        val (c, tui) = setup(afterR)
        capture(tui.processLine("undo"))._1 shouldBe true
        c.game shouldBe Game()
      }
      "reset" in {
        val (c, tui) = setup(afterR)
        capture(tui.processLine("reset"))._1 shouldBe true
        c.game shouldBe afterR.reset
      }
      "scramble randomly" in {
        val (c, tui) = setup(afterR)
        capture(tui.processLine("scramble"))._1 shouldBe true
        c.game.state shouldBe Playing(0)
        c.game.history.length shouldBe 2
      }
      "scramble with a sequence" in {
        val (c, tui) = setup()
        capture(tui.processLine("scramble R"))._1 shouldBe true
        c.game shouldBe Game().scramble(SequenceScramble("R"))
      }
      "solve with a sequence" in {
        val (c, tui) = setup(afterR)
        capture(tui.processLine("solve R'"))._1 shouldBe true
        c.game shouldBe afterR.moves(List(m("R'")))
        c.game.state shouldBe Finished(2)
      }
    }

    "given invalid input" should {
      "print typo and the prompt and continue" in {
        val (c, tui) = setup(afterR)
        val (result, out) = capture(tui.processLine("xyz"))
        result shouldBe true
        out shouldBe capture(typo("xyz"))._2 + prompt
        c.game shouldBe afterR
      }
      "print the trimmed input in the typo" in {
        val (_, tui) = setup()
        capture(tui.processLine("   xyz   "))._2 shouldBe capture(typo("xyz"))._2 + prompt
      }
      "print typo for an invalid sequence" in {
        val (c, tui) = setup()
        capture(tui.processLine("solve X"))._2 shouldBe capture(typo("solve X"))._2 + prompt
        c.game shouldBe Game()
      }
      "print typo for an empty line" in {
        val (_, tui) = setup()
        val (result, out) = capture(tui.processLine(""))
        result shouldBe true
        out shouldBe capture(typo(""))._2 + prompt
      }
    }

    "given input with spaces" should {
      "trim it" in {
        val (c, tui) = setup()
        capture(tui.processLine("   R   "))._1 shouldBe true
        c.game shouldBe afterR
      }
    }
  }

  // ---------- updates from outside (e.g. the GUI) ----------

  "An update from outside" should {
    "print the new game and the prompt again" in {
      val (c, _) = setupRegistered()
      capture(c.handle(Action.DoMove(m("R"))))._2 shouldBe
        "OTHER-CUBE" + nl + "Moves: 1" + nl + prompt
    }
    "end with the prompt" in {
      val (c, _) = setupRegistered()
      capture(c.handle(Action.Reset))._2 should endWith(prompt)
    }
  }

  // ---------- run ----------

  "run" should {
    "print the start game with prompt and bye on q" in {
      val (_, tui) = setup()
      runWith("q\n", tui) shouldBe startOutput + "bye" + nl
    }
    "print exactly one prompt per input line" in {
      val (_, tui) = setupRegistered()
      val out = runWith("R\nU\nq\n", tui)
      count(out, prompt) shouldBe 3
    }
    "print a prompt after help" in {
      val (_, tui) = setupRegistered()
      val out = runWith("help\nq\n", tui)
      out shouldBe startOutput + capture(helpMenu())._2 + prompt + "bye" + nl
    }
    "print a prompt after a typo" in {
      val (_, tui) = setupRegistered()
      val out = runWith("xyz\nq\n", tui)
      out shouldBe startOutput + capture(typo("xyz"))._2 + prompt + "bye" + nl
    }
    "show the new cube after every move" in {
      val (c, tui) = setupRegistered()
      val out = runWith("R\nq\n", tui)
      out shouldBe startOutput +
        "OTHER-CUBE" + nl + "Moves: 1" + nl + prompt +
        "bye" + nl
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
      runWith("xyz\nR\nq\n", tui)
      c.game shouldBe afterR
    }
    "stop at q and ignore everything after it" in {
      val (c, tui) = setupRegistered()
      val out = runWith("q\nR\nU\n", tui)
      c.game shouldBe Game()
      out should not include "OTHER-CUBE"
      out shouldBe startOutput + "bye" + nl
    }
    "stop at end of input without q" in {
      val (c, tui) = setupRegistered()
      val out = runWith("R\n", tui)
      c.game shouldBe afterR
      out should endWith(prompt + "bye" + nl)
    }
    "stop on empty input" in {
      val (c, tui) = setupRegistered()
      runWith("", tui) shouldBe startOutput + "bye" + nl
      c.game shouldBe Game()
    }
    "print bye exactly once" in {
      val (_, tui) = setupRegistered()
      count(runWith("R\nq\n", tui), "bye") shouldBe 1
    }
  }
