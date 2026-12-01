package project.view

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.io.{ByteArrayOutputStream, StringReader}
import project.model.*
import project.controller.*
import project.util.*

class TuiSpec extends AnyWordSpec with Matchers:

  class TestObserver extends Observer:
    var received: List[Cube] = Nil
    def update(cube: Cube): Unit = received = received :+ cube

  // runs block, returns its result and everything it printed
  def capture[A](block: => A): (A, String) =
    val out = ByteArrayOutputStream()
    val result = Console.withOut(out)(block)
    (result, out.toString)

  def runLoop(input: String, controller: Controller): String =
    capture {
      Console.withIn(StringReader(input)) {
        Tui.loop(Cube.solvedCube, Solved, Nil, controller)
      }
    }._2

  def setup(): (TestObserver, Controller) =
    val o = TestObserver()
    (o, Controller(List(o)))

  val solved = Cube.solvedCube
  val movedR = solved.applyMove(Move.fromString("R").get)

  "processInput" when {

    "given input that only looks like a command" should {
      "not scramble if it does not start with 'scramble '" in {
        val (o, c) = setup()
        // 9 characters + valid move, but no "scramble " prefix
        val (result, out) = capture(Tui.processInput("xxxxxxxxxR", solved, Solved, Nil, c))
        result shouldBe Some((solved, Solved, Nil))
        out shouldBe capture(typo("xxxxxxxxxR"))._2
        o.received shouldBe Nil
      }
      "not solve if it does not start with 'solve '" in {
        val (o, c) = setup()
        // 6 characters + valid move, but no "solve " prefix
        val (result, out) = capture(Tui.processInput("xxxxxxR", solved, Solved, Nil, c))
        result shouldBe Some((solved, Solved, Nil))
        out shouldBe capture(typo("xxxxxxR"))._2
        o.received shouldBe Nil
      }
    }

    "given q" should {
      "return None" in {
        val (o, c) = setup()
        Tui.processInput("q", solved, Solved, Nil, c) shouldBe None
        o.received shouldBe Nil
      }
    }

    "given help" should {
      "print the help menu and change nothing" in {
        val (o, c) = setup()
        val history = List((movedR, Playing(1)))
        val (result, out) = capture(Tui.processInput("help", solved, Solved, history, c))
        result shouldBe Some((solved, Solved, history))
        out shouldBe capture(helpMenu())._2
        o.received shouldBe Nil
      }
    }

    "given undo" should {
      "restore the last snapshot" in {
        val (o, c) = setup()
        val history = List((solved, Solved))
        Tui.processInput("undo", movedR, Playing(1), history, c) shouldBe Some((solved, Solved, Nil))
        o.received shouldBe List(solved)
      }
      "do nothing with empty history" in {
        val (o, c) = setup()
        Tui.processInput("undo", movedR, Playing(1), Nil, c) shouldBe Some((movedR, Playing(1), Nil))
        o.received shouldBe Nil
      }
    }

    "given reset" should {
      "return a solved cube and remember the old one" in {
        val (o, c) = setup()
        Tui.processInput("reset", movedR, Playing(1), Nil, c) shouldBe
          Some((solved, Solved, List((movedR, Playing(1)))))
        o.received shouldBe List(solved)
      }
    }

    "given scramble" should {
      "scramble randomly and start counting at 0" in {
        val (o, c) = setup()
        val Some((cube, state, history)) =
          Tui.processInput("scramble", movedR, Playing(1), Nil, c): @unchecked
        state shouldBe Playing(0)
        history shouldBe List((movedR, Playing(1)))
        o.received shouldBe List(cube)
      }
    }

    "given scramble with a sequence" should {
      "apply exactly that sequence" in {
        val (o, c) = setup()
        Tui.processInput("scramble R", solved, Solved, Nil, c) shouldBe
          Some((movedR, Playing(0), List((solved, Solved))))
        o.received shouldBe List(movedR)
      }
      "print typo for an invalid sequence" in {
        val (o, c) = setup()
        val (result, out) = capture(Tui.processInput("scramble X", solved, Solved, Nil, c))
        result shouldBe Some((solved, Solved, Nil))
        out shouldBe capture(typo("scramble X"))._2
        o.received shouldBe Nil
      }
      "print typo for an empty sequence" in {
        val (o, c) = setup()
        val (result, out) = capture(Tui.processInput("scramble ", solved, Solved, Nil, c))
        result shouldBe Some((solved, Solved, Nil))
        out shouldBe capture(typo("scramble "))._2
      }
    }

    "given solve with a sequence" should {
      "count every move and detect solved" in {
        val (o, c) = setup()
        Tui.processInput("solve R'", movedR, Playing(1), Nil, c) shouldBe
          Some((solved, Finished(2), List((movedR, Playing(1)))))
        o.received shouldBe List(solved)
      }
      "print typo for an invalid sequence" in {
        val (o, c) = setup()
        val (result, out) = capture(Tui.processInput("solve X", solved, Solved, Nil, c))
        result shouldBe Some((solved, Solved, Nil))
        out shouldBe capture(typo("solve X"))._2
        o.received shouldBe Nil
      }
      "print typo for solve without space" in {
        val (_, c) = setup()
        val (result, out) = capture(Tui.processInput("solve", solved, Solved, Nil, c))
        result shouldBe Some((solved, Solved, Nil))
        out shouldBe capture(typo("solve"))._2
      }
    }

    "given a move" should {
      "apply it and count it" in {
        val (o, c) = setup()
        Tui.processInput("R", solved, Solved, Nil, c) shouldBe
          Some((movedR, Playing(1), List((solved, Solved))))
        o.received shouldBe List(movedR)
      }
    }

    "given garbage" should {
      "print typo and change nothing" in {
        val (o, c) = setup()
        val history = List((movedR, Playing(1)))
        val (result, out) = capture(Tui.processInput("xyz", solved, Solved, history, c))
        result shouldBe Some((solved, Solved, history))
        out shouldBe capture(typo("xyz"))._2
        o.received shouldBe Nil
      }
    }
  }

  "loop" should {

    "print the prompt before every input" in {
      val (_, c) = setup()
      val out = runLoop("R\nU\nq\n", c)
      "next Move:  ".r.findAllIn(out).length shouldBe 3
    }

    "print the status and stop on q" in {
      val (o, c) = setup()
      val out = runLoop("q\n", c)
      out should include(capture(statusPrint(Solved))._2)
      o.received shouldBe Nil
    }
    "trim the input" in {
      val (o, c) = setup()
      runLoop("   R   \nq\n", c)
      o.received shouldBe List(movedR)
    }
    "run several commands in order" in {
      val (o, c) = setup()
      val out = runLoop("R\nR'\nq\n", c)
      o.received shouldBe List(movedR, solved)
      out should include(capture(statusPrint(Finished(2)))._2)
    }
    "keep going after a typo" in {
      val (o, c) = setup()
      runLoop("xyz\nR\nq\n", c)
      o.received shouldBe List(movedR)
    }
    "undo inside the loop" in {
      val (o, c) = setup()
      runLoop("R\nundo\nq\n", c)
      o.received shouldBe List(movedR, solved)
    }
    "stop at end of input without q" in {
      val (o, c) = setup()
      runLoop("R\n", c)
      o.received shouldBe List(movedR)
    }
  }

  "update" should {
    "print the decorated cube" in {
      val expected = BorderDecorator(LegendDecorator(SolvedDecorator(NetRenderer))).render(solved)
      capture(Tui.update(solved))._2 shouldBe expected + System.lineSeparator
    }
  }
