package project.view

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.io.ByteArrayOutputStream
import project.model.*

class MessagesSpec extends AnyWordSpec with Matchers:

  def capture(block: => Unit): String =
    val out = ByteArrayOutputStream()
    Console.withOut(out)(block)
    out.toString

  val nl = System.lineSeparator

  "quit" should {
    "print exactly bye" in {
      capture(quit()) shouldBe "bye" + nl
    }
    "print exactly one line" in {
      capture(quit()).count(_ == '\n') shouldBe 1
    }
  }

  "typo" should {
    "print the exact message with the argument" in {
      capture(typo("xyz")) shouldBe "[typo]-> xyz is not a valid argument!" + nl
    }
    "include the given argument and not a fixed one" in {
      capture(typo("abc")) shouldBe "[typo]-> abc is not a valid argument!" + nl
      capture(typo("R3"))  shouldBe "[typo]-> R3 is not a valid argument!" + nl
    }
    "work with an empty argument" in {
      capture(typo("")) shouldBe "[typo]->  is not a valid argument!" + nl
    }
    "keep spaces in the argument" in {
      capture(typo("scramble X")) shouldBe "[typo]-> scramble X is not a valid argument!" + nl
    }
  }

  "helpMenu" should {
    "print the exact help text" in {
      capture(helpMenu()) shouldBe
        "Moves: F R U B L D; suffix: 2, '\n" +
        "scramble | scramble <moves> | solve <moves> | undo | reset | help | q" + nl
    }
    "mention every command" in {
      val out = capture(helpMenu())
      List("scramble", "solve", "undo", "reset", "help", "q").foreach { cmd =>
        out should include(cmd)
      }
    }
    "mention every face" in {
      val out = capture(helpMenu())
      List("F", "R", "U", "B", "L", "D").foreach(face => out should include(face))
    }
  }

  "statusPrint" should {
    "print the message of Solved" in {
      capture(statusPrint(Solved)) shouldBe "Cube is solved. Type 'scramble' to start." + nl
    }
    "print the move count of Playing" in {
      capture(statusPrint(Playing(0)))  shouldBe "Moves: 0" + nl
      capture(statusPrint(Playing(1)))  shouldBe "Moves: 1" + nl
      capture(statusPrint(Playing(42))) shouldBe "Moves: 42" + nl
    }
    "print the move count of Finished" in {
      capture(statusPrint(Finished(1)))  shouldBe "Solved in 1 moves!" + nl
      capture(statusPrint(Finished(17))) shouldBe "Solved in 17 moves!" + nl
    }
    "print exactly the statusMessage of the state" in {
      List(Solved, Playing(5), Finished(9)).foreach { state =>
        capture(statusPrint(state)) shouldBe state.statusMessage + nl
      }
    }
  }
