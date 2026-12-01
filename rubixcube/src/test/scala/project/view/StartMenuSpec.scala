package project.view

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.io.{ByteArrayOutputStream, StringReader}
import project.view.gui.ViewType

class StartMenuSpec extends AnyWordSpec with Matchers:

  def capture[A](block: => A): (A, String) =
    val out = ByteArrayOutputStream()
    val result = Console.withOut(out)(block)
    (result, out.toString)

  // run block with the given keyboard input, return result and output
  def withInput[A](input: String)(block: => A): (A, String) =
    capture(Console.withIn(StringReader(input))(block))

  def typoOut(input: String): String = capture(typo(input))._2

  def asked(question: String): String = question + "\n> "

  // ---------- questions ----------

  "The questions" should {
    "have the exact texts" in {
      StartMenu.interfaceQuestion shouldBe "Choose interface: 1) TUI  2) GUI  3) both"
      StartMenu.borderQuestion shouldBe "Show border? (y/n)"
      StartMenu.legendQuestion shouldBe "Show legend? (y/n)"
      StartMenu.solvedQuestion shouldBe "Show solved marker? (y/n)"
      StartMenu.viewQuestion shouldBe "GUI view: " + ViewType.menu
    }
  }

  // ---------- Interface ----------

  "Interface" should {
    "have exactly three values in this order" in {
      Interface.values.toList shouldBe
        List(Interface.TuiOnly, Interface.GuiOnly, Interface.Both)
    }
  }

  // ---------- parseInterface ----------

  "parseInterface" should {
    "map 1 to TuiOnly" in { StartMenu.parseInterface("1") shouldBe Some(Interface.TuiOnly) }
    "map 2 to GuiOnly" in { StartMenu.parseInterface("2") shouldBe Some(Interface.GuiOnly) }
    "map 3 to Both"    in { StartMenu.parseInterface("3") shouldBe Some(Interface.Both) }
    "reject everything else" in {
      List("", "0", "4", "12", "a", "tui", " 1").foreach { s =>
        withClue(s"'$s': ") { StartMenu.parseInterface(s) shouldBe None }
      }
    }
  }

  // ---------- parseYesNo ----------

  "parseYesNo" should {
    "accept y and yes as true" in {
      StartMenu.parseYesNo("y") shouldBe Some(true)
      StartMenu.parseYesNo("yes") shouldBe Some(true)
    }
    "accept n and no as false" in {
      StartMenu.parseYesNo("n") shouldBe Some(false)
      StartMenu.parseYesNo("no") shouldBe Some(false)
    }
    "ignore upper and lower case" in {
      StartMenu.parseYesNo("Y") shouldBe Some(true)
      StartMenu.parseYesNo("YES") shouldBe Some(true)
      StartMenu.parseYesNo("N") shouldBe Some(false)
      StartMenu.parseYesNo("No") shouldBe Some(false)
    }
    "reject everything else" in {
      List("", "x", "ye", "yess", "nope", "1", "true").foreach { s =>
        withClue(s"'$s': ") { StartMenu.parseYesNo(s) shouldBe None }
      }
    }
  }

  // ---------- askUntilValid ----------

  "askUntilValid" should {
    "return a valid first answer" in {
      val (result, out) = withInput("2\n")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      result shouldBe Some(Interface.GuiOnly)
      out shouldBe asked("Q?")
    }
    "print typo and ask the same question again" in {
      val (result, out) = withInput("x\n3\n")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      result shouldBe Some(Interface.Both)
      out shouldBe asked("Q?") + typoOut("x") + asked("Q?")
    }
    "ask again as often as needed" in {
      val (result, out) =
        withInput("a\nb\nc\n1\n")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      result shouldBe Some(Interface.TuiOnly)
      out.split("\n> ", -1).length - 1 shouldBe 4
      out should include(typoOut("a"))
      out should include(typoOut("b"))
      out should include(typoOut("c"))
    }
    "trim the input" in {
      val (result, out) = withInput("   2   \n")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      result shouldBe Some(Interface.GuiOnly)
      out shouldBe asked("Q?")
    }
    "print the trimmed input in the typo" in {
      val (_, out) = withInput("  x  \n1\n")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      out shouldBe asked("Q?") + typoOut("x") + asked("Q?")
    }
    "treat an empty line as invalid" in {
      val (result, out) = withInput("\n1\n")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      result shouldBe Some(Interface.TuiOnly)
      out shouldBe asked("Q?") + typoOut("") + asked("Q?")
    }
    "return None at end of input" in {
      val (result, out) = withInput("")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      result shouldBe None
      out shouldBe asked("Q?")
    }
    "return None at end of input after invalid answers" in {
      val (result, out) = withInput("x\n")(StartMenu.askUntilValid("Q?", StartMenu.parseInterface))
      result shouldBe None
      out shouldBe asked("Q?") + typoOut("x") + asked("Q?")
    }
    "work with any parse function" in {
      val (result, _) = withInput("hello\n")(StartMenu.askUntilValid("Q?", s => Some(s.length)))
      result shouldBe Some(5)
    }
  }

  // ---------- askInterface ----------

  "askInterface" should {
    "ask the interface question" in {
      val (result, out) = withInput("3\n")(StartMenu.askInterface())
      result shouldBe Some(Interface.Both)
      out shouldBe asked(StartMenu.interfaceQuestion)
    }
    "ask again after a wrong answer" in {
      val (result, out) = withInput("9\n1\n")(StartMenu.askInterface())
      result shouldBe Some(Interface.TuiOnly)
      out shouldBe asked(StartMenu.interfaceQuestion) + typoOut("9") +
        asked(StartMenu.interfaceQuestion)
    }
  }

  // ---------- askRenderer ----------

  "askRenderer" should {
    "ask the three questions in order" in {
      val (_, out) = withInput("y\nn\ny\n")(StartMenu.askRenderer())
      out shouldBe asked(StartMenu.borderQuestion) +
        asked(StartMenu.legendQuestion) +
        asked(StartMenu.solvedQuestion)
    }
    "map each answer to the right option" in {
      withInput("y\nn\nn\n")(StartMenu.askRenderer())._1 shouldBe
        Some(RendererBuilder(border = true, legend = false, solved = false))
      withInput("n\ny\nn\n")(StartMenu.askRenderer())._1 shouldBe
        Some(RendererBuilder(border = false, legend = true, solved = false))
      withInput("n\nn\ny\n")(StartMenu.askRenderer())._1 shouldBe
        Some(RendererBuilder(border = false, legend = false, solved = true))
    }
    "accept all yes and all no" in {
      withInput("y\ny\ny\n")(StartMenu.askRenderer())._1 shouldBe Some(RendererBuilder(true, true, true))
      withInput("n\nn\nn\n")(StartMenu.askRenderer())._1 shouldBe Some(RendererBuilder())
    }
    "ask only the wrong question again" in {
      val (result, out) = withInput("y\nmaybe\nn\ny\n")(StartMenu.askRenderer())
      result shouldBe Some(RendererBuilder(true, false, true))
      out shouldBe asked(StartMenu.borderQuestion) +
        asked(StartMenu.legendQuestion) + typoOut("maybe") +
        asked(StartMenu.legendQuestion) +
        asked(StartMenu.solvedQuestion)
    }
    "return None if the input ends in the middle" in {
      val (result, out) = withInput("y\n")(StartMenu.askRenderer())
      result shouldBe None
      out shouldBe asked(StartMenu.borderQuestion) + asked(StartMenu.legendQuestion)
    }
  }

  // ---------- askView ----------

  "askView" should {
    "ask the view question" in {
      val (result, out) = withInput("2\n")(StartMenu.askView())
      result shouldBe Some(ViewType.ThreeD)
      out shouldBe asked(StartMenu.viewQuestion)
    }
    "ask again after a wrong answer" in {
      val (result, out) = withInput("7\n3\n")(StartMenu.askView())
      result shouldBe Some(ViewType.Animated)
      out shouldBe asked(StartMenu.viewQuestion) + typoOut("7") + asked(StartMenu.viewQuestion)
    }
    "return None at end of input" in {
      withInput("")(StartMenu.askView())._1 shouldBe None
    }
  }
