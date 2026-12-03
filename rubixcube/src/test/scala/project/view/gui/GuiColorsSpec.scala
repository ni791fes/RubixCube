package project.view.gui

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.Color

class GuiColorsSpec extends AnyWordSpec with Matchers:

  "GuiColors.toAwt" should {
    "map white"  in { GuiColors.toAwt(Color.White)  shouldBe java.awt.Color.WHITE }
    "map yellow" in { GuiColors.toAwt(Color.Yellow) shouldBe java.awt.Color.YELLOW }
    "map green"  in { GuiColors.toAwt(Color.Green)  shouldBe new java.awt.Color(0, 170, 0) }
    "map blue"   in { GuiColors.toAwt(Color.Blue)   shouldBe new java.awt.Color(0, 70, 200) }
    "map red"    in { GuiColors.toAwt(Color.Red)    shouldBe new java.awt.Color(200, 0, 0) }
    "map orange" in { GuiColors.toAwt(Color.Orange) shouldBe new java.awt.Color(255, 140, 0) }

    "give every color a different AWT color" in {
      Color.values.map(GuiColors.toAwt).toSet.size shouldBe 6
    }
    "never return the background, border or body color" in {
      Color.values.foreach { color =>
        GuiColors.toAwt(color) should not be GuiColors.background
        GuiColors.toAwt(color) should not be GuiColors.border
        GuiColors.toAwt(color) should not be GuiColors.body
      }
    }
  }

  "GuiColors" should {
    "use dark gray as background" in { GuiColors.background shouldBe java.awt.Color.DARK_GRAY }
    "use black as border"         in { GuiColors.border shouldBe java.awt.Color.BLACK }
    "use white as text"           in { GuiColors.text shouldBe java.awt.Color.WHITE }
    "use almost black for the cube body" in {
      GuiColors.body shouldBe new java.awt.Color(20, 20, 20)
    }
    "keep the body different from background and border" in {
      GuiColors.body should not be GuiColors.background
      GuiColors.body should not be GuiColors.border
    }
  }
