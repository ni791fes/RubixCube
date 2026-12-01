package project.view

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class RendererBuilderSpec extends AnyWordSpec with Matchers:

  val solved = Cube.solvedCube
  val moved  = Cube.solvedCube.applyMove(Move.fromString("R").get)
  val cubes  = List(solved, moved)

  def sameOutput(a: Renderer, b: Renderer): Unit =
    cubes.foreach(cube => a.render(cube) shouldBe b.render(cube))

  // ---------- defaults ----------

  "A new RendererBuilder" should {
    "have every option off" in {
      RendererBuilder() shouldBe RendererBuilder(false, false, false)
    }
    "build the plain NetRenderer" in {
      sameOutput(RendererBuilder().build(), NetRenderer)
    }
  }

  // ---------- setters ----------

  "withBorder" should {
    "set only border" in {
      RendererBuilder().withBorder(true) shouldBe RendererBuilder(border = true)
    }
    "turn border off again" in {
      RendererBuilder(border = true).withBorder(false) shouldBe RendererBuilder()
    }
  }

  "withLegend" should {
    "set only legend" in {
      RendererBuilder().withLegend(true) shouldBe RendererBuilder(legend = true)
    }
    "turn legend off again" in {
      RendererBuilder(legend = true).withLegend(false) shouldBe RendererBuilder()
    }
  }

  "withSolved" should {
    "set only solved" in {
      RendererBuilder().withSolved(true) shouldBe RendererBuilder(solved = true)
    }
    "turn solved off again" in {
      RendererBuilder(solved = true).withSolved(false) shouldBe RendererBuilder()
    }
  }

  "The setters" should {
    "not change the original builder" in {
      val original = RendererBuilder()
      original.withBorder(true).withLegend(true).withSolved(true)
      original shouldBe RendererBuilder()
    }
    "be chainable" in {
      RendererBuilder().withBorder(true).withLegend(true).withSolved(true) shouldBe
        RendererBuilder(true, true, true)
    }
    "keep other options" in {
      RendererBuilder(true, true, true).withLegend(false) shouldBe
        RendererBuilder(border = true, legend = false, solved = true)
    }
  }

  // ---------- build: every combination ----------

  "build" should {
    "add only the border" in {
      sameOutput(RendererBuilder(border = true).build(), BorderDecorator(NetRenderer))
    }
    "add only the legend" in {
      sameOutput(RendererBuilder(legend = true).build(), LegendDecorator(NetRenderer))
    }
    "add only the solved marker" in {
      sameOutput(RendererBuilder(solved = true).build(), SolvedDecorator(NetRenderer))
    }
    "add border and legend (border outside)" in {
      sameOutput(RendererBuilder(border = true, legend = true).build(),
        BorderDecorator(LegendDecorator(NetRenderer)))
    }
    "add border and solved (border outside)" in {
      sameOutput(RendererBuilder(border = true, solved = true).build(),
        BorderDecorator(SolvedDecorator(NetRenderer)))
    }
    "add legend and solved (legend outside)" in {
      sameOutput(RendererBuilder(legend = true, solved = true).build(),
        LegendDecorator(SolvedDecorator(NetRenderer)))
    }
    "add all three in the right order" in {
      sameOutput(RendererBuilder(true, true, true).build(),
        BorderDecorator(LegendDecorator(SolvedDecorator(NetRenderer))))
    }
  }

  // ---------- build: visible effects ----------

  "The built renderer" should {
    val line   = "=" * 28
    val legend = "U=white"

    "start and end with the border only if border is on" in {
      val withBorder = RendererBuilder(border = true).build().render(solved)
      withBorder should startWith(line)
      withBorder should endWith(line)
      RendererBuilder().build().render(solved) should not startWith line
    }
    "contain the legend only if legend is on" in {
      RendererBuilder(legend = true).build().render(solved) should include(legend)
      RendererBuilder().build().render(solved) should not include legend
    }
    "show solved only if solved is on and the cube is solved" in {
      RendererBuilder(solved = true).build().render(solved) should include("✓ solved")
      RendererBuilder(solved = true).build().render(moved) should not include "✓ solved"
      RendererBuilder().build().render(solved) should not include "✓ solved"
    }
    "put the solved marker before the legend" in {
      val out = RendererBuilder(legend = true, solved = true).build().render(solved)
      out.indexOf("✓ solved") should be < out.indexOf(legend)
    }
    "render different cubes differently" in {
      val r = RendererBuilder(true, true, true).build()
      r.render(solved) should not be r.render(moved)
    }
  }
