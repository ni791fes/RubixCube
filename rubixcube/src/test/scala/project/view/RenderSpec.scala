package project.view

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import java.io.ByteArrayOutputStream
import project.model.*

class RendererSpec extends AnyWordSpec with Matchers:

  // ---------- helpers ----------

  def capture[A](block: => A): (A, String) =
    val out = ByteArrayOutputStream()
    val result = Console.withOut(out)(block)
    (result, out.toString)

  val nl = System.lineSeparator

  val W = Color.White
  val Y = Color.Yellow
  val G = Color.Green
  val B = Color.Blue
  val R = Color.Red
  val O = Color.Orange

  // asymmetric 3x3 pattern: detects swapped rows/cols and transposing
  def pattern(a: Color, b: Color, c: Color): List[List[Color]] =
    List(List(a, a, b), List(c, a, a), List(b, c, c))

  // every face different and asymmetric
  val testCube: Cube = Cube.solvedCube.copy(
    w = pattern(W, R, G),
    o = pattern(O, B, Y),
    r = pattern(R, Y, W),
    g = pattern(G, O, B),
    b = pattern(B, W, O),
    y = pattern(Y, G, R)
  )

  val movedCube: Cube = Cube.solvedCube.applyMove(Move.fromString("R").get)

  // renderer that only says which cube it got
  object StubRenderer extends Renderer:
    def render(cube: Cube): String =
      if cube == Cube.solvedCube then "SOLVED-CUBE" else "OTHER-CUBE"

  val line = "=" * 28
  val legend = "\n  U=white  D=yellow  F=green\n  B=blue   L=orange  R=red"

  // face name -> (face, originRow, originCol)
  def layout(cube: Cube): List[(String, List[List[Color]], Int, Int)] = List(
    ("green",  cube.g, 4, 1),
    ("white",  cube.w, 4, 4),
    ("blue",   cube.b, 4, 7),
    ("yellow", cube.y, 4, 10),
    ("orange", cube.o, 1, 4),
    ("red",    cube.r, 7, 4)
  )

  // ---------- colorSquare ----------

  "colorSquare" should {
    "return the exact ANSI string for every color" in {
      colorSquare(W) shouldBe "\u001b[48;5;15m  \u001b[0m"
      colorSquare(Y) shouldBe "\u001b[48;5;226m  \u001b[0m"
      colorSquare(G) shouldBe "\u001b[48;5;46m  \u001b[0m"
      colorSquare(B) shouldBe "\u001b[48;5;21m  \u001b[0m"
      colorSquare(R) shouldBe "\u001b[48;5;196m  \u001b[0m"
      colorSquare(O) shouldBe "\u001b[48;5;208m  \u001b[0m"
    }
    "return a different string for every color" in {
      Color.values.map(colorSquare).toSet.size shouldBe Color.values.length
    }
  }

  // ---------- emptyScreen ----------

  "emptyScreen" should {
    "have 11 rows" in {
      emptyScreen.length shouldBe 11
    }
    "have 14 columns in every row" in {
      emptyScreen.foreach(_.length shouldBe 14)
    }
    "contain only two spaces in every cell" in {
      emptyScreen.flatten.foreach(_ shouldBe "  ")
    }
  }

  // ---------- setPixel ----------

  "setPixel" should {
    val matrix = List.fill(3)(List.fill(5)("."))

    "set exactly the given cell" in {
      setPixel(matrix, 1, 3, R)(1)(3) shouldBe colorSquare(R)
    }
    "not swap row and column" in {
      val result = setPixel(matrix, 1, 3, R)
      result(1)(3) shouldBe colorSquare(R)
      result(0)(1) shouldBe "."
    }
    "change no other cell" in {
      val result = setPixel(matrix, 1, 3, R)
      for
        r <- 0 until 3
        c <- 0 until 5
        if (r, c) != (1, 3)
      do result(r)(c) shouldBe "."
    }
    "keep the dimensions" in {
      val result = setPixel(matrix, 1, 3, R)
      result.length shouldBe 3
      result.foreach(_.length shouldBe 5)
    }
    "work at the corners" in {
      setPixel(matrix, 0, 0, G)(0)(0) shouldBe colorSquare(G)
      setPixel(matrix, 2, 4, B)(2)(4) shouldBe colorSquare(B)
    }
    "overwrite an already set cell" in {
      val once  = setPixel(matrix, 1, 1, R)
      val twice = setPixel(once, 1, 1, B)
      twice(1)(1) shouldBe colorSquare(B)
    }
  }

  // ---------- drawFace ----------

  "drawFace" should {
    val matrix = List.fill(5)(List.fill(6)("."))
    // 2x3 face (not square) to catch swapped row/col indices
    val face = List(List(W, R, G), List(B, Y, O))

    "draw every pixel at origin + offset" in {
      val result = drawFace(matrix, face, 1, 2)
      result(1)(2) shouldBe colorSquare(W)
      result(1)(3) shouldBe colorSquare(R)
      result(1)(4) shouldBe colorSquare(G)
      result(2)(2) shouldBe colorSquare(B)
      result(2)(3) shouldBe colorSquare(Y)
      result(2)(4) shouldBe colorSquare(O)
    }
    "change no cell outside the face" in {
      val result = drawFace(matrix, face, 1, 2)
      for
        r <- 0 until 5
        c <- 0 until 6
        if !(r >= 1 && r <= 2 && c >= 2 && c <= 4)
      do result(r)(c) shouldBe "."
    }
    "work at origin 0,0" in {
      val result = drawFace(matrix, face, 0, 0)
      result(0)(0) shouldBe colorSquare(W)
      result(1)(2) shouldBe colorSquare(O)
      result(2)(0) shouldBe "."
    }
    "return the matrix unchanged for an empty face" in {
      drawFace(matrix, Nil, 1, 1) shouldBe matrix
    }
    "keep the dimensions" in {
      val result = drawFace(matrix, face, 1, 2)
      result.length shouldBe 5
      result.foreach(_.length shouldBe 6)
    }
  }

  // ---------- drawCubeNet ----------

  "drawCubeNet" should {
    val net = drawCubeNet(testCube)

    "have 11 rows and 14 columns" in {
      net.length shouldBe 11
      net.foreach(_.length shouldBe 14)
    }
    "place every face pixel at the right position" in {
      layout(testCube).foreach { (name, face, originRow, originCol) =>
        for
          r <- 0 until 3
          c <- 0 until 3
        do
          withClue(s"$name face, row $r, col $c: ") {
            net(originRow + r)(originCol + c) shouldBe colorSquare(face(r)(c))
          }
      }
    }
    "place the corners exactly (hard coded)" in {
      net(1)(4)   shouldBe colorSquare(testCube.o(0)(0))  // orange top left
      net(3)(6)   shouldBe colorSquare(testCube.o(2)(2))  // orange bottom right
      net(4)(1)   shouldBe colorSquare(testCube.g(0)(0))  // green top left
      net(4)(4)   shouldBe colorSquare(testCube.w(0)(0))  // white top left
      net(4)(7)   shouldBe colorSquare(testCube.b(0)(0))  // blue top left
      net(4)(10)  shouldBe colorSquare(testCube.y(0)(0))  // yellow top left
      net(6)(12)  shouldBe colorSquare(testCube.y(2)(2))  // yellow bottom right
      net(7)(4)   shouldBe colorSquare(testCube.r(0)(0))  // red top left
      net(9)(6)   shouldBe colorSquare(testCube.r(2)(2))  // red bottom right
    }
    "leave every other cell empty" in {
      val colored =
        (for
          (_, _, originRow, originCol) <- layout(testCube)
          r <- 0 until 3
          c <- 0 until 3
        yield (originRow + r, originCol + c)).toSet

      colored.size shouldBe 54
      for
        r <- 0 until 11
        c <- 0 until 14
        if !colored.contains((r, c))
      do
        withClue(s"cell ($r, $c): ") { net(r)(c) shouldBe "  " }
    }
    "have empty first and last rows and empty first column" in {
      net.head.foreach(_ shouldBe "  ")
      net.last.foreach(_ shouldBe "  ")
      net.foreach(_.head shouldBe "  ")
    }
    "draw the solved cube with one color per face" in {
      val solvedNet = drawCubeNet(Cube.solvedCube)
      layout(Cube.solvedCube).foreach { (_, face, originRow, originCol) =>
        val expected = colorSquare(face(1)(1))
        for
          r <- 0 until 3
          c <- 0 until 3
        do solvedNet(originRow + r)(originCol + c) shouldBe expected
      }
    }
    "differ for different cubes" in {
      drawCubeNet(Cube.solvedCube) should not be drawCubeNet(movedCube)
    }
  }

  // ---------- printMatrix ----------

  "printMatrix" should {
    "print every row joined without separator" in {
      val matrix = List(List("a", "b"), List("c", "d"))
      capture(printMatrix(matrix))._2 shouldBe s"ab${nl}cd$nl"
    }
    "print nothing for an empty matrix" in {
      capture(printMatrix(Nil))._2 shouldBe ""
    }
    "print an empty line for an empty row" in {
      capture(printMatrix(List(Nil)))._2 shouldBe nl
    }
  }

  // ---------- render (top level) ----------

  "render" should {
    "print the cube net line by line" in {
      val expected = drawCubeNet(testCube).map(_.mkString + nl).mkString
      capture(render(testCube))._2 shouldBe expected
    }
    "print 11 lines" in {
      capture(render(testCube))._2.split(nl).length shouldBe 11
    }
  }

  // ---------- NetRenderer ----------

  "NetRenderer" should {
    val out = NetRenderer.render(testCube)

    "join the net with newlines" in {
      out shouldBe drawCubeNet(testCube).map(_.mkString).mkString("\n")
    }
    "have exactly 11 lines" in {
      out.split("\n", -1).length shouldBe 11
    }
    "not end with a newline" in {
      out should not endWith "\n"
    }
    "start with an empty row" in {
      out.split("\n").head shouldBe "  " * 14
    }
    "contain every face color" in {
      Color.values.foreach(color => out should include(colorSquare(color)))
    }
    "differ for different cubes" in {
      NetRenderer.render(Cube.solvedCube) should not be NetRenderer.render(movedCube)
    }
  }

  // ---------- RendererDecorator ----------

  "RendererDecorator" should {
    "pass the cube through unchanged" in {
      val plain = new RendererDecorator(StubRenderer) {}
      plain.render(Cube.solvedCube) shouldBe "SOLVED-CUBE"
      plain.render(movedCube) shouldBe "OTHER-CUBE"
    }
  }

  // ---------- BorderDecorator ----------

  "BorderDecorator" should {
    "wrap the output with exactly 28 '=' above and below" in {
      BorderDecorator(StubRenderer).render(Cube.solvedCube) shouldBe
        s"$line\nSOLVED-CUBE\n$line"
    }
    "use a line of length 28" in {
      val first = BorderDecorator(StubRenderer).render(movedCube).split("\n").head
      first.length shouldBe 28
      first.forall(_ == '=') shouldBe true
    }
    "pass the cube to the inner renderer" in {
      BorderDecorator(StubRenderer).render(movedCube) shouldBe s"$line\nOTHER-CUBE\n$line"
    }
  }

  // ---------- SolvedDecorator ----------

  "SolvedDecorator" should {
    "append the solved line for a solved cube" in {
      SolvedDecorator(StubRenderer).render(Cube.solvedCube) shouldBe
        "SOLVED-CUBE\n  ✓ solved"
    }
    "append nothing for an unsolved cube" in {
      SolvedDecorator(StubRenderer).render(movedCube) shouldBe "OTHER-CUBE"
    }
    "append nothing for the test cube" in {
      SolvedDecorator(StubRenderer).render(testCube) shouldBe "OTHER-CUBE"
    }
  }

  // ---------- LegendDecorator ----------

  "LegendDecorator" should {
    "append the exact legend" in {
      LegendDecorator(StubRenderer).render(Cube.solvedCube) shouldBe "SOLVED-CUBE" + legend
    }
    "append the legend for any cube" in {
      LegendDecorator(StubRenderer).render(movedCube) shouldBe "OTHER-CUBE" + legend
    }
  }

  // ---------- stacking ----------

  "Stacked decorators" should {
    val stacked = BorderDecorator(LegendDecorator(SolvedDecorator(StubRenderer)))

    "apply all layers in the right order for a solved cube" in {
      stacked.render(Cube.solvedCube) shouldBe
        s"$line\nSOLVED-CUBE\n  ✓ solved$legend\n$line"
    }
    "skip the solved line for an unsolved cube" in {
      stacked.render(movedCube) shouldBe s"$line\nOTHER-CUBE$legend\n$line"
    }
    "work with the real NetRenderer" in {
      val real = BorderDecorator(LegendDecorator(SolvedDecorator(NetRenderer)))
      real.render(Cube.solvedCube) shouldBe
        s"$line\n${NetRenderer.render(Cube.solvedCube)}\n  ✓ solved$legend\n$line"
    }
  }
