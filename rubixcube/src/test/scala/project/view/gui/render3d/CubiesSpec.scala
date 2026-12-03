package project.view.gui.render3d

import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.matchers.should.Matchers
import project.model.*

class CubiesSpec extends AnyWordSpec with Matchers:

  val solved = Cubies.build(Cube.solvedCube)

  def colored(c: Cubie): Int = c.faces.count(_.color.isDefined)

  "Cubies.normals" should {
    "be the 6 axis directions" in {
      Cubies.normals shouldBe List(
        Vec3(1, 0, 0), Vec3(-1, 0, 0), Vec3(0, 1, 0),
        Vec3(0, -1, 0), Vec3(0, 0, 1), Vec3(0, 0, -1))
    }
  }

  "faceNormal" should {
    "match the standard orientation" in {
      Cubies.faceNormal(Face.U) shouldBe Vec3(0, 1, 0)
      Cubies.faceNormal(Face.D) shouldBe Vec3(0, -1, 0)
      Cubies.faceNormal(Face.F) shouldBe Vec3(0, 0, 1)
      Cubies.faceNormal(Face.B) shouldBe Vec3(0, 0, -1)
      Cubies.faceNormal(Face.R) shouldBe Vec3(1, 0, 0)
      Cubies.faceNormal(Face.L) shouldBe Vec3(-1, 0, 0)
    }
  }

  "inLayer" should {
    "find the cubies of a face" in {
      Cubies.inLayer(Vec3(1, 0, 0), Face.R) shouldBe true
      Cubies.inLayer(Vec3(1, 1, -1), Face.R) shouldBe true
      Cubies.inLayer(Vec3(0, 0, 0), Face.R) shouldBe false
      Cubies.inLayer(Vec3(-1, 0, 0), Face.R) shouldBe false
      Cubies.inLayer(Vec3(-1, 0, 0), Face.L) shouldBe true
    }
    "put exactly 9 cubies in every layer" in {
      Face.values.foreach { f =>
        solved.count(c => Cubies.inLayer(c.position, f)) shouldBe 9
      }
    }
    "put no middle cubie in any layer" in {
      Face.values.foreach(f => Cubies.inLayer(Vec3(0, 0, 0), f) shouldBe false)
    }
  }

  "build" should {
    "create 27 cubies at different places" in {
      solved.length shouldBe 27
      solved.map(_.position).distinct.length shouldBe 27
    }
    "put every cubie on the grid -1, 0, 1" in {
      solved.foreach { c =>
        List(c.position.x, c.position.y, c.position.z).foreach(v => List(-1.0, 0.0, 1.0) should contain(v))
      }
    }
    "give every cubie the 6 faces in normal order" in {
      solved.foreach(_.faces.map(_.normal) shouldBe Cubies.normals)
    }
    "color exactly 54 faces" in {
      solved.map(colored).sum shouldBe 54
    }
    "give 8 corners 3 colors, 12 edges 2, 6 centers 1 and the core 0" in {
      solved.count(colored(_) == 3) shouldBe 8
      solved.count(colored(_) == 2) shouldBe 12
      solved.count(colored(_) == 1) shouldBe 6
      solved.count(colored(_) == 0) shouldBe 1
    }
    "only color faces on the outside" in {
      solved.foreach { c =>
        c.faces.filter(_.color.isDefined).foreach(f => c.position.dot(f.normal) shouldBe 1.0)
      }
    }
    "color the solved cube by face" in {
      def colorOf(pos: Vec3, n: Vec3) =
        solved.find(_.position == pos).get.faces.find(_.normal == n).get.color
      colorOf(Vec3(0, 1, 0), Vec3(0, 1, 0)) shouldBe Some(Color.White)
      colorOf(Vec3(0, -1, 0), Vec3(0, -1, 0)) shouldBe Some(Color.Yellow)
      colorOf(Vec3(0, 0, 1), Vec3(0, 0, 1)) shouldBe Some(Color.Green)
      colorOf(Vec3(0, 0, -1), Vec3(0, 0, -1)) shouldBe Some(Color.Blue)
      colorOf(Vec3(1, 0, 0), Vec3(1, 0, 0)) shouldBe Some(Color.Red)
      colorOf(Vec3(-1, 0, 0), Vec3(-1, 0, 0)) shouldBe Some(Color.Orange)
      colorOf(Vec3(0, 0, 0), Vec3(0, 1, 0)) shouldBe None
      colorOf(Vec3(0, 1, 0), Vec3(0, -1, 0)) shouldBe None
    }
    "take the colors from the 3D stickers" in {
      val mixed = SequenceScramble("R U F' L2 D B' R2 U'").scramble(Cube.solvedCube)
      val cubies = Cubies.build(mixed)
      CubeGeometry.stickers(mixed).foreach { s =>
        val center = s.corners.reduce(_ + _) * 0.25
        val pos = center - s.normal * 0.5
        val cubie = cubies.find(c => (c.position - pos).length < 1e-9).get
        cubie.faces.find(f => (f.normal - s.normal).length < 1e-9).get.color shouldBe Some(s.color)
      }
    }
  }
