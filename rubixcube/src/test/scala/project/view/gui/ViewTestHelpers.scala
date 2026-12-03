package project.view.gui

import java.awt.image.BufferedImage

// shared helpers for the GUI tests
object ViewTestHelpers:

  // paint a view into an image so single pixels can be checked
  def paint(view: CubeView): BufferedImage =
    paintSized(view, CubeView.width, CubeView.height)

  // paint a view in a custom size
  def paintSized(view: CubeView, width: Int, height: Int): BufferedImage =
    val img = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
    view.peer.setSize(width, height)
    val g = img.createGraphics()
    view.peer.paint(g)
    g.dispose()
    img

  def countPixels(img: BufferedImage, rgb: Int): Int =
    (for
      x <- 0 until img.getWidth
      y <- 0 until img.getHeight
      if img.getRGB(x, y) == rgb
    yield 1).sum
