package project.view

// Builder Pattern: builds the decorated TUI renderer step by step
case class RendererBuilder(
  border: Boolean = false,
  legend: Boolean = false,
  solved: Boolean = false
):
  def withBorder(on: Boolean): RendererBuilder = copy(border = on)
  def withLegend(on: Boolean): RendererBuilder = copy(legend = on)
  def withSolved(on: Boolean): RendererBuilder = copy(solved = on)

  def build(): Renderer =
    val layers: List[(Boolean, Renderer => Renderer)] = List(
      solved -> (r => SolvedDecorator(r)),
      legend -> (r => LegendDecorator(r)),
      border -> (r => BorderDecorator(r))
    )
    layers.foldLeft(NetRenderer: Renderer) { case (r, (on, wrap)) =>
      if on then wrap(r) else r
    }
