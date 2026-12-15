import javafx.scene.canvas.Canvas
import javafx.scene.layout.StackPane
import javafx.scene.paint.Color
import javafx.scene.text.{Font, TextAlignment}

import TexasSummers.Campus
import TexasTrace.Event

final class TexasGraphView extends StackPane:
  private val canvas = new Canvas
  private val pen = canvas.getGraphicsContext2D
  private val background = Color.web("#eef3f9")
  private val ink = Color.web("#193047")
  private val evaluatedColor = Color.web("#ad4b15")
  private val predecessorColor = Color.web("#526fa3")
  private val routeColor = Color.web("#086b60")
  private var shadeCount = 0
  private var costs = Array.empty[Option[BigInt]]
  private var predecessors = Array.empty[Int]
  private var settled = Set.empty[Int]
  private var current = -1
  private var evaluated: Option[(Int, Int)] = None
  private var route = Vector.empty[Int]
  private var tracedEdges = 0
  private var forward = false

  setMinSize(130, 96)
  setPrefSize(500, 218)
  canvas.setManaged(false)
  getChildren.add(canvas)

  override protected def layoutChildren(): Unit =
    val width = getWidth
    val height = getHeight
    if canvas.getWidth != width || canvas.getHeight != height then
      canvas.setWidth(width)
      canvas.setHeight(height)
      redraw()

  def reset(campus: Campus): Unit =
    shadeCount = campus.shade.size
    costs = Array.fill(shadeCount + 2)(None)
    costs(shadeCount) = Some(BigInt(0))
    predecessors = Array.fill(shadeCount + 2)(-1)
    settled = Set.empty
    current = -1
    evaluated = None
    route = Vector.empty
    tracedEdges = 0
    forward = false
    redraw()

  def record(event: Event): Unit =
    event match
      case Event.Settled(node, cost) =>
        settled += node
        costs(node) = Some(cost)
        current = node
        evaluated = None
      case Event.Evaluated(from, to, _, _, candidate, improved) =>
        current = from
        evaluated = Some((from, to))
        if improved then
          costs(to) = Some(candidate)
          predecessors(to) = from
    redraw()

  def reconstruct(path: Vector[Int], cost: BigInt): Unit =
    route = path
    current = -1
    evaluated = None
    costs(path.last) = Some(cost)
    showRoute(0)

  def showRoute(edges: Int, complete: Boolean = false): Unit =
    tracedEdges = edges
    forward = complete
    redraw()

  private def redraw(): Unit =
    val width = canvas.getWidth
    val height = canvas.getHeight
    pen.setFill(background)
    pen.fillRect(0, 0, width, height)
    if costs.isEmpty || width <= 0 || height <= 0 then return

    val labelScale = (width / 520).min(height / 218).max(0.85).min(1.6)
    val left = 36 * labelScale
    val right = width - left
    val innerWidth = (right - left - 72 * labelScale).max(1)
    val innerHeight = (height - 58 * labelScale).max(1)
    val columnLimit = if shadeCount >= 3 then (shadeCount + 1) / 2 else shadeCount.max(1)
    val columns = math.ceil(math.sqrt(shadeCount * innerWidth / innerHeight)).toInt.max(1).min(columnLimit)
    val rows = ((shadeCount + columns - 1) / columns).max(1)
    val columnSpacing = innerWidth / columns
    val rowSpacing = innerHeight / rows
    val dense = columnSpacing < 30 * labelScale || rowSpacing < 26 * labelScale ||
      (shadeCount > 6 && (columnSpacing < 48 * labelScale || rowSpacing < 39 * labelScale))
    val activeRoute =
      if route.isEmpty then Vector.empty
      else if forward then route
      else route.takeRight(tracedEdges + 1).reverse
    val recent = activeRoute.drop(activeRoute.size - 2).toSet
    val active = evaluated.iterator.flatMap((from, to) => Iterator(from, to)).toSet ++ recent + current
    val relevant = active ++ active.iterator.filter(costs.indices.contains)
      .map(predecessors.apply).filter(_ >= 0)

    def position(node: Int): (Double, Double) =
      if node == shadeCount then (left, height / 2)
      else if node == shadeCount + 1 then (right, height / 2)
      else
        val row = node / columns
        val inRow = (shadeCount - row * columns).min(columns)
        val x = width / 2 + (node % columns + (1 - inRow) / 2.0) * innerWidth / columns
        val y = if rows == 1 then height / 2 - innerHeight * 0.32
          else height / 2 + (row + (1 - rows) / 2.0) * innerHeight / rows
        (x, y)

    def detailed(node: Int): Boolean = !dense || node >= shadeCount || relevant(node)
    def radius(node: Int): Double = if detailed(node) then 14 * labelScale else 2

    def arrow(from: Int, to: Int, color: Color, thickness: Double, dashed: Boolean = false): Unit =
      val (x1, y1) = position(from)
      val (x2, y2) = position(to)
      val length = math.hypot(x2 - x1, y2 - y1)
      if length > 0 then
        val ux = (x2 - x1) / length
        val uy = (y2 - y1) / length
        val start = radius(from).min(length / 3)
        val end = radius(to).min(length / 3)
        // Separate an evaluation from a predecessor arrow over the same connection.
        val offset = if dashed && (predecessors(to) == from || predecessors(from) == to) then 5.0 else 0.0
        val x = x2 - ux * end - uy * offset
        val y = y2 - uy * end + ux * offset
        pen.setStroke(color)
        pen.setLineWidth(thickness)
        if dashed then pen.setLineDashes(5, 4)
        pen.strokeLine(x1 + ux * start - uy * offset, y1 + uy * start + ux * offset, x, y)
        pen.setLineDashes()
        val tip = (length - start - end).min(7)
        if tip >= 3 then
          pen.strokeLine(x, y, x - ux * tip + uy * 3, y - uy * tip - ux * 3)
          pen.strokeLine(x, y, x - ux * tip - uy * 3, y - uy * tip + ux * 3)

    if route.isEmpty then
      for node <- predecessors.indices if predecessors(node) >= 0 && (!dense || active(node)) do
        arrow(node, predecessors(node), predecessorColor, 1)
      evaluated.foreach { case (from, to) => arrow(from, to, evaluatedColor, 2, dashed = true) }
    else
      val edges = activeRoute.iterator.zip(activeRoute.iterator.drop(1))
      edges.zipWithIndex.foreach: (edge, index) =>
        val (from, to) = edge
        arrow(from, to, routeColor, if forward || index == tracedEdges - 1 then 3 else 1.5)

    pen.setTextAlign(TextAlignment.CENTER)
    val fontSize = 11 * labelScale
    pen.setFont(Font.font(fontSize))
    // Draw the labels of active nodes above the background of a dense graph.
    for nodes <- Seq(costs.indices.filterNot(detailed), costs.indices.filter(detailed)); node <- nodes do
      val (x, y) = position(node)
      val r = radius(node)
      val isSettled = settled(node)
      pen.setFill(if isSettled then Color.web("#cbdcf0") else Color.WHITE)
      pen.fillOval(x - r, y - r, 2 * r, 2 * r)
      pen.setStroke(if evaluated.exists((from, to) => node == from || node == to) then evaluatedColor
        else if recent(node) then routeColor else predecessorColor)
      pen.setLineWidth(if active(node) then 2.5 else 1)
      pen.strokeOval(x - r, y - r, 2 * r, 2 * r)
      if detailed(node) then
        pen.setFill(ink)
        val label = if node == shadeCount then "Dormitorio" else if node == shadeCount + 1 then "Aula" else node.toString
        pen.fillText(label, x, if node >= shadeCount then y - 20 * labelScale else y + 4 * labelScale)
        val cost = costs(node).fold("∞")(_.toString)
        val displayed = if cost.length <= 10 then cost else cost.take(9) + "…"
        val baseline = y + radius(node) + fontSize + labelScale
        val labelWidth = (displayed.length * 0.64 * fontSize + 4 * labelScale)
        pen.setFill(background)
        pen.fillRect(x - labelWidth / 2, baseline - fontSize, labelWidth, fontSize + 2 * labelScale)
        pen.setFill(ink)
        pen.fillText(displayed, x, baseline)
