import scalafx.geometry.{Insets, Pos}
import scalafx.scene.control.{Label, ScrollPane}
import scalafx.scene.layout.{Pane, StackPane, VBox}
import scalafx.scene.paint.Color
import scalafx.scene.shape.{Line, Polygon, Rectangle}

/** Separate visualization of the Fenwick Tree (BIT): cells, range bars, and query/update arrows. */
final class MovieFenwickView:
  import MovieFenwickView.*

  private val titleLabel = new Label("Fenwick Tree (BIT)"):
    style = "-fx-font-weight: bold; -fx-font-size: 14px;"

  private val formulaLabel = new Label("Esperando eventos..."):
    style =
      "-fx-font-family: monospace; -fx-font-weight: bold; -fx-font-size: 12px; " +
        "-fx-background-color: #f1f5f9; -fx-text-fill: #0f172a; " +
        "-fx-border-color: #cbd5e1; -fx-border-radius: 6; -fx-background-radius: 6; -fx-padding: 6 10 6 10;"
    wrapText = true

  private val legendLabel = new Label(
    "Colores: neutro = normal | morado = ruta de consulta (i → i - lsb(i)) | rojo = ruta de actualización (i → i + lsb(i))"
  ):
    style = "-fx-text-fill: #475569; -fx-font-size: 11px;"
    wrapText = true

  private val canvas = new Pane:
    padding = Insets(10)
    minHeight = 280

  private val scrollPane = new ScrollPane:
    content = canvas
    fitToHeight = false
    pannable = true
  VBox.setVgrow(scrollPane, scalafx.scene.layout.Priority.Always)

  val root: VBox = new VBox(10, titleLabel, formulaLabel, legendLabel, scrollPane):
    padding = Insets(14)

  private var visitedInQuery: Vector[(Int, Int)] = Vector.empty
  private var queryUpperBound: Int = 0

  def reset(): Unit =
    visitedInQuery = Vector.empty
    queryUpperBound = 0
    formulaLabel.text = "Esperando eventos..."
    canvas.children.clear()

  def update(event: MovieTraceEvent, state: MovieReplayState): Unit =
    event match
      case MovieTraceEvent.Initial(m, r) =>
        visitedInQuery = Vector.empty
        queryUpperBound = 0
        formulaLabel.text = s"Estado inicial: $m películas, $r espacios libres arriba (total = ${m + r} ranuras)."

      case MovieTraceEvent.QueryStart(reqNum, movie, _, upper) =>
        visitedInQuery = Vector.empty
        queryUpperBound = upper
        formulaLabel.text =
          if upper == 0 then s"Solicitud #$reqNum (película #$movie): prefixSum(0) = 0"
          else s"Solicitud #$reqNum (película #$movie): consultando prefixSum($upper)..."

      case MovieTraceEvent.QueryVisit(_, _, visitedIndex, nodeValue, runningSum) =>
        if !visitedInQuery.exists(_._1 == visitedIndex) then
          visitedInQuery = visitedInQuery :+ (visitedIndex -> nodeValue)
        val terms = visitedInQuery.map(v => s"BIT[${v._1}]").mkString(" + ")
        val vals = visitedInQuery.map(_._2).mkString(" + ")
        formulaLabel.text = s"prefixSum($queryUpperBound) = $terms = $vals = $runningSum"

      case MovieTraceEvent.QueryResult(reqNum, movie, _, moviesAbove) =>
        if visitedInQuery.nonEmpty then
          val terms = visitedInQuery.map(v => s"BIT[${v._1}]").mkString(" + ")
          val vals = visitedInQuery.map(_._2).mkString(" + ")
          formulaLabel.text = s"Solicitud #$reqNum (película #$movie): prefixSum($queryUpperBound) = $terms = $vals = $moviesAbove encima"
        else
          formulaLabel.text = s"Solicitud #$reqNum (película #$movie): prefixSum($queryUpperBound) = $moviesAbove encima"

      case MovieTraceEvent.RemoveFromOldPos(reqNum, movie, oldPos, bitDeltas) =>
        visitedInQuery = Vector.empty
        val deltasStr = bitDeltas.map { case (idx, newVal) => s"BIT[$idx]=$newVal (-1)" }.mkString(", ")
        formulaLabel.text = s"Solicitud #$reqNum (retira #$movie de pos $oldPos): $deltasStr"

      case MovieTraceEvent.PlaceAtNewTop(reqNum, movie, _, newPos, _, bitDeltas) =>
        visitedInQuery = Vector.empty
        val deltasStr = bitDeltas.map { case (idx, newVal) => s"BIT[$idx]=$newVal (+1)" }.mkString(", ")
        formulaLabel.text = s"Solicitud #$reqNum (coloca #$movie en pos $newPos): $deltasStr"

    renderDiagram(event, state)

  private def renderDiagram(event: MovieTraceEvent, state: MovieReplayState): Unit =
    canvas.children.clear()
    if state.totalSlots <= 0 then return

    val indices = fenwickIndicesToShow(state)
    val isCompact = state.totalSlots > MaxFullRenderSlots

    // Build column positions, inserting "…" gap markers where indices jump
    case class ColEntry(indexOpt: Option[Int], x: Double)
    val colsBuilder = Vector.newBuilder[ColEntry]
    var cursorX = LeftMargin
    var prevIdx = 0
    for idx <- indices do
      if isCompact && prevIdx > 0 && idx - prevIdx > 1 then
        colsBuilder += ColEntry(None, cursorX)
        cursorX += EllipsisWidth + CellGap
      colsBuilder += ColEntry(Some(idx), cursorX)
      cursorX += CellWidth + CellGap
      prevIdx = idx
    val cols = colsBuilder.result()
    val xByIndex: Map[Int, Double] = cols.collect { case ColEntry(Some(idx), x) => idx -> x }.toMap

    val nodes = Vector.newBuilder[scalafx.scene.Node]

    // 1. Draw cells (or "…" ellipsis)
    for ColEntry(idxOpt, x) <- cols do
      idxOpt match
        case None =>
          val dots = new Label("…"):
            layoutX = x
            layoutY = CellsY
            minWidth = EllipsisWidth
            prefWidth = EllipsisWidth
            minHeight = CellHeight
            prefHeight = CellHeight
            alignment = Pos.Center
            style = "-fx-font-weight: bold; -fx-font-size: 14px; -fx-text-fill: #64748b;"
          nodes += dots

        case Some(idx) =>
          val value = if idx < state.bitTree.length then state.bitTree(idx) else 0
          val cssClass =
            if state.highlightedUpdateIndices.contains(idx) then "bit-cell-update"
            else if state.highlightedQueryIndices.contains(idx) then "bit-cell-query"
            else "bit-cell"
          val cell = new Label(s"BIT[$idx]\n= $value"):
            layoutX = x
            layoutY = CellsY
            minWidth = CellWidth
            prefWidth = CellWidth
            minHeight = CellHeight
            prefHeight = CellHeight
            alignment = Pos.Center
            styleClass.add(cssClass)
          nodes += cell

    // 2. Draw range bars below cells: range (i - (i & -i), i] at level log2(i & -i)
    var maxLevel = 0
    for idx <- indices do
      val (rangeStart, _) = rangeFor(idx)
      val level = levelFor(idx)
      if level > maxLevel then maxLevel = level
      val rightX = xByIndex(idx) + CellWidth
      val leftX =
        if !isCompact then
          xByIndex.getOrElse(rangeStart, xByIndex(idx))
        else
          // In compact mode, span from the leftmost visible index in (idx - lsb, idx]
          indices.find(k => k >= rangeStart && k <= idx).flatMap(xByIndex.get).getOrElse(xByIndex(idx))

      val barWidth = math.max(CellWidth, rightX - leftX)
      val barY = BarsStartY + level * (BarHeight + BarGap)

      val isUpdate = state.highlightedUpdateIndices.contains(idx)
      val isQuery = state.highlightedQueryIndices.contains(idx)
      val (fillColor, strokeColor, textColor) =
        if isUpdate then (Color.web("#fecaca"), Color.web("#dc2626"), "#7f1d1d")
        else if isQuery then (Color.web("#ddd6fe"), Color.web("#7c3aed"), "#4c1d95")
        else (Color.web("#e2e8f0"), Color.web("#94a3b8"), "#334155")

      val rect = new Rectangle:
        width = barWidth
        height = BarHeight
        arcWidth = 6
        arcHeight = 6
        fill = fillColor
        stroke = strokeColor
        strokeWidth = if isUpdate || isQuery then 1.8 else 1.0

      val barText = new Label(s"($rangeStart..$idx]"):
        style = s"-fx-font-family: monospace; -fx-font-size: 10px; -fx-font-weight: bold; -fx-text-fill: $textColor;"

      val barStack = new StackPane:
        layoutX = leftX
        layoutY = barY
        minWidth = barWidth
        prefWidth = barWidth
        minHeight = BarHeight
        prefHeight = BarHeight
        children = Seq(rect, barText)
      nodes += barStack

    // 3. Draw query arrows: i -> i - (i & -i) when > 0
    event match
      case _: MovieTraceEvent.QueryVisit | _: MovieTraceEvent.QueryResult =>
        for (idx, _) <- visitedInQuery do
          val nextIdx = idx - (idx & -idx)
          if nextIdx > 0 then
            for
              fromX <- xByIndex.get(idx)
              toX <- xByIndex.get(nextIdx)
            do
              nodes ++= drawArcArrow(
                fromCenterX = fromX + CellWidth / 2.0,
                toCenterX = toX + CellWidth / 2.0,
                baseY = ArrowBaseY,
                color = Color.web("#7c3aed"),
                labelTextOpt = None
              )

      case MovieTraceEvent.RemoveFromOldPos(_, _, _, bitDeltas) =>
        for (idx, _) <- bitDeltas do
          val nextIdx = idx + (idx & -idx)
          if nextIdx <= state.totalSlots then
            for
              fromX <- xByIndex.get(idx)
              toX <- xByIndex.get(nextIdx)
            do
              nodes ++= drawArcArrow(
                fromCenterX = fromX + CellWidth / 2.0,
                toCenterX = toX + CellWidth / 2.0,
                baseY = ArrowBaseY,
                color = Color.web("#dc2626"),
                labelTextOpt = Some("-1")
              )

      case MovieTraceEvent.PlaceAtNewTop(_, _, _, _, _, bitDeltas) =>
        for (idx, _) <- bitDeltas do
          val nextIdx = idx + (idx & -idx)
          if nextIdx <= state.totalSlots then
            for
              fromX <- xByIndex.get(idx)
              toX <- xByIndex.get(nextIdx)
            do
              nodes ++= drawArcArrow(
                fromCenterX = fromX + CellWidth / 2.0,
                toCenterX = toX + CellWidth / 2.0,
                baseY = ArrowBaseY,
                color = Color.web("#dc2626"),
                labelTextOpt = Some("+1")
              )

      case _ => ()

    // Add delta badge above updated cells even when nextIdx is off-window
    event match
      case MovieTraceEvent.RemoveFromOldPos(_, _, _, bitDeltas) =>
        for (idx, newVal) <- bitDeltas; x <- xByIndex.get(idx) do
          nodes += deltaTag(x, "-1", newVal)
      case MovieTraceEvent.PlaceAtNewTop(_, _, _, _, _, bitDeltas) =>
        for (idx, newVal) <- bitDeltas; x <- xByIndex.get(idx) do
          nodes += deltaTag(x, "+1", newVal)
      case _ => ()

    canvas.children = nodes.result()
    val totalWidth = math.max(840.0, cursorX + LeftMargin)
    val totalHeight = math.max(260.0, BarsStartY + (maxLevel + 1) * (BarHeight + BarGap) + 20.0)
    canvas.minWidth = totalWidth
    canvas.prefWidth = totalWidth
    canvas.minHeight = totalHeight
    canvas.prefHeight = totalHeight

  private def deltaTag(cellX: Double, deltaStr: String, newVal: Int): Label =
    new Label(s"$deltaStr → $newVal"):
      layoutX = cellX
      layoutY = CellsY - 20.0
      minWidth = CellWidth
      prefWidth = CellWidth
      alignment = Pos.Center
      style =
        "-fx-font-family: monospace; -fx-font-size: 10px; -fx-font-weight: bold; " +
          "-fx-text-fill: #991b1b; -fx-background-color: #fee2e2; " +
          "-fx-border-color: #ef4444; -fx-border-radius: 4; -fx-background-radius: 4; -fx-padding: 1 3 1 3;"

  private def drawArcArrow(
      fromCenterX: Double,
      toCenterX: Double,
      baseY: Double,
      color: Color,
      labelTextOpt: Option[String]
  ): Seq[scalafx.scene.Node] =
    val arcY = baseY - 22.0
    val l1 = new Line:
      startX = fromCenterX; startY = baseY
      endX = fromCenterX; endY = arcY
      stroke = color
      strokeWidth = 1.8
    val l2 = new Line:
      startX = fromCenterX; startY = arcY
      endX = toCenterX; endY = arcY
      stroke = color
      strokeWidth = 1.8
    val l3 = new Line:
      startX = toCenterX; startY = arcY
      endX = toCenterX; endY = baseY
      stroke = color
      strokeWidth = 1.8
    val head = new Polygon:
      points ++= Seq(
        toCenterX - 4.0, baseY - 6.0,
        toCenterX + 4.0, baseY - 6.0,
        toCenterX, baseY
      )
      fill = color

    val badgeSeq = labelTextOpt.toSeq.map { txt =>
      new Label(txt):
        layoutX = (fromCenterX + toCenterX) / 2.0 - 12.0
        layoutY = arcY - 16.0
        style =
          "-fx-font-family: monospace; -fx-font-size: 10px; -fx-font-weight: bold; " +
            "-fx-text-fill: #991b1b; -fx-background-color: #ffffff; " +
            "-fx-border-color: #dc2626; -fx-border-radius: 3; -fx-background-radius: 3; -fx-padding: 0 3 0 3;"
    }
    Seq(l1, l2, l3, head) ++ badgeSeq

object MovieFenwickView:
  val MaxFullRenderSlots = 64
  private val LeftMargin = 16.0
  private val CellWidth = 64.0
  private val CellHeight = 38.0
  private val CellGap = 8.0
  private val EllipsisWidth = 26.0
  private val ArrowBaseY = 48.0
  private val CellsY = 52.0
  private val BarsStartY = 104.0
  private val BarHeight = 20.0
  private val BarGap = 6.0

  /** Returns the 1-based inclusive range `(i - (i & -i) + 1, i)` covered by `BIT[index]`. */
  def rangeFor(index: Int): (Int, Int) =
    val lsb = index & -index
    (index - lsb + 1, index)

  /** Returns `log2(index & -index)`, the tree level of `BIT[index]`. */
  def levelFor(index: Int): Int =
    Integer.numberOfTrailingZeros(index & -index)

  def fenwickIndicesToShow(state: MovieReplayState): Vector[Int] =
    if state.totalSlots <= MaxFullRenderSlots then (1 to state.totalSlots).toVector
    else
      val focus = Set.newBuilder[Int]
      (1 to math.min(20, state.totalSlots)).foreach(focus += _)
      state.highlightedQueryIndices.foreach(focus += _)
      state.highlightedUpdateIndices.foreach(focus += _)
      focus.result().toVector.sorted
