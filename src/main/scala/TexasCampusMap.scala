import javafx.scene.canvas.{Canvas, GraphicsContext}
import javafx.scene.image.{Image, WritableImage}
import javafx.scene.layout.StackPane
import javafx.scene.paint.{Color, ImagePattern}
import javafx.scene.text.{Font, FontWeight, TextAlignment}

import TexasSummers.Campus

final class TexasCampusMap extends StackPane:
  private val canvas = new Canvas
  private val overlay = new Canvas
  private val pen = canvas.getGraphicsContext2D
  private val marker = overlay.getGraphicsContext2D
  private var renderScale = 1.0
  private val sand = makeSand()
  private val roadRim = Color.web("#b57925")
  private val roadCream = Color.web("#f8e888")
  private val ink = Color.web("#472808")
  private val house = sprite("casa")
  private val classroom = sprite("edificio")
  private val tree = sprite("arbol")
  private val rock = sprite("roca")
  // Center of the planted foot on the bottom row of each source PNG.
  private val marioFrames = Vector((sprite("mario_der"), 49), (sprite("mario_izq"), 78))
  private val impossible = sprite("imposible")

  private case class Student(from: Int, to: Int, progress: Double, tick: Int)

  private var campus: Option[Campus] = None
  private var current = -1
  private var edge: Option[(Int, Int, Boolean)] = None
  private var route = Vector.empty[Int]
  private var positions = Vector.empty[(Int, Int)]
  private var student: Option[Student] = None
  private var invalid = false

  setMinSize(130, 96)
  setPrefSize(500, 218)
  canvas.setManaged(false)
  overlay.setManaged(false)
  getChildren.addAll(canvas, overlay)
  pen.setImageSmoothing(false)
  marker.setImageSmoothing(false)

  override protected def layoutChildren(): Unit =
    val width = getWidth
    val height = getHeight
    if canvas.getWidth != width || canvas.getHeight != height then
      canvas.setWidth(width)
      canvas.setHeight(height)
      overlay.setWidth(width)
      overlay.setHeight(height)
      redraw()

  def load(value: Campus): Unit =
    campus = Some(value)
    show()

  def show(node: Int = -1, evaluated: Option[(Int, Int, Boolean)] = None,
      optimal: Vector[Int] = Vector.empty): Unit =
    current = node
    edge = evaluated
    route = optimal
    student = None
    invalid = false
    redraw()

  def showInvalid(): Unit =
    invalid = true
    redraw()

  def walk(from: Int, to: Int, progress: Double, tick: Int): Unit =
    student = Some(Student(from, to, progress, tick))
    drawStudent()

  private def sprite(name: String): Image =
    new Image(getClass.getResource(s"/texas-summers/$name.png").toExternalForm)

  private def makeSand(): ImagePattern =
    val tileSize = 64
    val tile = new WritableImage(tileSize, tileSize)
    val colors = Vector("#bf832b", "#c98e30", "#d6a138", "#d9ac40", "#e1b94a").map(Color.web)
    val random = new scala.util.Random(3841)
    val pixels = tile.getPixelWriter
    for y <- 0 until tileSize by 2; x <- 0 until tileSize by 2 do
      val color = colors((random.nextInt(5) + random.nextInt(5)) / 2)
      for dy <- 0 until 2; dx <- 0 until 2 do pixels.setColor(x + dx, y + dy, color)
    new ImagePattern(tile, 0, 0, tileSize, tileSize, false)

  private def drawSprite(layer: GraphicsContext, image: Image, x: Double, y: Double, height: Int): Unit =
    val width = height * image.getWidth / image.getHeight
    val leftEdge = math.round(x - width / 2).toDouble
    val top = math.round(y - height).toDouble
    layer.drawImage(image, leftEdge, top, width, height)

  private def scaled(size: Int): Int = math.round(size * renderScale).toInt

  private def drawStudent(): Unit =
    if overlay.getWidth <= 0 || overlay.getHeight <= 0 then return
    marker.clearRect(0, 0, overlay.getWidth, overlay.getHeight)
    student.foreach: pose =>
      val Student(from, to, progress, tick) = pose
      val (x1, y1) = positions(from)
      val (x2, y2) = positions(to)
      val x = x1 + (x2 - x1) * progress
      val y = y1 + (y2 - y1) * progress
      val (image, footX) = marioFrames((tick / 3) % marioFrames.size)
      val height = scaled(33).toDouble
      val scale = height / image.getHeight
      marker.drawImage(image, math.round(x).toDouble - footX * scale,
        math.round(y).toDouble - height, image.getWidth * scale, height)

  private def locate(value: Campus, width: Int, height: Int): Vector[(Int, Int)] =
    val points = value.points
    val minX = points.map(_.x).min
    val maxX = points.map(_.x).max
    val minY = points.map(_.y).min
    val maxY = points.map(_.y).max
    val plotWidth = (width - scaled(100).max(72)).max(1)
    val topPadding = scaled(58)
    val bottomPadding = scaled(25).max(scaled(10).max(10) + scaled(10))
    val plotHeight = (height - topPadding - bottomPadding).max(1)
    val span = ((maxX - minX) * plotHeight).max((maxY - minY) * plotWidth).max(BigInt(1))
    def offset(twiceDelta: BigInt): Int =
      ((twiceDelta * plotWidth * plotHeight) / (2 * span)).toInt
    points.map: point =>
      (width / 2 + offset(2 * point.x - minX - maxX),
        topPadding + plotHeight / 2 - offset(2 * point.y - minY - maxY))

  private def drawRoad(width: Int, height: Int): Unit =
    if route.size < 2 then return
    val pixel = scaled(2).max(1)
    val columns = (width + pixel - 1) / pixel
    val rows = (height + pixel - 1) / pixel
    val pixels = new Array[Byte](columns * rows)

    // Stamp the same cross-section along each straight segment. The union keeps bends joined.
    for (from, to) <- route.iterator.zip(route.iterator.drop(1)) do
      val (x1, y1) = positions(from)
      val (x2, y2) = positions(to)
      val steps = math.ceil(2 * math.hypot(x2 - x1, y2 - y1) / pixel).toInt.max(1)
      for step <- 0 to steps do
        val t = step.toDouble / steps
        val x = x1 + (x2 - x1) * t
        val y = y1 + (y2 - y1) * t
        val column = (x / pixel).toInt
        val row = (y / pixel).toInt
        for sy <- (row - 5).max(0) to (row + 5).min(rows - 1);
            sx <- (column - 5).max(0) to (column + 5).min(columns - 1) do
          val dx = (sx + 0.5) - x / pixel
          val dy = (sy + 0.5) - y / pixel
          val distance = dx * dx + dy * dy
          val index = sy * columns + sx
          if distance <= 12.25 then pixels(index) = 2
          else if distance <= 20.25 && pixels(index) == 0 then pixels(index) = 1

    for row <- 0 until rows do
      var start = 0
      while start < columns do
        val tone = pixels(row * columns + start)
        var end = start + 1
        while end < columns && pixels(row * columns + end) == tone do end += 1
        if tone != 0 then
          pen.setFill(if tone == 2 then roadCream else roadRim)
          pen.fillRect(start * pixel, row * pixel, (end - start) * pixel, pixel)
        start = end

  private def drawDecoration(width: Int, height: Int): Unit =
    val spots = Seq((scaled(20), scaled(38)), (width - scaled(23), scaled(40)),
      (scaled(25), height - scaled(16)), (width - scaled(26), height - scaled(17)))
    for (x, y) <- spots if positions.forall((px, py) => math.hypot(px - x, py - y) > scaled(34)) do
      drawSprite(pen, rock, x, y, scaled(17))

  private def drawNodes(shadeCount: Int): Unit =
    val highlighted = route.toSet ++ edge.iterator.flatMap(e => Iterator(e._1, e._2)) + current
    val fontSize = scaled(10).max(10)
    val labelGap = scaled(4)
    pen.setFont(Font.font("Monospaced", FontWeight.BOLD, fontSize))
    pen.setTextAlign(TextAlignment.CENTER)
    // Draw farther points first to keep the base of a nearer sprite visible.
    for index <- positions.indices.sortBy(i => positions(i)._2) do
      val (x, y) = positions(index)
      val isShade = index < shadeCount
      if index == current then
        pen.setFill(ink)
        pen.fillRect(x - scaled(15), y - scaled(2), scaled(30), scaled(5))
      if isShade && shadeCount > 60 && !highlighted(index) then
        drawSprite(pen, tree, x, y, scaled(12))
        pen.setFill(ink)
        pen.fillText(index.toString, x, y + fontSize)
      else
        val image = if isShade then tree else if index == shadeCount then house else classroom
        val height = if isShade then 35 else if index == shadeCount then 38 else 51
        drawSprite(pen, image, x, y, scaled(height))
        val label = if isShade then index.toString else if index == shadeCount then "Dormitorio" else "Aula"
        val labelWidth = math.ceil(label.length * fontSize * 0.61).toInt + scaled(8)
        pen.setFill(ink)
        pen.fillRect(x - labelWidth / 2, y + labelGap, labelWidth, fontSize + scaled(4))
        pen.setFill(Color.web("#fff1b2"))
        pen.fillText(label, x, y + labelGap + fontSize + scaled(1))

  private def redraw(): Unit =
    val width = math.ceil(canvas.getWidth).toInt
    val height = math.ceil(canvas.getHeight).toInt
    if width == 0 || height == 0 then return
    renderScale = (width / 520.0).min(height / 218.0).max(0.42).min(4)
    val border = scaled(2).max(1)
    pen.setFill(ink)
    pen.fillRect(0, 0, width, height)
    pen.setFill(Color.web("#e8bc55"))
    pen.fillRect(border, border, width - 2 * border, height - 2 * border)
    pen.setFill(sand)
    pen.fillRect(2 * border, 2 * border, width - 4 * border, height - 4 * border)

    campus.foreach: value =>
      positions = locate(value, width, height)
      drawDecoration(width, height)
      drawRoad(width, height)
      edge.foreach: (from, to, improved) =>
        val (x1, y1) = positions(from)
        val (x2, y2) = positions(to)
        pen.setStroke(Color.web(if improved then "#774320" else "#755b46"))
        pen.setLineWidth(scaled(2).max(1))
        pen.setLineDashes(scaled(4), scaled(6))
        pen.strokeLine(x1, y1, x2, y2)
        pen.setLineDashes()
      drawNodes(value.shade.size)

    if invalid then
      val x = width / 2
      val y = height / 2
      pen.setFill(ink)
      pen.fillRect(x - scaled(27), y - scaled(24), scaled(54), scaled(48))
      pen.setFill(roadCream)
      pen.fillRect(x - scaled(24), y - scaled(21), scaled(48), scaled(42))
      drawSprite(pen, impossible, x, y + scaled(17), scaled(35))
    drawStudent()
