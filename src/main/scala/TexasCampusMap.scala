import javafx.scene.canvas.{Canvas, GraphicsContext}
import javafx.scene.image.{Image, WritableImage}
import javafx.scene.layout.StackPane
import javafx.scene.paint.{Color, ImagePattern}
import javafx.scene.text.{Font, FontWeight, TextAlignment}

import TexasSummers.Campus

final class TexasCampusMap extends StackPane:
  private val MapHeight = 218
  private val RoadPixel = 2
  private val canvas = new Canvas(1, MapHeight)
  private val overlay = new Canvas(1, MapHeight)
  private val pen = canvas.getGraphicsContext2D
  private val marker = overlay.getGraphicsContext2D
  private val labelFont = Font.font("Monospaced", FontWeight.BOLD, 10)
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

  setMinSize(140, MapHeight)
  getChildren.addAll(canvas, overlay)
  pen.setImageSmoothing(false)
  marker.setImageSmoothing(false)
  canvas.widthProperty.bind(widthProperty())
  overlay.widthProperty.bind(widthProperty())
  canvas.widthProperty.addListener((_, _, _) => redraw())
  overlay.widthProperty.addListener((_, _, _) => drawStudent())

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

  private def drawStudent(): Unit =
    marker.clearRect(0, 0, overlay.getWidth, overlay.getHeight)
    student.foreach: pose =>
      val Student(from, to, progress, tick) = pose
      val (x1, y1) = positions(from)
      val (x2, y2) = positions(to)
      val x = x1 + (x2 - x1) * progress
      val y = y1 + (y2 - y1) * progress
      val (image, footX) = marioFrames((tick / 3) % marioFrames.size)
      val height = 33.0
      val scale = height / image.getHeight
      marker.drawImage(image, math.round(x).toDouble - footX * scale,
        math.round(y).toDouble - height, image.getWidth * scale, height)

  private def locate(value: Campus, width: Int): Vector[(Int, Int)] =
    val points = value.points
    val minX = points.map(_.x).min
    val maxX = points.map(_.x).max
    val minY = points.map(_.y).min
    val maxY = points.map(_.y).max
    val plotWidth = (width - 100).max(1)
    val plotHeight = MapHeight - 90
    val span = ((maxX - minX) * plotHeight).max((maxY - minY) * plotWidth).max(BigInt(1))
    def offset(twiceDelta: BigInt): Int =
      ((twiceDelta * plotWidth * plotHeight) / (2 * span)).toInt
    points.map: point =>
      (width / 2 + offset(2 * point.x - minX - maxX),
        MapHeight / 2 + 14 - offset(2 * point.y - minY - maxY))

  private def drawRoad(width: Int): Unit =
    if route.size < 2 then return
    val columns = (width + RoadPixel - 1) / RoadPixel
    val rows = MapHeight / RoadPixel
    val pixels = new Array[Byte](columns * rows)

    // Stamp the same cross-section along each straight segment. The union keeps bends joined.
    for (from, to) <- route.iterator.zip(route.iterator.drop(1)) do
      val (x1, y1) = positions(from)
      val (x2, y2) = positions(to)
      val steps = math.ceil(math.hypot(x2 - x1, y2 - y1)).toInt.max(1)
      for step <- 0 to steps do
        val t = step.toDouble / steps
        val x = x1 + (x2 - x1) * t
        val y = y1 + (y2 - y1) * t
        val column = (x / RoadPixel).toInt
        val row = (y / RoadPixel).toInt
        for sy <- (row - 5).max(0) to (row + 5).min(rows - 1);
            sx <- (column - 5).max(0) to (column + 5).min(columns - 1) do
          val dx = (sx + 0.5) * RoadPixel - x
          val dy = (sy + 0.5) * RoadPixel - y
          val distance = dx * dx + dy * dy
          val index = sy * columns + sx
          if distance <= 49 then pixels(index) = 2
          else if distance <= 81 && pixels(index) == 0 then pixels(index) = 1

    for row <- 0 until rows do
      var start = 0
      while start < columns do
        val tone = pixels(row * columns + start)
        var end = start + 1
        while end < columns && pixels(row * columns + end) == tone do end += 1
        if tone != 0 then
          pen.setFill(if tone == 2 then roadCream else roadRim)
          pen.fillRect(start * RoadPixel, row * RoadPixel, (end - start) * RoadPixel, RoadPixel)
        start = end

  private def drawDecoration(width: Int): Unit =
    val spots = Seq((20, 38), (width - 23, 40), (25, MapHeight - 16), (width - 26, MapHeight - 17))
    for (x, y) <- spots if positions.forall((px, py) => math.hypot(px - x, py - y) > 34) do
      drawSprite(pen, rock, x, y, 17)

  private def drawNodes(shadeCount: Int): Unit =
    val highlighted = route.toSet ++ edge.iterator.flatMap(e => Iterator(e._1, e._2)) + current
    // Draw farther points first to keep the base of a nearer sprite visible.
    for index <- positions.indices.sortBy(i => positions(i)._2) do
      val (x, y) = positions(index)
      val isShade = index < shadeCount
      if index == current then
        pen.setFill(ink)
        pen.fillRect(x - 15, y - 2, 30, 5)
      if isShade && shadeCount > 60 && !highlighted(index) then
        drawSprite(pen, tree, x, y, 12)
        pen.setFont(labelFont)
        pen.setFill(ink)
        pen.setTextAlign(TextAlignment.CENTER)
        pen.fillText(index.toString, x, y + 9)
      else
        val image = if isShade then tree else if index == shadeCount then house else classroom
        val height = if isShade then 35 else if index == shadeCount then 38 else 51
        drawSprite(pen, image, x, y, height)
        val label = if isShade then index.toString else if index == shadeCount then "Dormitorio" else "Aula"
        val labelWidth = label.length * 6 + 8
        pen.setFill(ink)
        pen.fillRect(x - labelWidth / 2, y + 4, labelWidth, 14)
        pen.setFill(Color.web("#fff1b2"))
        pen.setFont(labelFont)
        pen.setTextAlign(TextAlignment.CENTER)
        pen.fillText(label, x, y + 15)

  private def redraw(): Unit =
    val width = math.ceil(canvas.getWidth).toInt
    pen.setFill(ink)
    pen.fillRect(0, 0, width, MapHeight)
    pen.setFill(Color.web("#e8bc55"))
    pen.fillRect(2, 2, width - 4, MapHeight - 4)
    pen.setFill(sand)
    pen.fillRect(4, 4, width - 8, MapHeight - 8)

    campus.foreach: value =>
      positions = locate(value, width)
      drawDecoration(width)
      drawRoad(width)
      edge.foreach: (from, to, improved) =>
        val (x1, y1) = positions(from)
        val (x2, y2) = positions(to)
        pen.setStroke(Color.web(if improved then "#774320" else "#755b46"))
        pen.setLineWidth(2)
        pen.setLineDashes(4, 6)
        pen.strokeLine(x1, y1, x2, y2)
        pen.setLineDashes()
      drawNodes(value.shade.size)

    if invalid then
      val x = width / 2
      val y = MapHeight / 2
      pen.setFill(ink)
      pen.fillRect(x - 27, y - 24, 54, 48)
      pen.setFill(roadCream)
      pen.fillRect(x - 24, y - 21, 48, 42)
      drawSprite(pen, impossible, x, y + 17, 35)
    drawStudent()
