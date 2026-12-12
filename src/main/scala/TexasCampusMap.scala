import javafx.scene.canvas.Canvas
import javafx.scene.image.Image
import javafx.scene.layout.StackPane
import javafx.scene.paint.Color
import javafx.scene.text.{Font, TextAlignment}

import TexasSummers.Campus

final class TexasCampusMap extends StackPane:
  private val canvas = new Canvas(1, 218)
  private val overlay = new Canvas(1, 218)
  private val pen = canvas.getGraphicsContext2D
  private val studentImage = new Image(getClass.getResource("/texas-summers/student.png").toExternalForm)
  private var campus: Option[Campus] = None
  private var current = -1
  private var edge: Option[(Int, Int, Boolean)] = None
  private var route = Vector.empty[Int]
  private var positions = Vector.empty[(Double, Double)]
  private var student: Option[(Int, Int, Double)] = None

  setMinSize(140, 218)
  getChildren.addAll(canvas, overlay)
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
    redraw()

  def walk(from: Int, to: Int, progress: Double): Unit =
    student = Some((from, to, progress))
    drawStudent()

  private def drawStudent(): Unit =
    val marker = overlay.getGraphicsContext2D
    marker.clearRect(0, 0, overlay.getWidth, overlay.getHeight)
    student.foreach: (from, to, progress) =>
      val (x1, y1) = positions(from)
      val (x2, y2) = positions(to)
      val x = x1 + (x2 - x1) * progress
      val y = y1 + (y2 - y1) * progress
      marker.setFill(Color.WHITE)
      marker.fillOval(x + 3, y - 27, 26, 26)
      marker.setImageSmoothing(false)
      marker.drawImage(studentImage, x + 4, y - 26, 24, 24)

  private def redraw(): Unit =
    val width = canvas.getWidth
    val height = canvas.getHeight
    pen.setFill(Color.web("#edf4e8"))
    pen.fillRect(0, 0, width, height)
    pen.setStroke(Color.web("#dfebdc"))
    pen.setLineWidth(1)
    for x <- 0 until width.toInt by 24 do pen.strokeLine(x, 0, x, height)
    for y <- 0 until height.toInt by 24 do pen.strokeLine(0, y, width, y)

    campus.foreach: value =>
      val points = value.points
      val minX = points.map(_.x).min
      val maxX = points.map(_.x).max
      val minY = points.map(_.y).min
      val maxY = points.map(_.y).max
      val plotWidth = (width.toInt - 76).max(1)
      val plotHeight = (height.toInt - 70).max(1)
      val span = ((maxX - minX) * plotHeight).max((maxY - minY) * plotWidth).max(BigInt(1))
      def offset(twiceDelta: BigInt): Double =
        ((twiceDelta * plotWidth * plotHeight * 1000) / span).toDouble / 2000
      positions = points.map: point =>
        (width / 2 + offset(2 * point.x - minX - maxX),
          height / 2 - offset(2 * point.y - minY - maxY))

      def line(from: Int, to: Int): Unit =
        val (x1, y1) = positions(from)
        val (x2, y2) = positions(to)
        pen.strokeLine(x1, y1, x2, y2)

      pen.setStroke(Color.web("#086b60"))
      pen.setLineWidth(5)
      route.iterator.zip(route.iterator.drop(1)).foreach { case (from, to) => line(from, to) }
      edge.foreach: (from, to, improved) =>
        pen.setStroke(Color.web(if improved then "#a64b0c" else "#54647b"))
        pen.setLineWidth(3)
        pen.setLineDashes(6, 4)
        line(from, to)
        pen.setLineDashes()

      val large = value.shade.size > 60
      val highlighted = route.toSet ++ edge.iterator.flatMap(e => Iterator(e._1, e._2)) + current
      for index <- points.indices do
        val (x, y) = positions(index)
        if index == current then
          pen.setStroke(Color.web("#a64b0c"))
          pen.setLineWidth(2)
          pen.strokeOval(x - 13, y - 13, 26, 26)
        if index < value.shade.size then
          val detailed = !large || highlighted(index)
          pen.setFill(Color.web("#42815b"))
          if detailed then
            pen.setFill(Color.web("#6b5642"))
            pen.fillRect(x - 1.5, y + 5, 3, 5)
            pen.setFill(Color.web("#42815b"))
            pen.fillOval(x - 8, y - 8, 16, 16)
            pen.setFill(Color.WHITE)
            pen.setFont(Font.font(9))
            pen.setTextAlign(TextAlignment.CENTER)
            pen.fillText(index.toString, x, y + 3)
          else pen.fillOval(x - 2, y - 2, 4, 4)
        else
          val dormitory = index == value.shade.size
          pen.setFill(Color.web(if dormitory then "#a75239" else "#315d7c"))
          pen.fillRoundRect(x - 10, y - 8, 20, 16, 3, 3)
          pen.setStroke(Color.web("#f4ede1"))
          pen.setLineWidth(1.5)
          if dormitory then
            pen.strokeLine(x - 6, y, x + 6, y)
            pen.strokeLine(x - 9, y - 7, x - 6, y)
            pen.strokeLine(x - 9, y + 7, x - 6, y)
            pen.strokeLine(x + 9, y - 7, x + 6, y)
            pen.strokeLine(x + 9, y + 7, x + 6, y)
          else
            pen.strokeRect(x - 6, y - 4, 12, 8)
            pen.strokeLine(x, y - 4, x, y + 4)
          pen.setFont(Font.font(10))
          pen.setTextAlign(TextAlignment.CENTER)
          pen.setFill(Color.web("#17372b"))
          pen.fillText(if dormitory then "Dormitorio" else "Aula", x, y + 22)
    drawStudent()
