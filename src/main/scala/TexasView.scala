import javafx.animation.PauseTransition
import javafx.concurrent.Task
import javafx.geometry.Insets
import javafx.scene.control.{Button, Label, TextArea, Tooltip}
import javafx.scene.layout.{HBox, Priority, VBox as FxVBox}
import javafx.util.Duration
import scala.util.{Failure, Success, Try}
import scalafx.scene.layout.VBox

import TexasSummers.{Campus, Event, Result, Trace}

object TexasView:
  private val EventLimit = 240
  private val FramesPerLeg = 10
  private val Sample = "3\n1 1\n2 -2\n5 -1\n0 0\n9 0"

  private enum Step:
    case Ready
    case Search(event: Event)
    case Optimal(result: Result, route: Vector[Int])
    case Walk(from: Int, to: Int, frame: Int, shadeStop: Boolean)

  def create(): VBox = new VBox(new CampusPane)

  private final class CampusPane extends FxVBox(7):
    private val input = new TextArea(Sample)
    private val map = new TexasCampusMap
    private val status = new Label
    private val costs = new Label
    private val summary = new Label
    private var campus = TexasSummers.parse(Sample.linesIterator)
    private var pending: Option[Task[Trace]] = None
    private var delayMillis = 340

    private val scheduler = new Scheduler:
      def schedule(callback: () => Unit): () => Unit =
        val timer = new PauseTransition(Duration.millis(delayMillis))
        timer.setOnFinished(_ => callback())
        timer.play()
        () => timer.stop()

    private val player = new Player[Step](scheduler, showStep)
    private val playback = new HBox(6, button("Reproducir")(player.play()),
      button("Pausar")(player.pause()), button("Siguiente")(player.next()),
      button("Reiniciar")(player.restart()))

    setPadding(new Insets(9, 12, 9, 12))
    getStyleClass.add("texas-campus")
    getStylesheets.add(getClass.getResource("/texas-summers/campus.css").toExternalForm)
    input.setPrefColumnCount(15)
    input.setPrefRowCount(7)
    input.setTooltip(new Tooltip("Cantidad de sombras, pares x y de las sombras, dormitorio y aula."))
    val hint = new Label("Cantidad · sombras\nDormitorio · aula")
    val editor = new FxVBox(5, new Label("Coordenadas (x y)"), input, hint, button("Ejecutar")(runInput()))
    val legend = new Label("Casa: dormitorio · Edificio: aula · Árboles: sombra\nTramo evaluado: discontinuo · Ruta óptima: verde")
    val mapPanel = new FxVBox(4, map, legend)
    HBox.setHgrow(mapPanel, Priority.ALWAYS)
    status.setWrapText(true)
    costs.setWrapText(true)
    summary.setWrapText(true)
    summary.getStyleClass.add("texas-summary")
    getChildren.addAll(new HBox(12, editor, mapPanel), playback, status, costs, summary)
    runInput()

    private def button(title: String)(action: => Unit): Button =
      val control = new Button(title)
      control.setOnAction(_ => action)
      control

    private def runInput(): Unit =
      player.load(Vector.empty)
      playback.setDisable(true)
      pending.foreach(_.cancel())
      pending = None
      map.show()
      costs.setText("")
      costs.setTooltip(null)
      summary.setText("")
      Try(TexasSummers.parse(input.getText.linesIterator)) match
        case Failure(error: IllegalArgumentException) if !error.isInstanceOf[NumberFormatException] =>
          status.setText(error.getMessage.stripPrefix("requirement failed: "))
        case Failure(_) =>
          status.setText("Ingresa la cantidad de sombras y un par de enteros por punto.")
        case Success(value) =>
          campus = value
          map.load(value)
          status.setText("Calculando la ruta…")
          val job = new Task[Trace]:
            override def call(): Trace = TexasSummers.trace(value, EventLimit)
          pending = Some(job)
          job.setOnSucceeded: _ =>
            if pending.contains(job) then
              pending = None
              val trace = job.getValue
              val result = trace.result
              val route = Vector(value.shade.size) ++ result.shadeIndices :+ (value.shade.size + 1)
              val walk = route.iterator.zip(route.iterator.drop(1)).flatMap: (from, to) =>
                (1 to FramesPerLeg).iterator.map: frame =>
                  Step.Walk(from, to, frame, frame == FramesPerLeg && to < value.shade.size)
              player.load(Iterator(Step.Ready) ++ trace.events.iterator.map(Step.Search.apply) ++
                Iterator(Step.Optimal(result, route)) ++ walk)
              if trace.partial then
                summary.setText(s"Reproducción parcial · ${trace.events.size} eventos · ruta completa")
              playback.setDisable(false)
              player.restart()
          job.setOnFailed: _ =>
            if pending.contains(job) then
              pending = None
              status.setText("No se pudo calcular la ruta.")
          val worker = new Thread(job, "texas-summers")
          worker.setDaemon(true)
          worker.start()

    private def name(index: Int): String =
      if index < campus.shade.size then s"Sombra $index"
      else if index == campus.shade.size then "Dormitorio"
      else "Aula"

    private def showStep(step: Step): Unit =
      step match
        case Step.Ready =>
          delayMillis = 340
          map.show()
          status.setText("Dijkstra listo")
          costs.setText("")
          costs.setTooltip(null)
        case Step.Search(Event.Settled(node, cost)) =>
          map.show(node)
          status.setText(s"Nodo fijado · ${name(node)}")
          costs.setText(s"Costo acumulado · $cost")
        case Step.Search(Event.Evaluated(from, to, previous, segment, candidate, improved)) =>
          map.show(from, Some((from, to, improved)))
          val action = if improved then "Mejora" else "Evaluación"
          val accumulated = if improved then "Nuevo acumulado" else "Acumulado candidato"
          status.setText(s"$action · ${name(from)} → ${name(to)}")
          costs.setText(s"Anterior ${previous.fold("∞")(_.toString)} · Tramo $segment · $accumulated $candidate")
        case Step.Optimal(result, route) =>
          delayMillis = 500
          map.show(optimal = route)
          map.walk(route.head, route.head, 0)
          val stops = if result.shadeIndices.isEmpty then "-" else if result.shadeIndices.size <= 12 then
            result.shadeIndices.mkString(" → ")
          else s"${result.shadeIndices.take(12).mkString(" → ")} … (${result.shadeIndices.size} paradas)"
          costs.setTooltip(if result.shadeIndices.size > 12 then
            new Tooltip(result.shadeIndices.grouped(12).map(_.mkString(" → ")).mkString("\n"))
          else null)
          status.setText("Ruta óptima")
          costs.setText(s"Sombras · $stops   |   Costo total · ${result.cost}")
        case Step.Walk(from, to, frame, shadeStop) =>
          map.walk(from, to, frame.toDouble / FramesPerLeg)
          delayMillis = if shadeStop then 360 else 35
          if shadeStop then status.setText(s"Pausa a la sombra · ${name(to)}")
          else if frame == FramesPerLeg && to == campus.shade.size + 1 then
            status.setText("Llegada al aula")
          else status.setText(s"Recorrido · ${name(from)} → ${name(to)}")
