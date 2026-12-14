import javafx.animation.PauseTransition
import javafx.concurrent.Task
import javafx.geometry.Insets
import javafx.scene.control.{Button, Label, TextArea, Tooltip}
import javafx.scene.layout.{FlowPane, HBox, Priority, Region, VBox as FxVBox}
import javafx.util.Duration
import scala.util.{Failure, Success, Try}
import scalafx.scene.layout.VBox

import TexasSummers.{Campus, Event, Result, Trace}

object TexasView:
  private val EventLimit = 240
  private val FramesPerLeg = 10
  private val WalkTickMillis = 35
  private val ShadeWaitTicks = 9
  private val Sample = "3\n1 1\n2 -2\n5 -1\n0 0\n9 0"
  private val CampusLegend =
    "Casa: dormitorio · Edificio: aula · Árboles numerados: sombra\nLínea discontinua: evaluación · Sendero amarillo: ruta óptima"
  private val DirectRoute = "Ruta directa, sin paradas a la sombra"

  private enum Step:
    case Ready
    case Search(event: Event)
    case Optimal(result: Result, route: Vector[Int])
    case Walk(from: Int, to: Int, frame: Int, shadeStop: Boolean)
    case Backtrack(from: Int, to: Int)
    case ForwardRoute

  def create(): VBox = new VBox(new CampusPane)

  private final class CampusPane extends FxVBox(7):
    private val input = new TextArea(Sample)
    private val map = new TexasCampusMap
    private val graph = new TexasGraphView
    private val legend = new Label
    private val mapPanel = new FxVBox(4, map, legend)
    private val status = new Label
    private val costs = new Label
    private val summary = new Label
    private var campus = TexasSummers.parse(Sample.linesIterator)
    private var pending: Option[Task[Trace]] = None
    private var delayMillis = 340
    private var graphVisible = false
    private var searchSteps = Vector.empty[Step]
    private var walkSteps = Vector.empty[Step.Walk]
    private var graphSteps = Vector.empty[Step]
    private var searchPosition = 0
    private var walkPosition = 0
    private var graphPosition = 0

    private val scheduler = new Scheduler:
      def schedule(callback: () => Unit): () => Unit =
        val timer = new PauseTransition(Duration.millis(delayMillis))
        timer.setOnFinished(_ => callback())
        timer.play()
        () => timer.stop()

    private val player = new Player[Step](scheduler, showStep)
    private val viewSwitch = button("Ver grafo de Dijkstra")(switchView())
    private val playbackButtons = Seq(button("Reproducir")(player.play()),
      button("Pausar")(player.pause()), button("Siguiente")(player.next()),
      button("Reiniciar")(restartPlayback()))
    private val controls = new FlowPane(6, 5)
    controls.getChildren.addAll((playbackButtons :+ viewSwitch)*)
    controls.setMinHeight(Region.USE_PREF_SIZE)

    setPadding(new Insets(9, 12, 9, 12))
    getStyleClass.add("texas-campus")
    getStylesheets.add(getClass.getResource("/texas-summers/campus.css").toExternalForm)
    input.setPrefColumnCount(15)
    input.setPrefRowCount(7)
    input.setMinHeight(44)
    input.setTooltip(new Tooltip("Cantidad de sombras, pares x y de las sombras, dormitorio y aula."))
    val hint = new Label("Cantidad · sombras\nDormitorio · aula")
    val editor = new FxVBox(5, new Label("Coordenadas (x y)"), input, hint, button("Ejecutar")(runInput()))
    editor.setMinWidth(125)
    editor.setPrefWidth(195)
    editor.setMaxHeight(Region.USE_PREF_SIZE)
    legend.setText(CampusLegend)
    legend.setWrapText(true)
    legend.setMinHeight(Region.USE_PREF_SIZE)
    HBox.setHgrow(mapPanel, Priority.ALWAYS)
    FxVBox.setVgrow(map, Priority.ALWAYS)
    FxVBox.setVgrow(graph, Priority.ALWAYS)
    val content = new HBox(12, editor, mapPanel)
    FxVBox.setVgrow(content, Priority.ALWAYS)
    status.setWrapText(true)
    costs.setWrapText(true)
    summary.setWrapText(true)
    summary.getStyleClass.add("texas-summary")
    getChildren.addAll(content, controls, status, costs, summary)
    runInput()

    private def button(title: String)(action: => Unit): Button =
      val control = new Button(title)
      control.setOnAction(_ => action)
      control

    private def runInput(): Unit =
      player.load(Vector.empty)
      searchSteps = Vector.empty
      walkSteps = Vector.empty
      graphSteps = Vector.empty
      playbackButtons.foreach(_.setDisable(true))
      pending.foreach(_.cancel())
      pending = None
      map.show()
      graph.reset(campus)
      costs.setText("")
      costs.setTooltip(null)
      summary.setText("")
      Try(TexasSummers.parse(input.getText.linesIterator)) match
        case Failure(error: IllegalArgumentException) if !error.isInstanceOf[NumberFormatException] =>
          map.showInvalid()
          status.setText(error.getMessage.stripPrefix("requirement failed: "))
        case Failure(_) =>
          map.showInvalid()
          status.setText("Ingresa la cantidad de sombras y un par de enteros por punto.")
        case Success(value) =>
          campus = value
          map.load(value)
          graph.reset(value)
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
              walkSteps = route.iterator.zip(route.iterator.drop(1)).flatMap { (from, to) =>
                val stopsAtShade = to < value.shade.size
                val ticks = FramesPerLeg + (if stopsAtShade then ShadeWaitTicks else 0)
                (1 to ticks).iterator.map[Step.Walk]: tick =>
                  Step.Walk(from, to, tick.min(FramesPerLeg), stopsAtShade && tick >= FramesPerLeg)
              }.toVector
              val reverse = route.reverseIterator
              graphSteps = reverse.zip(route.reverseIterator.drop(1))
                .map { case (from, to) => Step.Backtrack(from, to) }.toVector :+ Step.ForwardRoute
              searchSteps = Vector(Step.Ready) ++ trace.events.map(Step.Search.apply) :+
                Step.Optimal(result, route)
              if trace.partial then
                summary.setText(s"Reproducción parcial · ${trace.events.size} eventos · ruta completa")
              playbackButtons.foreach(_.setDisable(false))
              restartPlayback()
          job.setOnFailed: _ =>
            if pending.contains(job) then
              pending = None
              status.setText("No se pudo calcular la ruta.")
          val worker = new Thread(job, "texas-summers")
          worker.setDaemon(true)
          worker.start()

    private def loadRemaining(): Unit =
      val tail = if graphVisible then graphSteps.iterator.drop(graphPosition)
        else walkSteps.iterator.drop(walkPosition)
      player.load(searchSteps.iterator.drop(searchPosition) ++ tail)

    private def restartPlayback(): Unit =
      searchPosition = 0
      walkPosition = 0
      graphPosition = 0
      loadRemaining()
      player.restart()

    private def switchView(): Unit =
      player.pause()
      graphVisible = !graphVisible
      mapPanel.getChildren.set(0, if graphVisible then graph else map)
      viewSwitch.setText(if graphVisible then "Volver al campus" else "Ver grafo de Dijkstra")
      legend.setText(if graphVisible then
        "Naranja discontinuo: evaluación · Azul: predecesor\nVerde: ruta · Círculo relleno: fijado · Número inferior: costo"
      else CampusLegend)
      loadRemaining()
      if searchSteps.nonEmpty && searchPosition == searchSteps.size then
        if graphVisible then
          if graphPosition == 0 then status.setText("Reconstrucción lista · Desde el aula")
          else describeGraph(graphSteps(graphPosition - 1))
        else if walkPosition == 0 then status.setText(campusRouteTitle)
        else describeWalk(walkSteps(walkPosition - 1))

    private def name(index: Int): String =
      if index < campus.shade.size then s"Sombra $index"
      else if index == campus.shade.size then "Dormitorio"
      else "Aula"

    private def showStep(step: Step): Unit =
      step match
        case Step.Ready =>
          searchPosition += 1
          delayMillis = 340
          map.show()
          graph.reset(campus)
          status.setText("Dijkstra listo")
          costs.setText("")
          costs.setTooltip(null)
        case Step.Search(event @ Event.Settled(node, cost)) =>
          searchPosition += 1
          graph.record(event)
          map.show(node)
          status.setText(s"Nodo fijado · ${name(node)}")
          costs.setText(s"Costo acumulado · $cost")
        case Step.Search(event @ Event.Evaluated(from, to, previous, segment, candidate, improved)) =>
          searchPosition += 1
          graph.record(event)
          map.show(from, Some((from, to, improved)))
          val action = if improved then "Mejora" else "Evaluación"
          val accumulated = if improved then "Nuevo acumulado" else "Acumulado candidato"
          status.setText(s"$action · ${name(from)} → ${name(to)}")
          costs.setText(s"Anterior ${previous.fold("∞")(_.toString)} · Tramo $segment · $accumulated $candidate")
        case Step.Optimal(result, route) =>
          searchPosition += 1
          delayMillis = 500
          map.show(optimal = route)
          map.walk(route.head, route.head, 0, tick = 0)
          graph.reconstruct(route, result.cost)
          val stops = if result.shadeIndices.isEmpty then "-" else if result.shadeIndices.size <= 12 then
            result.shadeIndices.mkString(" → ")
          else s"${result.shadeIndices.take(12).mkString(" → ")} … (${result.shadeIndices.size} paradas)"
          costs.setTooltip(if result.shadeIndices.size > 12 then
            new Tooltip(result.shadeIndices.grouped(12).map(_.mkString(" → ")).mkString("\n"))
          else null)
          status.setText(if graphVisible then "Reconstrucción lista · Desde el aula" else campusRouteTitle)
          costs.setText(s"Sombras · $stops   |   Costo total · ${result.cost}")
        case walk @ Step.Walk(from, to, frame, _) =>
          walkPosition += 1
          map.walk(from, to, frame.toDouble / FramesPerLeg, tick = walkPosition)
          describeWalk(walk)
        case step =>
          graphPosition += 1
          graph.showRoute(graphPosition, complete = step == Step.ForwardRoute)
          describeGraph(step)

    private def describeWalk(walk: Step.Walk): Unit =
      delayMillis = WalkTickMillis
      if walk.shadeStop then status.setText(s"Pausa a la sombra · ${name(walk.to)}")
      else if walk.frame == FramesPerLeg && walk.to == campus.shade.size + 1 then
        status.setText(if walkSteps.size == FramesPerLeg then s"$DirectRoute · Llegada al aula" else "Llegada al aula")
      else if walkSteps.size == FramesPerLeg then status.setText(DirectRoute)
      else status.setText(s"Recorrido · ${name(walk.from)} → ${name(walk.to)}")

    private def campusRouteTitle: String =
      if walkSteps.size == FramesPerLeg then DirectRoute else "Ruta óptima"

    private def describeGraph(step: Step): Unit =
      delayMillis = 500
      step match
        case Step.Backtrack(from, to) =>
          status.setText(s"Reconstrucción · ${name(from)} → ${name(to)}  ($graphPosition/${graphSteps.size - 1})")
        case Step.ForwardRoute =>
          status.setText("Ruta óptima · Dormitorio → Aula")
        case _ => ()
