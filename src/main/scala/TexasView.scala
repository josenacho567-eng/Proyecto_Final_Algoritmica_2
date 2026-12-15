import javafx.concurrent.Task
import javafx.css.PseudoClass
import javafx.geometry.Insets
import javafx.scene.control.{Button, Label, ScrollPane, TextArea, Tooltip}
import javafx.scene.layout.{FlowPane, HBox, Priority, Region, VBox as FxVBox}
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
    "Casa: dormitorio · Edificio: aula · Árbol: sombra\nDiscontinua: evaluación · Amarillo: ruta"
  private val GraphLegend =
    "Naranja: evaluación · Azul: predecesor\nVerde: ruta · Relleno: fijado · Debajo: costo"
  private val DirectRoute = "Ruta directa, sin paradas a la sombra"

  private enum Step:
    case Ready
    case Search(event: Event)
    case Optimal(result: Result, route: Vector[Int])
    case Walk(from: Int, to: Int, frame: Int, shadeStop: Boolean)
    case Backtrack(from: Int, to: Int)
    case ForwardRoute

  def create(): VBox =
    val scroll = new ScrollPane(new CampusPane)
    scroll.getStyleClass.add("texas-scroll")
    scroll.getStylesheets.add(getClass.getResource("/texas-summers/campus.css").toExternalForm)
    scroll.setFitToWidth(true)
    scroll.setFitToHeight(true)
    scroll.setHbarPolicy(ScrollPane.ScrollBarPolicy.NEVER)
    val root = new FxVBox(scroll)
    FxVBox.setVgrow(scroll, Priority.ALWAYS)
    new VBox(root)

  private final class CampusPane extends FxVBox(7):
    private val input = new TextArea(Sample)
    private val map = new TexasCampusMap
    private val graph = new TexasGraphView
    private val legend = new Label
    private val viewport = new FxVBox(map)
    private val viewTitle = new Label("Campus")
    private val graphStyle = PseudoClass.getPseudoClass("graph")
    private val mapPanel = new FxVBox(4)
    private val status = new Label
    private val costs = new Label
    private val validation = new Label
    private val partialNotice = new Label
    private val routeStops = new Label
    private val routeCost = new Label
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

    private val speed = new PlaybackSpeed
    private val player = new Player[Step](speed.scheduler(() => delayMillis.toDouble), showStep)
    private val viewSwitch = button("Ver grafo de Dijkstra")(switchView())
    private val controls = new PlayerControls(speed, () => player.play(), () => player.pause(),
      () => player.next(), () => restartPlayback())

    setPadding(new Insets(12))
    getStyleClass.addAll("app-pane", "texas-campus")
    input.setPrefColumnCount(15)
    input.setPrefRowCount(6)
    input.setMinHeight(42)
    input.setTooltip(new Tooltip("Cantidad de sombras, pares x y de las sombras, dormitorio y aula."))
    val hint = new Label("Cantidad · sombras\nDormitorio · aula")
    hint.getStyleClass.add("app-muted")
    hint.setMinHeight(Region.USE_PREF_SIZE)
    val run = button("Ejecutar")(runInput())
    run.getStyleClass.add("app-primary")
    run.setMaxWidth(Double.MaxValue)
    validation.getStyleClass.add("app-error")
    validation.setWrapText(true)
    validation.setMinHeight(Region.USE_PREF_SIZE)
    validation.setMaxWidth(Double.MaxValue)
    hideWhenEmpty(validation)
    val content = new HBox(4)
    val editor = new FxVBox(5)
    editor.getStyleClass.addAll("app-card", "texas-editor")
    editor.setMinWidth(126)
    editor.setPrefWidth(184)
    editor.setMaxWidth(Region.USE_PREF_SIZE)
    editor.setMaxHeight(Region.USE_PREF_SIZE)
    val inputDivider = new ResizeHandle(false, "Arrastra para ajustar la altura del campo de coordenadas")(
      () => input.getHeight, height =>
        val available = input.getHeight + (content.getHeight - editor.getHeight).max(0)
        input.setPrefHeight(height.min(available).max(input.getMinHeight))
    )
    editor.getChildren.addAll(heading("Coordenadas (x y)"), input, inputDivider, hint, run, validation)
    viewTitle.getStyleClass.addAll("app-section-title", "texas-view-title")
    viewSwitch.getStyleClass.add("texas-view-switch")
    val viewHeader = new FlowPane(9, 4, viewTitle, viewSwitch)
    viewHeader.setMinHeight(Region.USE_PREF_SIZE)
    legend.setText(CampusLegend)
    legend.getStyleClass.add("app-muted")
    legend.setWrapText(true)
    legend.setMinHeight(Region.USE_PREF_SIZE)
    mapPanel.getStyleClass.addAll("app-card", "texas-map-panel")
    mapPanel.getChildren.addAll(viewHeader, viewport, legend)
    val mapArea = new ResizableViewport(mapPanel, 164, 160)
    val editorDivider = new ResizeHandle(true, "Arrastra para ajustar el ancho del editor de coordenadas")(
      () => editor.getWidth, width =>
        val available = content.getWidth - mapArea.getMinWidth - 16
        editor.setPrefWidth(width.min(available).max(editor.getMinWidth))
    )
    HBox.setHgrow(mapArea, Priority.ALWAYS)
    FxVBox.setVgrow(viewport, Priority.ALWAYS)
    FxVBox.setVgrow(map, Priority.ALWAYS)
    FxVBox.setVgrow(graph, Priority.ALWAYS)
    content.getChildren.addAll(editor, editorDivider, mapArea)
    FxVBox.setVgrow(content, Priority.ALWAYS)

    status.setWrapText(true)
    costs.setWrapText(true)
    partialNotice.setWrapText(true)
    partialNotice.getStyleClass.add("texas-notice")
    costs.getStyleClass.add("app-muted")
    routeCost.getStyleClass.add("app-muted")
    Seq(costs, routeCost, partialNotice).foreach(hideWhenEmpty)
    val stepCard = resultCard("Paso actual", status, costs)
    val routeCard = resultCard("Ruta final", routeStops, routeCost)
    routeCard.getStyleClass.add("texas-route")
    val results = new HBox(6, stepCard, routeCard)
    val footer = new FxVBox(4, controls, results, partialNotice)
    getChildren.addAll(content, footer)
    widthProperty.addListener((_, _, width) =>
      val compact = width.doubleValue() < 540
      input.setPrefRowCount(if compact then 4 else 6)
    )
    runInput()

    private def heading(title: String): Label =
      val label = new Label(title)
      label.getStyleClass.add("app-section-title")
      label

    private def resultCard(title: String, primary: Label, detail: Label): FxVBox =
      val card = new FxVBox(2, heading(title), primary, detail)
      card.getStyleClass.addAll("app-card", "app-result")
      card.setMinWidth(0)
      card.setPrefWidth(0)
      HBox.setHgrow(card, Priority.ALWAYS)
      card

    private def hideWhenEmpty(label: Label): Unit =
      label.visibleProperty.bind(label.textProperty.isNotEmpty)
      label.managedProperty.bind(label.visibleProperty)

    private def button(title: String)(action: => Unit): Button =
      val control = new Button(title)
      control.setOnAction(_ => action)
      control

    private def runInput(): Unit =
      player.load(Vector.empty)
      searchSteps = Vector.empty
      walkSteps = Vector.empty
      graphSteps = Vector.empty
      controls.setActionsDisabled(true)
      pending.foreach(_.cancel())
      pending = None
      map.show()
      graph.reset(campus)
      costs.setText("")
      costs.setTooltip(null)
      validation.setText("")
      partialNotice.setText("")
      clearResult()
      Try(TexasSummers.parse(input.getText.linesIterator)) match
        case Failure(error: IllegalArgumentException) if !error.isInstanceOf[NumberFormatException] =>
          showValidation(error.getMessage.stripPrefix("requirement failed: "))
        case Failure(_) =>
          showValidation("Ingresa la cantidad de sombras y un par de enteros por punto.")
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
                partialNotice.setText(s"Reproducción parcial · ${trace.events.size} eventos · ruta completa")
              controls.setActionsDisabled(false)
              restartPlayback()
          job.setOnFailed: _ =>
            if pending.contains(job) then
              pending = None
              showValidation("No se pudo calcular la ruta.")
          val worker = new Thread(job, "texas-summers")
          worker.setDaemon(true)
          worker.start()

    private def showValidation(message: String): Unit =
      map.showInvalid()
      validation.setText(message)
      status.setText("Sin ejecución")

    private def clearResult(): Unit =
      routeStops.setText("Pendiente")
      routeStops.setTooltip(null)
      routeCost.setText("")
      routeCost.setTooltip(null)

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
      viewport.getChildren.set(0, if graphVisible then graph else map)
      mapPanel.pseudoClassStateChanged(graphStyle, graphVisible)
      viewTitle.setText(if graphVisible then "Grafo de Dijkstra" else "Campus")
      viewSwitch.setText(if graphVisible then "Volver al campus" else "Ver grafo de Dijkstra")
      legend.setText(if graphVisible then GraphLegend else CampusLegend)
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
          clearResult()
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
          routeStops.setText(s"Sombras · $stops")
          routeStops.setTooltip(new Tooltip(if result.shadeIndices.isEmpty then "Sin paradas a la sombra"
            else result.shadeIndices.grouped(12).map(_.mkString(" → ")).mkString("\n")))
          val total = s"Costo total · ${result.cost}"
          routeCost.setText(total)
          routeCost.setTooltip(new Tooltip(total))
          costs.setText("")
          status.setText(if graphVisible then "Reconstrucción lista · Desde el aula" else campusRouteTitle)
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
