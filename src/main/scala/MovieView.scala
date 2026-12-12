import javafx.animation.{PauseTransition, TranslateTransition}
import javafx.util.Duration
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.Group
import scalafx.scene.control.{Button, Label, ScrollPane, TextArea, TextField}
import scalafx.scene.layout.{FlowPane, HBox, Pane, Priority, VBox}
import scalafx.scene.paint.Color
import scalafx.scene.shape.{Circle, Line, Rectangle}

object MovieView:
  private val MaxFullRenderSlots = 64
  private val ThemeResourcePath = "/movie-collection/theme.css"

  def create(): VBox =
    val replayState = new MovieReplayState
    var activeTransition: Option[TranslateTransition] = None

    val moviesField = new TextField:
      text = "3"
      prefColumnCount = 5
      promptText = "m"

    val requestsField = new TextField:
      text = "3 1 1"
      prefColumnCount = 22
      promptText = "Ej: 3 1 1"
    HBox.setHgrow(requestsField, Priority.Always)

    val loadButton = new Button("Cargar y resolver")
    val errorLabel = new Label(""):
      style = "-fx-text-fill: #dc2626; -fx-font-weight: bold;"
      visible = false
      managed = false

    val statusLabel = new Label("Ingresa la cantidad de películas y las solicitudes."):
      style = "-fx-font-weight: bold;"
      wrapText = true

    val countBadge = new Label("Conteo actual: —"):
      styleClass.add("count-badge")

    val partialInfoLabel = new Label(""):
      style = "-fx-text-fill: #475569; -fx-font-size: 11px;"
      wrapText = true

    val stackColumn = new VBox(4):
      padding = Insets(6)
      alignment = Pos.TopCenter

    // Stylized person lifting a DVD box next to the stack
    val personHead = new Circle:
      centerX = 24
      centerY = 14
      radius = 9
      fill = Color.web("#f59e0b")
      stroke = Color.web("#92400e")
      strokeWidth = 1.5

    val personBody = new Line:
      startX = 24; startY = 23
      endX = 24; endY = 50
      stroke = Color.web("#1e293b")
      strokeWidth = 3

    val personLeftArm = new Line:
      startX = 24; startY = 30
      endX = 4; endY = 24
      stroke = Color.web("#1e293b")
      strokeWidth = 2.5

    val personRightArm = new Line:
      startX = 24; startY = 30
      endX = 40; endY = 38
      stroke = Color.web("#1e293b")
      strokeWidth = 2.5

    val personLeftLeg = new Line:
      startX = 24; startY = 50
      endX = 14; endY = 68
      stroke = Color.web("#334155")
      strokeWidth = 2.5

    val personRightLeg = new Line:
      startX = 24; startY = 50
      endX = 34; endY = 68
      stroke = Color.web("#334155")
      strokeWidth = 2.5

    val collectorFigure = new Group(
      personHead,
      personBody,
      personLeftArm,
      personRightArm,
      personLeftLeg,
      personRightLeg
    )

    val liftedBoxLabel = new Label("DVD"):
      styleClass.add("dvd-box-lifted")
      visible = false

    val actorLane = new VBox(8, collectorFigure, liftedBoxLabel):
      alignment = Pos.TopCenter
      padding = Insets(8)
      minWidth = 110

    val stageBox = new HBox(16, stackColumn, actorLane):
      styleClass.add("movie-stage")
      padding = Insets(8)
      alignment = Pos.TopLeft

    val fenwickPane = new FlowPane:
      hgap = 6
      vgap = 6
      padding = Insets(6)

    val replayedCountsLabel = new Label("Conteos reproducidos: —"):
      wrapText = true

    val allCountsArea = new TextArea:
      editable = false
      wrapText = true
      prefRowCount = 2

    def stopActiveAnimation(): Unit =
      activeTransition.foreach(_.stop())
      activeTransition = None

    def animateActor(fromX: Double, toX: Double, fromY: Double, toY: Double): Unit =
      stopActiveAnimation()
      actorLane.translateX = fromX
      actorLane.translateY = fromY
      val tt = new TranslateTransition(Duration.millis(340), actorLane)
      tt.setToX(toX)
      tt.setToY(toY)
      tt.play()
      activeTransition = Some(tt)

    def slotIndicesToShow(state: MovieReplayState): Vector[Int] =
      if state.totalSlots <= MaxFullRenderSlots then (1 to state.totalSlots).toVector
      else
        val topWindowStart = math.max(1, state.nextTop - 4)
        val topWindowEnd = math.min(state.totalSlots, state.nextTop + 12)
        val focus = Set.newBuilder[Int]
        (1 to math.min(8, state.totalSlots)).foreach(focus += _)
        (topWindowStart to topWindowEnd).foreach(focus += _)
        state.highlightedOldPos.foreach(focus += _)
        state.highlightedNewPos.foreach(focus += _)
        state.activeMovie.foreach { m =>
          if m >= 1 && m < state.moviePos.length then focus += state.moviePos(m)
        }
        focus.result().toVector.sorted

    def fenwickIndicesToShow(state: MovieReplayState): Vector[Int] =
      if state.totalSlots <= MaxFullRenderSlots then (1 to state.totalSlots).toVector
      else
        val focus = Set.newBuilder[Int]
        (1 to math.min(20, state.totalSlots)).foreach(focus += _)
        state.highlightedQueryIndices.foreach(focus += _)
        state.highlightedUpdateIndices.foreach(focus += _)
        focus.result().toVector.sorted

    def renderState(event: MovieTraceEvent): Unit =
      statusLabel.text = replayState.statusText
      countBadge.text = replayState.lastCount match
        case Some(c) => s"Encima: $c"
        case None    => "Encima: —"

      replayedCountsLabel.text =
        if replayState.emittedCounts.isEmpty then "Conteos reproducidos: —"
        else s"Conteos reproducidos: ${replayState.emittedCounts.mkString(" ")}"

      val sIndices = slotIndicesToShow(replayState)
      val stackNodes = sIndices.map { slot =>
        val movie = if slot < replayState.slotMovie.length then replayState.slotMovie(slot) else 0
        val text = if movie > 0 then s"[$slot] DVD #$movie" else s"[$slot] (libre)"
        val cssClass =
          if replayState.highlightedNewPos.contains(slot) then "dvd-box-top"
          else if replayState.highlightedOldPos.contains(slot) && movie > 0 then "dvd-box-lifted"
          else if movie > 0 then "dvd-box"
          else "dvd-slot-empty"
        new Label(text):
          minWidth = 140
          alignment = Pos.CenterLeft
          styleClass.add(cssClass)
      }
      stackColumn.children = stackNodes

      event match
        case MovieTraceEvent.Initial(_, _) =>
          liftedBoxLabel.visible = false
          animateActor(0, 0, 0, 0)
        case MovieTraceEvent.QueryStart(_, movie, _, _) =>
          liftedBoxLabel.text = s"Buscando #$movie"
          liftedBoxLabel.visible = true
          animateActor(0, 0, 0, 18)
        case MovieTraceEvent.QueryResult(_, movie, _, moviesAbove) =>
          liftedBoxLabel.text = s"DVD #$movie ($moviesAbove arriba)"
          liftedBoxLabel.visible = true
        case MovieTraceEvent.RemoveFromOldPos(_, movie, _, _) =>
          liftedBoxLabel.text = s"Extrayendo #$movie ↑"
          liftedBoxLabel.visible = true
          animateActor(0, 26, 18, 6)
        case MovieTraceEvent.PlaceAtNewTop(_, movie, _, newPos, _, _) =>
          liftedBoxLabel.text = s"DVD #$movie → cima [$newPos]"
          liftedBoxLabel.visible = true
          animateActor(26, 0, 6, 0)
        case _ => ()

      val fIndices = fenwickIndicesToShow(replayState)
      val fenwickNodes = fIndices.map { idx =>
        val value = if idx < replayState.bitTree.length then replayState.bitTree(idx) else 0
        val cssClass =
          if replayState.highlightedUpdateIndices.contains(idx) then "bit-cell-update"
          else if replayState.highlightedQueryIndices.contains(idx) then "bit-cell-query"
          else "bit-cell"
        new Label(s"BIT[$idx]=$value"):
          styleClass.add(cssClass)
      }
      fenwickPane.children = fenwickNodes

    val scheduler = new Scheduler:
      def schedule(callback: () => Unit): () => Unit =
        val timer = new PauseTransition(Duration.millis(650))
        timer.setOnFinished(_ => callback())
        timer.play()
        () => timer.stop()

    val player = new Player[MovieTraceEvent](
      scheduler,
      event =>
        replayState.applyEvent(event)
        renderState(event)
    )

    def controlButton(title: String)(action: => Unit): Button =
      val btn = new Button(title)
      btn.delegate.setOnAction(_ => action)
      btn

    def loadFromInputs(): Unit =
      stopActiveAnimation()
      val parsed = for
        m <- MovieCollectionSolver.parseMovieCount(moviesField.text.value)
        reqs <- MovieCollectionSolver.parseRequests(requestsField.text.value, m)
      yield (m, reqs)

      parsed match
        case Left(err) =>
          errorLabel.text = err
          errorLabel.visible = true
          errorLabel.managed = true
        case Right((m, reqs)) =>
          errorLabel.visible = false
          errorLabel.managed = false
          val result = MovieCollectionSolver.solveWithTrace(m, reqs)
          allCountsArea.text =
            if result.counts.isEmpty then "(sin solicitudes)"
            else result.counts.mkString(" ")
          partialInfoLabel.text =
            if result.isPartialTrace then
              s"Reproducción parcial: se registraron ${result.tracedRequests} de ${reqs.size} solicitudes (límite para casos grandes). Todos los ${result.counts.size} conteos fueron calculados."
            else if result.totalSlots > MaxFullRenderSlots then
              s"Reproducción completa (${reqs.size} solicitudes). Vista visual acotada a índices activos de ${result.totalSlots} ranuras."
            else
              s"Reproducción completa (${result.tracedRequests}/${reqs.size} solicitudes)."
          player.load(result.events)
          player.restart()

    loadButton.delegate.setOnAction(_ => loadFromInputs())
    moviesField.delegate.setOnAction(_ => loadFromInputs())
    requestsField.delegate.setOnAction(_ => loadFromInputs())

    val inputRow = new HBox(
      8,
      new Label("Películas (m):"),
      moviesField,
      new Label("Solicitudes:"),
      requestsField,
      loadButton
    ):
      alignment = Pos.CenterLeft

    val controlsRow = new HBox(
      8,
      controlButton("Reproducir")(player.play()),
      controlButton("Pausar")(player.pause()),
      controlButton("Siguiente")(player.next()),
      controlButton("Reiniciar")(player.restart()),
      countBadge
    ):
      alignment = Pos.CenterLeft

    val vizBox = new VBox(
      8,
      new Label("Pila de cajas DVD (índice menor = más arriba) y animador:"):
        style = "-fx-font-weight: bold;"
      ,
      stageBox,
      new Label("Fenwick Tree (morado = consulta, rojo = actualización):"):
        style = "-fx-font-weight: bold;"
      ,
      fenwickPane
    )

    val scrollPane = new ScrollPane:
      content = vizBox
      fitToWidth = true
      prefViewportHeight = 165
    VBox.setVgrow(scrollPane, Priority.Always)

    val root = new VBox(
      10,
      inputRow,
      errorLabel,
      controlsRow,
      statusLabel,
      partialInfoLabel,
      scrollPane,
      replayedCountsLabel,
      new Label("Todos los conteos:"),
      allCountsArea
    ):
      padding = Insets(14)

    Option(getClass.getResource(ThemeResourcePath)).foreach { url =>
      root.stylesheets.add(url.toExternalForm)
    }

    loadFromInputs()
    root