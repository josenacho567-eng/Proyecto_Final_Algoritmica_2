import javafx.animation.PauseTransition
import javafx.util.Duration
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.control.{Button, Label, ScrollPane, TextArea, TextField}
import scalafx.scene.layout.{FlowPane, HBox, Priority, VBox}

object MovieView:
  private val MaxFullRenderSlots = 64

  def create(): VBox =
    val replayState = new MovieReplayState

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

    val partialInfoLabel = new Label(""):
      style = "-fx-text-fill: #475569; -fx-font-size: 11px;"
      wrapText = true

    val stackPane = new FlowPane:
      hgap = 6
      vgap = 6
      padding = Insets(6)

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
      minHeight = 44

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

    def makeCell(title: String, styleCss: String): Label = new Label(title):
      padding = Insets(4, 7, 4, 7)
      style = s"$styleCss -fx-border-radius: 4; -fx-background-radius: 4; -fx-font-family: monospace; -fx-font-size: 11px;"

    def renderState(): Unit =
      statusLabel.text = replayState.statusText
      replayedCountsLabel.text =
        if replayState.emittedCounts.isEmpty then "Conteos reproducidos: —"
        else s"Conteos reproducidos: ${replayState.emittedCounts.mkString(" ")}"

      val sIndices = slotIndicesToShow(replayState)
      val stackNodes = sIndices.map { slot =>
        val movie = if slot < replayState.slotMovie.length then replayState.slotMovie(slot) else 0
        val label = if movie > 0 then s"[$slot] P$movie" else s"[$slot] ·"
        val css =
          if replayState.highlightedNewPos.contains(slot) then
            "-fx-background-color: #bbf7d0; -fx-border-color: #16a34a;"
          else if replayState.highlightedOldPos.contains(slot) then
            "-fx-background-color: #fde68a; -fx-border-color: #d97706;"
          else if movie > 0 then
            "-fx-background-color: #e0f2fe; -fx-border-color: #0284c7;"
          else
            "-fx-background-color: #f3f4f6; -fx-border-color: #d1d5db;"
        makeCell(label, css)
      }
      stackPane.children = stackNodes

      val fIndices = fenwickIndicesToShow(replayState)
      val fenwickNodes = fIndices.map { idx =>
        val value = if idx < replayState.bitTree.length then replayState.bitTree(idx) else 0
        val css =
          if replayState.highlightedUpdateIndices.contains(idx) then
            "-fx-background-color: #fecaca; -fx-border-color: #dc2626;"
          else if replayState.highlightedQueryIndices.contains(idx) then
            "-fx-background-color: #ddd6fe; -fx-border-color: #7c3aed;"
          else
            "-fx-background-color: #ffffff; -fx-border-color: #cbd5e1;"
        makeCell(s"BIT[$idx]=$value", css)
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
        renderState()
    )

    def controlButton(title: String)(action: => Unit): Button =
      val btn = new Button(title)
      btn.delegate.setOnAction(_ => action)
      btn

    def loadFromInputs(): Unit =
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
            else if result.counts.size <= 200 then result.counts.mkString(" ")
            else result.counts.grouped(25).map(_.mkString(" ")).mkString("\n")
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
      controlButton("Reiniciar")(player.restart())
    ):
      alignment = Pos.CenterLeft

    val vizBox = new VBox(
      8,
      new Label("Pila de películas (índice menor = más arriba):"):
        style = "-fx-font-weight: bold;"
      ,
      stackPane,
      new Label("Fenwick Tree (morado = consulta, rojo = actualización):"):
        style = "-fx-font-weight: bold;"
      ,
      fenwickPane
    )

    val scrollPane = new ScrollPane:
      content = vizBox
      fitToWidth = true
      prefViewportHeight = 150
      minHeight = 90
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

    loadFromInputs()
    root