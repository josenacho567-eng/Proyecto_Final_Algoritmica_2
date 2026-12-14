import javafx.animation.{Animation, KeyFrame, KeyValue, PauseTransition, ScaleTransition, Timeline}
import javafx.util.Duration
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.Scene
import scalafx.scene.control.{Button, Label, ScrollPane, TextArea, TextField, ToggleButton}
import scalafx.scene.image.ImageView
import scalafx.scene.layout.{HBox, Priority, StackPane, VBox}
import scalafx.stage.Stage

object MovieView:
  private val ThemeResourcePath = "/movie-collection/theme.css"

  def create(): VBox =
    val replayState = new MovieReplayState
    var activeBoxAnimation: Option[Animation] = None
    var activeActorAnimation: Option[Animation] = None
    var activeBadgeAnimation: Option[Animation] = None
    var activeScrollTimeline: Option[Timeline] = None
    var lastEventDurationMs: Double = MovieTiming.InitialMs
    var lastEventOpt: Option[MovieTraceEvent] = None

    val moviesField = new TextField:
      text = "3"
      prefColumnCount = 5
      promptText = "m"

    val requestsField = new TextField:
      text = "3 1 1"
      prefColumnCount = 22
      promptText = "Ej: 3 1 1"
    HBox.setHgrow(requestsField, Priority.Always)

    val loadButton = new Button("Cargar y resolver"):
      styleClass.add("app-primary")
    val errorLabel = new Label(""):
      style = "-fx-text-fill: #dc2626; -fx-font-weight: bold;"
      visible = false
      managed = false

    val statusLabel = new Label("Ingresa la cantidad de películas y las solicitudes."):
      style = "-fx-font-weight: bold;"
      wrapText = true

    val countBadge = new Label("Encima: —"):
      styleClass.add("count-badge")

    val partialInfoLabel = new Label(""):
      style = "-fx-text-fill: #475569; -fx-font-size: 11px;"
      wrapText = true

    val movieStage = new MovieStage
    val movieActor = new MovieActor
    val fenwickView = new MovieFenwickView

    val fenwickToggle = new ToggleButton("Ver Fenwick Tree")
    val fenwickScene = new Scene(fenwickView.root, 900, 520)
    Option(getClass.getResource(ThemeResourcePath)).foreach { url =>
      fenwickScene.stylesheets.add(url.toExternalForm)
    }
    val fenwickStage = new Stage:
      title = "Fenwick Tree — Movie Collection"
      resizable = true
      scene = fenwickScene
    fenwickStage.delegate.setOnCloseRequest(_ => fenwickToggle.selected = false)
    fenwickStage.delegate.setOnHidden(_ => fenwickToggle.selected = false)

    fenwickToggle.selected.onChange { (_, _, isSelected) =>
      if isSelected then
        lastEventOpt.foreach(e => fenwickView.update(e, replayState))
        if !fenwickStage.isShowing then fenwickStage.show()
        fenwickStage.toFront()
      else
        if fenwickStage.isShowing then fenwickStage.hide()
    }

    val backgroundImageOpt = MovieResources.image(MovieResources.Background)
    val hasBackground = backgroundImageOpt.isDefined

    val stageBox = new HBox(12, movieStage.pane, movieActor.lanePane):
      padding = Insets(8)
      alignment = Pos.TopLeft
      if hasBackground then
        style = "-fx-background-color: transparent; -fx-border-color: transparent;"
      else
        styleClass.add("movie-stage")

    val headerStyle =
      if hasBackground then
        "-fx-font-weight: bold; -fx-text-fill: #f8fafc; -fx-background-color: rgba(15, 23, 42, 0.72); -fx-background-radius: 4; -fx-padding: 3 8 3 8;"
      else
        "-fx-font-weight: bold;"

    val vizBox = new VBox(
      8,
      new Label("Pila de cajas DVD (índice menor = más arriba) y animador:"):
        style = headerStyle
      ,
      stageBox
    ):
      padding = Insets(8)
      if hasBackground then
        style = "-fx-background-color: transparent;"

    val scrollPane = new ScrollPane:
      content = vizBox
      fitToWidth = true
      if hasBackground then
        style = "-fx-background-color: transparent; -fx-background: transparent;"

    val sceneLayer = new StackPane:
      minHeight = 160
      alignment = Pos.Center
    VBox.setVgrow(sceneLayer, Priority.Always)

    backgroundImageOpt match
      case Some(bgImg) =>
        sceneLayer.style =
          "-fx-background-color: #1e1b4b; -fx-border-color: #334155; -fx-border-radius: 8; -fx-background-radius: 8;"
        val bgView = new ImageView(bgImg):
          preserveRatio = true
          smooth = false
          mouseTransparent = true
          fitWidth <== sceneLayer.width
          fitHeight <== sceneLayer.height
        sceneLayer.children = Seq(bgView, scrollPane)
      case None =>
        sceneLayer.children = Seq(scrollPane)

    val replayedCountsLabel = new Label("Conteos reproducidos: —"):
      wrapText = true

    val allCountsArea = new TextArea:
      editable = false
      wrapText = true
      prefRowCount = 2

    def finalActorState(state: MovieReplayState): (Int, ActorPose) =
      state.highlightedNewPos match
        case Some(newPos) => (newPos, ActorPose.Idle)
        case None =>
          state.highlightedOldPos match
            case Some(oldPos) if oldPos >= 1 && oldPos < state.slotMovie.length && state.slotMovie(oldPos) == 0 =>
              (oldPos, ActorPose.Lift)
            case Some(oldPos) =>
              (oldPos, ActorPose.Reach)
            case None =>
              (math.max(1, state.nextTop), ActorPose.Idle)

    def stopActiveAnimation(): Unit =
      activeBoxAnimation.foreach(_.stop())
      activeBoxAnimation = None
      activeActorAnimation.foreach(_.stop())
      activeActorAnimation = None
      activeBadgeAnimation.foreach(_.stop())
      activeBadgeAnimation = None
      activeScrollTimeline.foreach(_.stop())
      activeScrollTimeline = None
      movieActor.stopAnimations()
      movieActor.clearBubbleImmediate()
      countBadge.scaleX = 1.0
      countBadge.scaleY = 1.0
      if replayState.totalSlots > 0 then
        movieStage.sync(replayState)
        movieActor.syncLaneHeight(movieStage.contentHeight)
        val (slot, pose) = finalActorState(replayState)
        movieActor.snapToSlot(slot, movieStage.slotDisplayY, pose)

    def smoothScrollToActiveSlot(): Unit =
      movieStage.activeSlotY(replayState).foreach { slotY =>
        val contentHeight = vizBox.getBoundsInLocal.getHeight
        val viewportHeight = scrollPane.getViewportBounds.getHeight
        val scrollable = contentHeight - viewportHeight
        if scrollable > 1.0 then
          val stageTopInViz = stageBox.getBoundsInParent.getMinY
          val targetCenterY = stageTopInViz + slotY + MovieStage.SlotHeight / 2.0
          val targetTop = math.max(0.0, math.min(scrollable, targetCenterY - viewportHeight / 2.0))
          val targetV = targetTop / scrollable
          activeScrollTimeline.foreach(_.stop())
          val tl = new Timeline(
            new KeyFrame(
              Duration.millis(MovieTiming.ScrollDurationMs),
              new KeyValue(scrollPane.delegate.vvalueProperty(), targetV)
            )
          )
          tl.play()
          activeScrollTimeline = Some(tl)
      }

    def renderState(event: MovieTraceEvent): Unit =
      stopActiveAnimation()
      lastEventOpt = Some(event)
      lastEventDurationMs = MovieTiming.durationFor(event)

      statusLabel.text = replayState.statusText
      countBadge.text = replayState.lastCount match
        case Some(c) => s"Encima: $c"
        case None    => "Encima: —"

      replayedCountsLabel.text =
        if replayState.emittedCounts.isEmpty then "Conteos reproducidos: —"
        else s"Conteos reproducidos: ${replayState.emittedCounts.mkString(" ")}"

      movieStage.sync(replayState)
      movieActor.syncLaneHeight(movieStage.contentHeight)

      activeBoxAnimation = movieStage.animate(event, replayState)
      activeBoxAnimation.foreach { anim =>
        anim.setOnFinished(_ => activeBoxAnimation = None)
        anim.play()
      }

      event match
        case MovieTraceEvent.Initial(_, _) =>
          movieActor.snapToSlot(math.max(1, replayState.nextTop), movieStage.slotDisplayY, ActorPose.Idle)
          movieActor.setBubble(None)

        case MovieTraceEvent.QueryStart(_, _, currentPos, _) =>
          movieActor.setBubble(Some("¿Cuántas hay encima?"))
          val walkAnim = movieActor.moveToSlot(
            currentPos,
            MovieTiming.QueryStartMs,
            movieStage.slotDisplayY,
            carrying = false
          )
          walkAnim.setOnFinished(_ =>
            activeActorAnimation = None
            movieActor.setPose(ActorPose.Reach)
          )
          activeActorAnimation = Some(walkAnim)
          walkAnim.play()

        case MovieTraceEvent.QueryVisit(_, _, _, _, runningSum) =>
          val slot = replayState.highlightedOldPos.getOrElse(math.max(1, replayState.nextTop))
          movieActor.snapToSlot(slot, movieStage.slotDisplayY, ActorPose.Reach)
          movieActor.setBubble(Some(s"suma = $runningSum"))

        case MovieTraceEvent.QueryResult(_, _, currentPos, moviesAbove) =>
          movieActor.snapToSlot(currentPos, movieStage.slotDisplayY, ActorPose.Reach)
          movieActor.setBubble(Some(s"$moviesAbove encima"))
          countBadge.scaleX = 1.15
          countBadge.scaleY = 1.15
          val badgePulse = new ScaleTransition(Duration.millis(MovieTiming.QueryResultMs), countBadge.delegate)
          badgePulse.setFromX(1.15)
          badgePulse.setFromY(1.15)
          badgePulse.setToX(1.0)
          badgePulse.setToY(1.0)
          badgePulse.setOnFinished(_ => activeBadgeAnimation = None)
          activeBadgeAnimation = Some(badgePulse)
          badgePulse.play()

        case MovieTraceEvent.RemoveFromOldPos(_, movie, oldPos, _) =>
          movieActor.snapToSlot(oldPos, movieStage.slotDisplayY, ActorPose.Lift)
          movieActor.setBubble(Some(s"Sacando #$movie"))

        case MovieTraceEvent.PlaceAtNewTop(_, movie, _, newPos, _, _) =>
          movieActor.setBubble(Some(s"Colocando #$movie"))
          val walkMs = MovieTiming.PlaceAtNewTopMs * 0.7
          val placeMs = MovieTiming.PlaceAtNewTopMs * 0.3
          val walkAnim = movieActor.moveToSlot(
            newPos,
            walkMs,
            movieStage.slotDisplayY,
            carrying = true
          )
          walkAnim.setOnFinished(_ =>
            movieActor.setPose(ActorPose.Place)
            val placePause = new PauseTransition(Duration.millis(placeMs))
            placePause.setOnFinished(_ =>
              activeActorAnimation = None
              movieActor.setPose(ActorPose.Idle)
              movieActor.setBubble(None)
            )
            activeActorAnimation = Some(placePause)
            placePause.play()
          )
          activeActorAnimation = Some(walkAnim)
          walkAnim.play()

      fenwickView.update(event, replayState)
      smoothScrollToActiveSlot()

    val scheduler = new Scheduler:
      def schedule(callback: () => Unit): () => Unit =
        val delayMs = lastEventDurationMs + MovieTiming.PauseAfterEventMs
        val timer = new PauseTransition(Duration.millis(delayMs))
        timer.setOnFinished(_ => callback())
        timer.play()
        () => timer.stop()

    val player = new Player[MovieTraceEvent](
      scheduler,
      event =>
        replayState.applyEvent(event)
        try renderState(event)
        catch case ex: Throwable => ex.printStackTrace()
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
          fenwickView.reset()
          val result = MovieCollectionSolver.solveWithTrace(m, reqs)
          allCountsArea.text =
            if result.counts.isEmpty then "(sin solicitudes)"
            else result.counts.mkString(" ")
          partialInfoLabel.text =
            if result.isPartialTrace then
              s"Reproducción parcial: se registraron ${result.tracedRequests} de ${reqs.size} solicitudes (límite para casos grandes). Todos los ${result.counts.size} conteos fueron calculados."
            else if result.totalSlots > MovieStage.MaxFullRenderSlots then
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
      styleClass.add("app-card")

    val controlsRow = new HBox(
      8,
      controlButton("Reproducir")(player.play()),
      controlButton("Pausar") {
        stopActiveAnimation()
        player.pause()
      },
      controlButton("Siguiente") {
        stopActiveAnimation()
        player.next()
      },
      controlButton("Reiniciar") {
        stopActiveAnimation()
        player.restart()
      },
      fenwickToggle,
      countBadge
    ):
      alignment = Pos.CenterLeft
      styleClass.add("app-card")

    val root = new VBox(
      10,
      inputRow,
      errorLabel,
      controlsRow,
      statusLabel,
      partialInfoLabel,
      sceneLayer,
      replayedCountsLabel,
      new Label("Todos los conteos:"),
      allCountsArea
    ):
      padding = Insets(14)
      styleClass.add("app-pane")

    Option(getClass.getResource(ThemeResourcePath)).foreach { url =>
      root.stylesheets.add(url.toExternalForm)
    }

    loadFromInputs()
    root
