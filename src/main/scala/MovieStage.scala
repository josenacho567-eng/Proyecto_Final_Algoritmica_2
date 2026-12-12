import javafx.animation.{Animation, KeyFrame, KeyValue, ParallelTransition, ScaleTransition, SequentialTransition, Timeline, TranslateTransition}
import javafx.scene.effect.{BlurType, DropShadow}
import javafx.util.Duration
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.Node
import scalafx.scene.control.Label
import scalafx.scene.image.{Image, ImageView}
import scalafx.scene.layout.{Pane, StackPane}
import scalafx.scene.paint.Color

object MovieStage:
  val MaxFullRenderSlots = 64
  val SlotX = 8.0
  val LiftedOffsetX = 195.0
  val TopPadding = 8.0
  val SlotHeight = 42.0
  val SlotGap = 4.0
  val SlotStride: Double = SlotHeight + SlotGap
  val BoxWidth = 168.0

  enum BoxVisualState:
    case Normal, Top, Lifted

  /** Pure function giving the Y coordinate of a 1-based slot. */
  def slotY(slot: Int): Double =
    TopPadding + (slot - 1) * SlotStride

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

/** Absolute-positioned stage for individual DVD boxes and empty stack slots. */
final class MovieStage:
  import MovieStage.*

  val pane: Pane = new Pane:
    minWidth = 385
    prefWidth = 385
    padding = Insets(4)

  private final class MovieBoxNode:
    val spriteView: ImageView = new ImageView:
      fitWidth = BoxWidth
      fitHeight = SlotHeight
      preserveRatio = true
      smooth = false

    val label: Label = new Label:
      alignment = Pos.Center
      maxWidth = BoxWidth - 14

    val container: StackPane = new StackPane:
      minWidth = BoxWidth
      prefWidth = BoxWidth
      minHeight = SlotHeight
      prefHeight = SlotHeight
      alignment = Pos.Center
      children = Seq(spriteView, label)
      delegate.setEffect(boxShadow)

  private var movieNodes: Map[Int, MovieBoxNode] = Map.empty
  private var slotBgNodes: Map[Int, Label] = Map.empty
  private var currentVisibleSlots: Vector[Int] = Vector.empty
  private var lastTotalSlots: Int = 0
  private var currentContentHeight: Double = 120.0

  private val textShadow = new DropShadow(
    BlurType.GAUSSIAN,
    Color.rgb(0, 0, 0, 0.92),
    4.0,
    0.75,
    1.0,
    1.0
  )

  private val boxShadow = new DropShadow(
    BlurType.GAUSSIAN,
    Color.rgb(0, 0, 0, 0.42),
    6.0,
    0.25,
    0.0,
    3.0
  )

  private val hasBackgroundImage: Boolean =
    MovieResources.image(MovieResources.Background).isDefined

  private def displayY(slot: Int, visibleSlots: Vector[Int], totalSlots: Int): Double =
    if totalSlots <= MaxFullRenderSlots then slotY(slot)
    else
      val idx = visibleSlots.indexOf(slot)
      if idx >= 0 then TopPadding + idx * SlotStride else TopPadding

  def slotDisplayY(slot: Int): Double =
    displayY(slot, currentVisibleSlots, lastTotalSlots)

  def contentHeight: Double = currentContentHeight

  private def spriteFor(visualState: BoxVisualState): Option[Image] = visualState match
    case BoxVisualState.Normal => MovieResources.image(MovieResources.DvdBoxBlue)
    case BoxVisualState.Top    => MovieResources.image(MovieResources.DvdBoxGreen)
    case BoxVisualState.Lifted => MovieResources.image(MovieResources.DvdBoxOrange)

  private def cssFallbackFor(visualState: BoxVisualState): String = visualState match
    case BoxVisualState.Normal => "dvd-box"
    case BoxVisualState.Top    => "dvd-box-top"
    case BoxVisualState.Lifted => "dvd-box-lifted"

  private def applyBoxAppearance(box: MovieBoxNode, text: String, visualState: BoxVisualState): Unit =
    box.label.text = text
    box.container.style = ""
    box.container.styleClass.removeAll("dvd-box", "dvd-box-top", "dvd-box-lifted")
    spriteFor(visualState) match
      case Some(img) =>
        box.spriteView.image = img
        box.spriteView.visible = true
        box.label.style =
          "-fx-text-fill: #ffffff; -fx-font-family: monospace; -fx-font-weight: bold; -fx-font-size: 11px; " +
            "-fx-background-color: rgba(15, 23, 42, 0.72); -fx-background-radius: 4; -fx-padding: 2 7 2 7;"
        box.label.delegate.setEffect(textShadow)
      case None =>
        box.spriteView.image = null
        box.spriteView.visible = false
        box.container.styleClass.add(cssFallbackFor(visualState))
        box.label.style =
          if visualState == BoxVisualState.Lifted then
            "-fx-text-fill: #111827; -fx-font-family: monospace; -fx-font-weight: bold; -fx-font-size: 11px;"
          else
            "-fx-text-fill: #ffffff; -fx-font-family: monospace; -fx-font-weight: bold; -fx-font-size: 11px;"
        box.label.delegate.setEffect(null)

  private def applyEmptySlotStyle(lbl: Label, purpleHighlight: Boolean): Unit =
    if purpleHighlight then
      lbl.style =
        "-fx-background-color: rgba(147, 51, 234, 0.28); -fx-text-fill: #f3e8ff; " +
          "-fx-border-color: #a855f7; -fx-border-width: 2; -fx-border-style: solid; " +
          "-fx-border-radius: 4; -fx-background-radius: 4; -fx-padding: 4 10 4 10;"
    else if hasBackgroundImage then
      lbl.style =
        "-fx-background-color: rgba(15, 23, 42, 0.35); -fx-text-fill: #e2e8f0; " +
          "-fx-border-color: rgba(203, 213, 225, 0.75); -fx-border-style: dashed; " +
          "-fx-border-radius: 4; -fx-background-radius: 4; -fx-padding: 4 10 4 10;"
    else
      lbl.style = ""

  private def resetNodeTransforms(node: Node): Unit =
    node.translateX = 0.0
    node.translateY = 0.0
    node.scaleX = 1.0
    node.scaleY = 1.0
    node.opacity = 1.0

  private def ensureSlotBgNode(slot: Int): Label =
    slotBgNodes.get(slot) match
      case Some(lbl) => lbl
      case None =>
        val lbl = new Label(s"[$slot] (libre)"):
          minWidth = BoxWidth
          prefWidth = BoxWidth
          minHeight = SlotHeight
          prefHeight = SlotHeight
          alignment = Pos.CenterLeft
          styleClass.add("dvd-slot-empty")
        applyEmptySlotStyle(lbl, purpleHighlight = false)
        slotBgNodes += (slot -> lbl)
        lbl

  private def ensureMovieNode(movie: Int): MovieBoxNode =
    movieNodes.get(movie) match
      case Some(box) => box
      case None =>
        val box = new MovieBoxNode
        movieNodes += (movie -> box)
        box

  /** Returns the Y coordinate of the currently active slot, if any. */
  def activeSlotY(state: MovieReplayState): Option[Double] =
    val targetSlot = state.highlightedNewPos
      .orElse(state.highlightedOldPos)
      .orElse(state.activeMovie.flatMap(m => if m >= 1 && m < state.moviePos.length then Some(state.moviePos(m)) else None))
    targetSlot.map(s => displayY(s, currentVisibleSlots, lastTotalSlots))

  /** Synchronizes visible slot backgrounds and persistent movie nodes without animation. */
  def sync(state: MovieReplayState): Unit =
    val visibleSlots = slotIndicesToShow(state)
    currentVisibleSlots = visibleSlots
    lastTotalSlots = state.totalSlots

    val visibleSet = visibleSlots.toSet
    slotBgNodes = slotBgNodes.filter { case (s, _) => visibleSet.contains(s) }

    val bgChildren = visibleSlots.map { slot =>
      val lbl = ensureSlotBgNode(slot)
      lbl.text = s"[$slot] (libre)"
      lbl.layoutX = SlotX
      lbl.layoutY = displayY(slot, visibleSlots, state.totalSlots)
      applyEmptySlotStyle(lbl, purpleHighlight = false)
      resetNodeTransforms(lbl)
      lbl
    }

    val visibleMoviesBuilder = Set.newBuilder[Int]
    for slot <- visibleSlots do
      if slot >= 1 && slot < state.slotMovie.length then
        val m = state.slotMovie(slot)
        if m > 0 then visibleMoviesBuilder += m

    val extractedMovieOpt = state.activeMovie.filter { m =>
      m >= 1 && m < state.moviePos.length &&
      state.highlightedOldPos.contains(state.moviePos(m)) &&
      state.slotMovie(state.moviePos(m)) == 0
    }
    extractedMovieOpt.foreach(visibleMoviesBuilder += _)

    val visibleMovies = visibleMoviesBuilder.result()
    movieNodes = movieNodes.filter { case (m, _) => visibleMovies.contains(m) }

    val movieChildren = visibleMovies.toVector.sorted.flatMap { movie =>
      val isExtracted = extractedMovieOpt.contains(movie)
      if isExtracted then
        val oldSlot = state.moviePos(movie)
        val box = ensureMovieNode(movie)
        applyBoxAppearance(box, s"DVD #$movie ↑", BoxVisualState.Lifted)
        box.container.layoutX = SlotX + LiftedOffsetX
        box.container.layoutY = displayY(oldSlot, visibleSlots, state.totalSlots)
        resetNodeTransforms(box.container)
        Some(box.container)
      else
        val slot = state.moviePos(movie)
        if visibleSet.contains(slot) then
          val box = ensureMovieNode(movie)
          val visualState =
            if state.highlightedNewPos.contains(slot) then BoxVisualState.Top
            else if state.highlightedOldPos.contains(slot) then BoxVisualState.Lifted
            else BoxVisualState.Normal
          applyBoxAppearance(box, s"[$slot] DVD #$movie", visualState)
          box.container.layoutX = SlotX
          box.container.layoutY = displayY(slot, visibleSlots, state.totalSlots)
          resetNodeTransforms(box.container)
          Some(box.container)
        else None
    }

    pane.children = bgChildren ++ movieChildren
    currentContentHeight =
      if visibleSlots.isEmpty then 120.0
      else TopPadding * 2 + visibleSlots.size * SlotStride
    pane.minHeight = currentContentHeight
    pane.prefHeight = currentContentHeight

  /** Animates the persistent movie node or BIT range slots for the given event. */
  def animate(event: MovieTraceEvent, state: MovieReplayState): Option[Animation] =
    event match
      case MovieTraceEvent.QueryStart(_, movie, _, _) =>
        movieNodes.get(movie).map { box =>
          val node = box.container
          node.scaleX = 1.08
          node.scaleY = 1.08
          val st = new ScaleTransition(Duration.millis(MovieTiming.QueryStartMs), node.delegate)
          st.setFromX(1.08)
          st.setFromY(1.08)
          st.setToX(1.0)
          st.setToY(1.0)
          st
        }

      case MovieTraceEvent.QueryVisit(_, _, visitedIndex, _, _) =>
        val rangeStart = visitedIndex - (visitedIndex & -visitedIndex) + 1
        val rangeEnd = visitedIndex
        val pulseAnimations = currentVisibleSlots.collect {
          case slot if slot >= rangeStart && slot <= rangeEnd =>
            val movie = if slot >= 1 && slot < state.slotMovie.length then state.slotMovie(slot) else 0
            val targetNode: Option[Node] =
              if movie > 0 then
                movieNodes.get(movie).map { box =>
                  box.container.style = "-fx-border-color: #a855f7; -fx-border-width: 2.5; -fx-border-radius: 4;"
                  box.container
                }
              else
                slotBgNodes.get(slot).map { lbl =>
                  applyEmptySlotStyle(lbl, purpleHighlight = true)
                  lbl
                }
            targetNode.map { n =>
              val tl = new Timeline(
                new KeyFrame(Duration.ZERO, new KeyValue(n.delegate.opacityProperty(), 1.0)),
                new KeyFrame(Duration.millis(MovieTiming.QueryVisitMs * 0.45), new KeyValue(n.delegate.opacityProperty(), 0.45)),
                new KeyFrame(Duration.millis(MovieTiming.QueryVisitMs), new KeyValue(n.delegate.opacityProperty(), 1.0))
              )
              tl
            }
        }.flatten
        if pulseAnimations.isEmpty then None
        else Some(new ParallelTransition(pulseAnimations*))

      case MovieTraceEvent.QueryResult(_, movie, _, _) =>
        movieNodes.get(movie).map { box =>
          val node = box.container
          node.scaleX = 1.06
          node.scaleY = 1.06
          val st = new ScaleTransition(Duration.millis(MovieTiming.QueryResultMs), node.delegate)
          st.setFromX(1.06)
          st.setFromY(1.06)
          st.setToX(1.0)
          st.setToY(1.0)
          st
        }

      case MovieTraceEvent.RemoveFromOldPos(_, movie, _, _) =>
        movieNodes.get(movie).map { box =>
          val node = box.container
          node.translateX = -LiftedOffsetX
          node.translateY = 0.0
          val tt = new TranslateTransition(Duration.millis(MovieTiming.RemoveFromOldPosMs), node.delegate)
          tt.setFromX(-LiftedOffsetX)
          tt.setFromY(0.0)
          tt.setToX(0.0)
          tt.setToY(0.0)
          tt
        }

      case MovieTraceEvent.PlaceAtNewTop(_, movie, oldPos, newPos, _, _) =>
        movieNodes.get(movie).map { box =>
          val node = box.container
          val oldY = displayY(oldPos, currentVisibleSlots, lastTotalSlots)
          val newY = displayY(newPos, currentVisibleSlots, lastTotalSlots)
          val startDy = oldY - newY
          val walkMs = MovieTiming.PlaceAtNewTopMs * 0.7
          val dropMs = MovieTiming.PlaceAtNewTopMs * 0.3

          // Start carried in orange at the actor's hand at oldPos
          applyBoxAppearance(box, s"DVD #$movie ↑", BoxVisualState.Lifted)
          node.translateX = LiftedOffsetX
          node.translateY = startDy

          val carryTt = new TranslateTransition(Duration.millis(walkMs), node.delegate)
          carryTt.setFromX(LiftedOffsetX)
          carryTt.setFromY(startDy)
          carryTt.setToX(LiftedOffsetX)
          carryTt.setToY(0.0)
          carryTt.setOnFinished(_ =>
            applyBoxAppearance(box, s"[$newPos] DVD #$movie", BoxVisualState.Top)
          )

          val dropTt = new TranslateTransition(Duration.millis(dropMs * 0.7), node.delegate)
          dropTt.setFromX(LiftedOffsetX)
          dropTt.setFromY(0.0)
          dropTt.setToX(0.0)
          dropTt.setToY(-5.0)

          val settleTl = new Timeline(
            new KeyFrame(Duration.ZERO, new KeyValue(node.delegate.translateYProperty(), -5.0)),
            new KeyFrame(Duration.millis(dropMs * 0.3), new KeyValue(node.delegate.translateYProperty(), 0.0))
          )

          new SequentialTransition(carryTt, dropTt, settleTl)
        }

      case _ => None
