import javafx.animation.{Animation, FadeTransition, KeyFrame, KeyValue, ParallelTransition, Timeline, TranslateTransition}
import javafx.util.Duration
import scalafx.geometry.{Insets, Pos}
import scalafx.scene.{Group, Node}
import scalafx.scene.control.Label
import scalafx.scene.image.{Image, ImageView}
import scalafx.scene.layout.{Pane, StackPane, VBox}
import scalafx.scene.paint.Color
import scalafx.scene.shape.{Circle, Ellipse, Line}

enum ActorPose:
  case Idle, Reach, Lift, Place

/** Vertical actor lane on the right side of the stack with 4-pose sprite animation and fallback drawing. */
final class MovieActor(speed: PlaybackSpeed):
  import MovieActor.*

  val lanePane: Pane = new Pane:
    minWidth = LaneWidth
    prefWidth = LaneWidth
    padding = Insets(4)

  private val spriteView: ImageView = new ImageView:
    fitWidth = SpriteSize
    fitHeight = SpriteSize
    preserveRatio = true
    smooth = false

  private val fallbackGroup: Group = createFallbackPerson()
  fallbackGroup.visible = false

  private val spriteHolder: StackPane = new StackPane:
    minWidth = SpriteSize
    prefWidth = SpriteSize
    minHeight = SpriteSize
    prefHeight = SpriteSize
    alignment = Pos.BottomCenter
    children = Seq(spriteView, fallbackGroup)

  private val shadow: Ellipse = new Ellipse:
    radiusX = 24.0
    radiusY = 5.5
    fill = Color.rgb(0, 0, 0, 0.35)

  private val speechBubble: Label = new Label(""):
    style =
      "-fx-background-color: #fffbeb; -fx-text-fill: #0f172a; -fx-font-weight: bold; -fx-font-size: 11px; " +
        "-fx-border-color: #334155; -fx-border-width: 1.5; -fx-border-radius: 8; -fx-background-radius: 8; " +
        "-fx-padding: 4 8 4 8;"
    wrapText = true
    maxWidth = LaneWidth - 12
    alignment = Pos.Center
    visible = false
    managed = false

  private val actorRoot: VBox = new VBox(2, speechBubble, spriteHolder, shadow):
    alignment = Pos.BottomCenter
    minWidth = LaneWidth - 8
    prefWidth = LaneWidth - 8
    layoutX = 4.0
    layoutY = 0.0

  lanePane.children = Seq(actorRoot)

  private var currentPose: ActorPose = ActorPose.Idle
  private var currentTranslateY: Double = 0.0
  private var walkAnimation: Option[Animation] = None
  private var idleBreathing: Option[Timeline] = None
  private var bubbleFade: Option[FadeTransition] = None

  def syncLaneHeight(height: Double): Unit =
    val h = math.max(height, SpriteSize + 56.0)
    lanePane.minHeight = h
    lanePane.prefHeight = h

  def clearBubbleImmediate(): Unit =
    val currentFade = bubbleFade
    bubbleFade = None
    currentFade.foreach(a => scala.util.Try(a.stop()))
    speechBubble.text = ""
    speechBubble.opacity = 1.0
    speechBubble.visible = false
    speechBubble.managed = false

  def setBubble(textOpt: Option[String]): Unit =
    val currentFade = bubbleFade
    bubbleFade = None
    currentFade.foreach(a => scala.util.Try(a.stop()))
    textOpt match
      case Some(txt) if txt.nonEmpty =>
        val wasHidden = !speechBubble.visible.value
        speechBubble.text = txt
        speechBubble.visible = true
        speechBubble.managed = true
        if wasHidden then
          speechBubble.opacity = 0.0
          val ft = new FadeTransition(Duration.millis(MovieTiming.BubbleFadeMs), speechBubble.delegate)
          ft.setFromValue(0.0)
          ft.setToValue(1.0)
          ft.setOnFinished(_ => bubbleFade = None)
          bubbleFade = Some(ft)
          speed.play(ft)
        else
          speechBubble.opacity = 1.0
      case _ =>
        if speechBubble.visible.value then
          val ft = new FadeTransition(Duration.millis(MovieTiming.BubbleFadeMs), speechBubble.delegate)
          ft.setFromValue(speechBubble.opacity.value)
          ft.setToValue(0.0)
          ft.setOnFinished(_ =>
            bubbleFade = None
            speechBubble.text = ""
            speechBubble.opacity = 1.0
            speechBubble.visible = false
            speechBubble.managed = false
          )
          bubbleFade = Some(ft)
          speed.play(ft)
        else
          clearBubbleImmediate()

  def stopAnimations(): Unit =
    val currentWalk = walkAnimation
    walkAnimation = None
    currentWalk.foreach(a => scala.util.Try(a.stop()))
    stopIdleBreathing()
    resetBodyTransforms()

  private def stopIdleBreathing(): Unit =
    val currentIdle = idleBreathing
    idleBreathing = None
    currentIdle.foreach(a => scala.util.Try(a.stop()))

  private def resetBodyTransforms(): Unit =
    spriteHolder.translateY = 0.0
    spriteHolder.rotate = 0.0
    spriteHolder.scaleX = 1.0
    spriteHolder.scaleY = 1.0
    shadow.scaleX = 1.0
    shadow.scaleY = 1.0
    shadow.opacity = 1.0

  private def startIdleBreathing(): Unit =
    stopIdleBreathing()
    val tl = new Timeline(
      new KeyFrame(
        Duration.ZERO,
        new KeyValue(spriteHolder.delegate.translateYProperty(), 0.0)
      ),
      new KeyFrame(
        Duration.millis(600.0),
        new KeyValue(spriteHolder.delegate.translateYProperty(), -1.0)
      ),
      new KeyFrame(
        Duration.millis(1200.0),
        new KeyValue(spriteHolder.delegate.translateYProperty(), 0.0)
      )
    )
    tl.setCycleCount(Animation.INDEFINITE)
    speed.play(tl)
    idleBreathing = Some(tl)

  def setPose(pose: ActorPose): Unit =
    currentPose = pose
    val imgOpt = pose match
      case ActorPose.Idle  => MovieResources.image(MovieResources.PersonIdle)
      case ActorPose.Reach => MovieResources.image(MovieResources.PersonReach)
      case ActorPose.Lift  => MovieResources.image(MovieResources.PersonLift)
      case ActorPose.Place => MovieResources.image(MovieResources.PersonPlace)

    imgOpt match
      case Some(img) =>
        spriteView.image = img
        spriteView.visible = true
        fallbackGroup.visible = false
      case None =>
        spriteView.image = null
        spriteView.visible = false
        fallbackGroup.visible = true

    if pose == ActorPose.Idle && walkAnimation.isEmpty then
      startIdleBreathing()
    else
      stopIdleBreathing()
      if walkAnimation.isEmpty then
        spriteHolder.translateY = 0.0

  private def targetTranslateYForSlot(slot: Int, slotYFn: Int => Double): Double =
    val slotMidY = slotYFn(slot) + MovieStage.SlotHeight / 2.0
    // Align actor's hands/mid-body with the target slot while keeping him inside the lane
    math.max(4.0, slotMidY - SpriteSize * 0.72)

  def snapToSlot(slot: Int, slotYFn: Int => Double, pose: ActorPose): Unit =
    stopAnimations()
    val y = targetTranslateYForSlot(slot, slotYFn)
    currentTranslateY = y
    actorRoot.translateY = y
    setPose(pose)

  def moveToSlot(
      slot: Int,
      durationMs: Double,
      slotYFn: Int => Double,
      carrying: Boolean = false
  ): Animation =
    stopAnimations()
    val walkPose = if carrying then ActorPose.Lift else ActorPose.Idle
    setPose(walkPose)
    stopIdleBreathing()

    val targetY = targetTranslateYForSlot(slot, slotYFn)
    val dy = targetY - currentTranslateY
    val effectiveMs = math.max(1.0, durationMs)

    if math.abs(dy) < 1.5 then
      currentTranslateY = targetY
      actorRoot.translateY = targetY
      val noop = new javafx.animation.PauseTransition(Duration.millis(effectiveMs))
      walkAnimation = Some(noop)
      noop.setOnFinished(_ =>
        walkAnimation = None
        resetBodyTransforms()
      )
      noop
    else
      // Flip horizontally when walking upward vs downward
      spriteHolder.scaleX = if dy < 0.0 then -1.0 else 1.0

      val moveTt = new TranslateTransition(Duration.millis(effectiveMs), actorRoot.delegate)
      moveTt.setFromY(currentTranslateY)
      moveTt.setToY(targetY)

      val stepCycleMs = 280.0
      val halfStep = stepCycleMs / 2.0
      val quarterStep = stepCycleMs / 4.0
      val threeQuarterStep = stepCycleMs * 0.75

      val walkCycle = new Timeline(
        new KeyFrame(
          Duration.ZERO,
          new KeyValue(spriteHolder.delegate.translateYProperty(), 0.0),
          new KeyValue(spriteHolder.delegate.rotateProperty(), 0.0),
          new KeyValue(spriteHolder.delegate.scaleYProperty(), 1.0),
          new KeyValue(shadow.delegate.scaleXProperty(), 1.0),
          new KeyValue(shadow.delegate.scaleYProperty(), 1.0)
        ),
        new KeyFrame(
          Duration.millis(quarterStep),
          new KeyValue(spriteHolder.delegate.translateYProperty(), -3.0),
          new KeyValue(spriteHolder.delegate.rotateProperty(), 3.0),
          new KeyValue(spriteHolder.delegate.scaleYProperty(), 0.95),
          new KeyValue(shadow.delegate.scaleXProperty(), 0.82),
          new KeyValue(shadow.delegate.scaleYProperty(), 0.82)
        ),
        new KeyFrame(
          Duration.millis(halfStep),
          new KeyValue(spriteHolder.delegate.translateYProperty(), 0.0),
          new KeyValue(spriteHolder.delegate.rotateProperty(), 0.0),
          new KeyValue(spriteHolder.delegate.scaleYProperty(), 1.0),
          new KeyValue(shadow.delegate.scaleXProperty(), 1.0),
          new KeyValue(shadow.delegate.scaleYProperty(), 1.0)
        ),
        new KeyFrame(
          Duration.millis(threeQuarterStep),
          new KeyValue(spriteHolder.delegate.translateYProperty(), -3.0),
          new KeyValue(spriteHolder.delegate.rotateProperty(), -3.0),
          new KeyValue(spriteHolder.delegate.scaleYProperty(), 0.95),
          new KeyValue(shadow.delegate.scaleXProperty(), 0.82),
          new KeyValue(shadow.delegate.scaleYProperty(), 0.82)
        ),
        new KeyFrame(
          Duration.millis(stepCycleMs),
          new KeyValue(spriteHolder.delegate.translateYProperty(), 0.0),
          new KeyValue(spriteHolder.delegate.rotateProperty(), 0.0),
          new KeyValue(spriteHolder.delegate.scaleYProperty(), 1.0),
          new KeyValue(shadow.delegate.scaleXProperty(), 1.0),
          new KeyValue(shadow.delegate.scaleYProperty(), 1.0)
        )
      )
      walkCycle.setCycleCount(Animation.INDEFINITE)

      val pt = new ParallelTransition(moveTt)
      pt.statusProperty().addListener((_, _, newStatus) =>
        if newStatus == Animation.Status.RUNNING then
          speed.play(walkCycle)
        else if newStatus == Animation.Status.STOPPED then
          walkCycle.stop()
          walkAnimation = None
          currentTranslateY = targetY
          actorRoot.translateY = targetY
          resetBodyTransforms()
      )
      walkAnimation = Some(pt)
      pt

object MovieActor:
  val SpriteSize: Double = 84.0
  val LaneWidth: Double = 175.0

  private def createFallbackPerson(): Group =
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

    new Group(
      personHead,
      personBody,
      personLeftArm,
      personRightArm,
      personLeftLeg,
      personRightLeg
    )
