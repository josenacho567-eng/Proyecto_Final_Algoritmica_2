import javafx.animation.{Animation, PauseTransition}
import javafx.beans.property.SimpleDoubleProperty
import javafx.scene.control.{Button, ChoiceBox, Label}
import javafx.scene.layout.{FlowPane, HBox, Region}
import javafx.util.Duration

final class PlaybackSpeed:
  private val rate = new SimpleDoubleProperty(1)

  def set(value: Double): Unit = rate.set(value)

  def play(animation: Animation): Unit =
    animation.rateProperty().bind(rate)
    animation.play()

  def scheduler(delayMillis: () => Double): Scheduler = callback =>
    val timer = new PauseTransition(Duration.millis(delayMillis()))
    timer.setOnFinished(_ => callback())
    play(timer)
    () => timer.stop()

final class PlayerControls(speed: PlaybackSpeed, play: () => Unit, pause: () => Unit,
    next: () => Unit, restart: () => Unit) extends FlowPane(6, 5):
  private val actions = Seq("Reproducir" -> play, "Pausar" -> pause,
    "Siguiente" -> next, "Reiniciar" -> restart).map { (title, invoke) =>
    val button = new Button(title)
    button.setOnAction(_ => invoke())
    button
  }
  private val values = Vector(0.25, 0.5, 1.0, 2.0)
  private val selector = new ChoiceBox[String]
  selector.getItems.addAll("×0.25", "×0.5", "×1", "×2")
  selector.getSelectionModel.select(2)
  selector.getSelectionModel.selectedIndexProperty.addListener((_, _, index) =>
    val selected = index.intValue()
    if selected >= 0 then speed.set(values(selected))
  )
  selector.setAccessibleText("Velocidad de reproducción")
  private val caption = new Label("Velocidad")
  caption.setLabelFor(selector)
  private val speedControl = new HBox(6, caption, selector)
  speedControl.setAlignment(javafx.geometry.Pos.CENTER_LEFT)
  getStyleClass.addAll("app-card", "app-player")
  setMinHeight(Region.USE_PREF_SIZE)
  getChildren.addAll(actions*)
  getChildren.add(speedControl)

  def setActionsDisabled(disabled: Boolean): Unit = actions.foreach(_.setDisable(disabled))
