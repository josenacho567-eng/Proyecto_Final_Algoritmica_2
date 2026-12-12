import scalafx.scene.control.Label
import scalafx.scene.layout.VBox
import scalafx.geometry.Insets

object MovieView:
  def create(): VBox = new VBox(12):
    padding = Insets(20)
    children = Seq(new Label("Movie Collection: vista provisional"), PlayerControls.demo())
