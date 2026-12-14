import javafx.geometry.Pos
import javafx.scene.layout.Priority
import scalafx.application.JFXApp3
import scalafx.scene.Scene
import scalafx.scene.control.{Label, Tab, TabPane}
import scalafx.scene.layout.{HBox, VBox}

object Main extends JFXApp3:
  override def start(): Unit =
    stage = new JFXApp3.PrimaryStage:
      title = "Algorítmica II"
      minWidth = 760
      minHeight = 530
      scene = new Scene(1120, 740):
        stylesheets.add(Main.getClass.getResource("/app.css").toExternalForm)

        val titleLabel = new Label("Algorítmica II"):
          styleClass.add("app-title")
        val header = new HBox(titleLabel):
          styleClass.add("app-header")
        header.delegate.setAlignment(Pos.CENTER_LEFT)

        val problems = new TabPane:
          styleClass.add("app-navigation")
          tabs = Seq(
            new Tab { text = "Spiderman’s Workout"; content = SpidermanView.create(); closable = false },
            new Tab { text = "Texas Summers"; content = TexasView.create(); closable = false },
            new Tab { text = "Movie Collection"; content = MovieView.create(); closable = false }
          )
        val workspace = new VBox(header, problems):
          styleClass.add("app-workspace")
        javafx.scene.layout.VBox.setVgrow(problems.delegate, Priority.ALWAYS)
        root = workspace
