import scalafx.application.JFXApp3
import scalafx.scene.Scene
import scalafx.scene.control.{Tab, TabPane}

object Main extends JFXApp3:
  override def start(): Unit =
    stage = new JFXApp3.PrimaryStage:
      title = "Algorítmica II"
      scene = new Scene(1000, 640):
        root = new TabPane:
          tabs = Seq(
            new Tab { text = "Spiderman’s Workout"; content = SpidermanView.create(); closable = false },
            new Tab { text = "Texas Summers"; content = TexasView.create(); closable = false },
            new Tab { text = "Movie Collection"; content = MovieView.create(); closable = false }
          )
