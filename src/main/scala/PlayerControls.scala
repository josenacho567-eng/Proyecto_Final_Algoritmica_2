import javafx.animation.PauseTransition
import javafx.util.Duration
import scalafx.scene.control.{Button, Label}
import scalafx.scene.layout.{HBox, VBox}
import scalafx.geometry.Insets

object PlayerControls:
  def demo(): VBox =
    val status = new Label("Cargada una secuencia ficticia. Pulsa Reproducir.")
    val scheduler = new Scheduler:
      def schedule(callback: () => Unit): () => Unit =
        val timer = new PauseTransition(Duration.seconds(1))
        timer.setOnFinished(_ => callback())
        timer.play()
        () => timer.stop()
    val player = new Player[String](scheduler, step => status.text = step)
    player.load(Seq("Paso 1: preparar", "Paso 2: procesar", "Paso 3: terminar"))

    def button(title: String)(action: => Unit): Button =
      val result = new Button(title)
      result.delegate.setOnAction(_ => action)
      result

    val controls = new HBox(8, button("Reproducir")(player.play()),
      button("Pausar")(player.pause()), button("Siguiente")(player.next()),
      button("Reiniciar")(player.restart()))
    new VBox(12, status, controls):
      padding = Insets(16)
