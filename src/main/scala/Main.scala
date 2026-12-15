import javafx.css.PseudoClass
import javafx.scene.input.{KeyCode, KeyEvent, MouseEvent}
import scalafx.application.JFXApp3
import scalafx.scene.Scene
import scalafx.scene.control.{Tab, TabPane}

object Main extends JFXApp3:
  override def start(): Unit =
    stage = new JFXApp3.PrimaryStage:
      title = "Algorítmica II"
      minWidth = 760
      minHeight = 530
      scene = new Scene(1120, 740):
        stylesheets.add(Main.getClass.getResource("/app.css").toExternalForm)

        val problems = new TabPane:
          styleClass.addAll("app-workspace", "app-navigation")
          tabs = Seq(
            new Tab { text = "Spider-Man"; content = SpidermanView.create(); closable = false },
            new Tab { text = "Texas Summers"; content = TexasView.create(); closable = false },
            new Tab { text = "Movie Collection"; content = MovieView.create(); closable = false }
          )
        val keyboardNavigation = PseudoClass.getPseudoClass("keyboard-navigation")
        val selector = problems.delegate
        selector.addEventFilter(KeyEvent.KEY_PRESSED, event =>
          if event.isControlDown && event.getCode == KeyCode.TAB then
            val selection = selector.getSelectionModel
            val offset = if event.isShiftDown then -1 else 1
            selection.select(Math.floorMod(selection.getSelectedIndex + offset, selector.getTabs.size()))
            selector.requestFocus()
            selector.pseudoClassStateChanged(keyboardNavigation, true)
            event.consume()
          else if selector.isFocused && (event.getCode match
            case KeyCode.LEFT | KeyCode.RIGHT | KeyCode.HOME | KeyCode.END => true
            case _ => false) then selector.pseudoClassStateChanged(keyboardNavigation, true)
        )
        selector.addEventFilter(MouseEvent.MOUSE_PRESSED, _ =>
          selector.pseudoClassStateChanged(keyboardNavigation, false)
        )
        selector.focusedProperty().addListener((_, _, focused) =>
          if !focused.booleanValue() then selector.pseudoClassStateChanged(keyboardNavigation, false)
        )
        root = problems
