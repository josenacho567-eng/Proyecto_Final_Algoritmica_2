import javafx.css.PseudoClass
import javafx.scene.Cursor
import javafx.scene.control.Tooltip
import javafx.scene.input.{KeyCode, MouseButton}
import javafx.scene.layout.{BorderPane, Region}

/** A divider adjusts one dimension without moving or replacing the content node. */
final class ResizeHandle(horizontal: Boolean, description: String)(
    currentSize: () => Double, resizeTo: Double => Unit) extends Region:
  private val thickness = 8.0
  private val dragging = PseudoClass.getPseudoClass("dragging")
  private var start = 0.0
  private var originalSize = 0.0

  getStyleClass.addAll("resize-handle", if horizontal then "resize-width" else "resize-height")
  setCursor(if horizontal then Cursor.H_RESIZE else Cursor.V_RESIZE)
  setFocusTraversable(true)
  setAccessibleText(description)
  Tooltip.install(this, new Tooltip(description))
  if horizontal then
    setMinWidth(thickness)
    setPrefWidth(thickness)
    setMaxWidth(thickness)
  else
    setMinHeight(thickness)
    setPrefHeight(thickness)
    setMaxHeight(thickness)

  setOnMousePressed(event =>
    if event.getButton == MouseButton.PRIMARY then
      requestFocus()
      start = if horizontal then event.getSceneX else event.getSceneY
      originalSize = currentSize()
      pseudoClassStateChanged(dragging, true)
      event.consume()
  )
  setOnMouseDragged(event =>
    if event.isPrimaryButtonDown then
      val coordinate = if horizontal then event.getSceneX else event.getSceneY
      resizeTo(originalSize + coordinate - start)
      event.consume()
  )
  setOnMouseReleased(event =>
    if event.getButton == MouseButton.PRIMARY then
      pseudoClassStateChanged(dragging, false)
      event.consume()
  )
  setOnKeyPressed(event =>
    val delta = event.getCode match
      case KeyCode.LEFT if horizontal => -12
      case KeyCode.RIGHT if horizontal => 12
      case KeyCode.UP if !horizontal => -12
      case KeyCode.DOWN if !horizontal => 12
      case _ => 0
    if delta != 0 then
      resizeTo(currentSize() + delta)
      event.consume()
  )

final class ResizableViewport(content: Region, minimumWidth: Double, minimumHeight: Double)
    extends BorderPane(content):
  private val widthHandle = new ResizeHandle(true, "Arrastra para ajustar el ancho de la visualización")(
    () => getWidth, width => setMaxWidth(width.max(getMinWidth)))
  private val heightHandle = new ResizeHandle(false, "Arrastra para ajustar la altura de la visualización")(
    () => getHeight, height => setMaxHeight(height.max(getMinHeight)))

  getStyleClass.add("resizable-viewport")
  content.setMinSize(minimumWidth, minimumHeight)
  setMinSize(minimumWidth + widthHandle.getPrefWidth, minimumHeight + heightHandle.getPrefHeight)
  setRight(widthHandle)
  setBottom(heightHandle)
