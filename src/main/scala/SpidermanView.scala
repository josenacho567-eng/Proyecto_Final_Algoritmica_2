import javafx.geometry.{Insets, Pos}
import javafx.geometry.Rectangle2D
import javafx.scene.control.{Button, Label, ScrollPane, TextField}
import javafx.scene.image.{Image, ImageView}
import javafx.scene.layout.{HBox, Pane, Priority, Region, StackPane}
import javafx.scene.paint.Color
import javafx.scene.effect.BlendMode
import javafx.scene.shape.{Circle, Line}
import javafx.scene.text.Text

object SpidermanView:
  private case class Frame(x: Double, height: Double, description: String, pose: Int)
  private case class Sprite(image: Image, crop: Rectangle2D, scale: Double, anchorX: Double):
    def height: Double = crop.getHeight * scale
    def leftReach: Double = anchorX * scale
    def rightReach: Double = (crop.getWidth - anchorX) * scale

  private def poseSprites(): Vector[Sprite] =
    def load(name: String): Image = new Image(getClass.getResourceAsStream(s"/spiderman/$name"))
    def walk(name: String, anchor: Double): Sprite =
      val image = load(name)
      Sprite(image, new Rectangle2D(0, 0, image.getWidth, image.getHeight), 0.205, anchor)
    // The bottom of each crop is the foot baseline.
    Vector(
      Sprite(load("spiderman.jpg"), new Rectangle2D(52, 52, 1094, 1197), 56.0 / 1197, 547),
      walk("paso-izq.png", 148),
      walk("paso-centro.png", 109),
      walk("paso-der.png", 150),
      Sprite(load("subiendo-izq.png"), new Rectangle2D(32, 2, 192, 348), 0.19, 96),
      Sprite(load("subiendo-der.png"), new Rectangle2D(26, 2, 192, 348), 0.19, 96),
      Sprite(load("subiendo-tope.png"), new Rectangle2D(8, 16, 192, 264), 0.19, 96)
    )
  def create(): scalafx.scene.layout.VBox =
    val root = new scalafx.scene.layout.VBox()
    val box = root.delegate
    box.getStyleClass.add("app-pane")
    box.setPadding(new Insets(12))
    box.setSpacing(8)
    val input = new TextField("20 20 20 20")
    input.setPromptText("Distancias positivas separadas por espacios")
    HBox.setHgrow(input, Priority.ALWAYS)
    val run = new Button("Ejecutar")
    run.getStyleClass.add("app-primary")
    val treeButton = new Button("Ver DP")
    treeButton.setDisable(true)
    val inputLabel = new Label("Distancias:")
    val top = new HBox(8, inputLabel, input, run)
    top.getStyleClass.add("app-card")
    top.setAlignment(javafx.geometry.Pos.CENTER_LEFT)
    val result = new Label("Introduce las distancias y pulsa Ejecutar.")
    result.setWrapText(true)
    result.getStyleClass.add("app-section-title")
    val impossibleImage = new ImageView(new Image(getClass.getResourceAsStream("/spiderman/imposible.png")))
    impossibleImage.setPreserveRatio(true)
    impossibleImage.setFitWidth(500)
    impossibleImage.setFitHeight(240)
    impossibleImage.setVisible(false)
    impossibleImage.setManaged(false)
    def clearImpossible(): Unit =
      result.getStyleClass.remove("app-error")
      impossibleImage.setVisible(false)
      impossibleImage.setManaged(false)
    val status = new Label("En el suelo")
    def drawingViewport(drawing: Pane, background: String, alignment: Pos): ScrollPane =
      val layout = new StackPane(drawing)
      layout.setAlignment(alignment)
      layout.setStyle(s"-fx-background-color: $background;")
      val viewport = new ScrollPane(layout)
      viewport.getStyleClass.add("app-viewport")
      viewport.setFitToWidth(true)
      viewport.setFitToHeight(true)
      viewport.setPannable(true)
      viewport

    def drawingSize(drawing: Pane, width: Double, height: Double): Unit =
      drawing.setMinSize(width, height)
      drawing.setPrefSize(width, height)
      drawing.setMaxSize(width, height)

    val scene = new Pane()
    val scroll = drawingViewport(scene, "#e5f4ff", Pos.TOP_LEFT)
    scroll.setPrefViewportHeight(220)
    val treePane = new Pane()
    val treeScroll = drawingViewport(treePane, "#f5f9ff", Pos.CENTER)
    treeScroll.setPrefViewportHeight(260)
    val routePanel = new ResizableViewport(scroll, 180, 110)
    val treePanel = new ResizableViewport(treeScroll, 180, 110)
    scene.getStyleClass.add("spider-route")
    treePane.getStyleClass.add("spider-dp")
    val treeStatus = new Label()
    val treeTitle = new Label("Recorrido de Spider-Man")
    treeTitle.getStyleClass.add("app-section-title")
    treeTitle.setWrapText(true)
    val spacer = new Region()
    HBox.setHgrow(spacer, Priority.ALWAYS)
    val viewHeader = new HBox(8, treeTitle, spacer, treeButton)
    viewHeader.setAlignment(javafx.geometry.Pos.CENTER_LEFT)
    viewHeader.getStyleClass.add("app-card")
    val poses = poseSprites()
    val buildingImage = new Image(getClass.getResourceAsStream("/spiderman/edificio.png"))
    val person = new ImageView
    person.setManaged(false)
    person.setPreserveRatio(true)
    person.setSmooth(false)
    val wallWidth = poses(SpidermanPose.ClimbLeft).crop.getWidth * poses(SpidermanPose.ClimbLeft).scale
    val idle = poses(SpidermanPose.Original)
    val idleWidth = idle.leftReach + idle.rightReach
    val horizontalReach = poses.iterator.map(pose => pose.leftReach.max(pose.rightReach)).max
    val groundY = 225.0
    val sceneHeight = 245.0
    val initial = Frame(35, 0, "Inicio", SpidermanPose.Original)
    var currentFrame = initial
    var lastPose = -1
    var scale = 1.0

    def placePerson(frame: Frame): Unit =
      val sprite = poses(frame.pose)
      if frame.pose != lastPose then
        person.setImage(sprite.image)
        person.setViewport(sprite.crop)
        person.setFitHeight(sprite.height)
        person.setBlendMode(if frame.pose == SpidermanPose.Original then BlendMode.MULTIPLY else BlendMode.SRC_OVER)
        lastPose = frame.pose
      person.setTranslateX(frame.x - sprite.leftReach)
      person.setTranslateY(groundY - frame.height * scale - sprite.height)

    def follow(viewport: ScrollPane, drawing: Pane, x: Double, y: Double): Unit =
      val area = viewport.getViewportBounds
      val extraWidth = drawing.getPrefWidth - area.getWidth
      val extraHeight = drawing.getPrefHeight - area.getHeight
      if extraWidth > 0 && area.getWidth > 0 then
        viewport.setHvalue(((x - area.getWidth / 2) / extraWidth).max(0).min(1))
      if extraHeight > 0 && area.getHeight > 0 then
        viewport.setVvalue(((y - area.getHeight / 2) / extraHeight).max(0).min(1))

    def resetScene(): Unit =
      currentFrame = initial
      scene.getChildren.clear()
      drawingSize(scene, 180, sceneHeight)
      val ground = new Line(0, groundY, 0, groundY)
      ground.endXProperty.bind(scene.prefWidthProperty())
      ground.setStroke(Color.FORESTGREEN)
      ground.setStrokeWidth(7)
      scene.getChildren.addAll(ground, person)
      placePerson(initial)
      scroll.setHvalue(0)
      scroll.setVvalue(1)
    resetScene()
    def keepVisible(value: Double, overflow: Double, low: Double, high: Double, size: Double): Double =
      if overflow <= 0 || size <= 0 then value
      else
        val margin = math.min(18, (size - (high - low)).max(0) / 3)
        val offset = value * overflow
        if low - margin < offset then ((low - margin) / overflow).max(0)
        else if high + margin > offset + size then ((high + margin - size) / overflow).min(1)
        else value

    def followPerson(): Unit =
      val area = scroll.getViewportBounds
      val x = currentFrame.x
      val footY = groundY - currentFrame.height * scale
      val h = keepVisible(scroll.getHvalue, scene.getPrefWidth - area.getWidth,
        x - horizontalReach, x + horizontalReach, area.getWidth)
      val v = keepVisible(scroll.getVvalue, scene.getPrefHeight - area.getHeight,
        footY - 67, footY, area.getHeight)
      if h != scroll.getHvalue then scroll.setHvalue(h)
      if v != scroll.getVvalue then scroll.setVvalue(v)
    scroll.viewportBoundsProperty().addListener((_, previous, area) =>
      if previous == null || previous.getWidth != area.getWidth || previous.getHeight != area.getHeight then followPerson()
    )
    val speed = new PlaybackSpeed
    val routePlayer = new Player[Frame](speed.scheduler(() => 75), frame =>
      currentFrame = frame
      placePerson(frame)
      followPerson()
      val description = frame.description + s" · altura ${math.round(frame.height)} m"
      if status.getText != description then status.setText(description)
    )
    var recorded = Vector.empty[SpidermanSolver.Event]
    var partial = false
    var tree = SpidermanTree.build(Seq.empty)
    var treeReady = false
    var treeFocus = 0
    var positions = Vector.empty[(Double, Double)]
    val circles = scala.collection.mutable.Map.empty[Int, Circle]
    def followNode(): Unit =
      positions.lift(treeFocus).foreach { (x, y) => follow(treeScroll, treePane, x, y) }
    treeScroll.viewportBoundsProperty().addListener((_, _, _) => followNode())
    def drawNode(id: Int): Unit =
      val node = tree.nodes(id)
      val (x, y) = positions(id)
      val circle = new Circle(x, y, 25, Color.LIGHTBLUE)
      circle.setStroke(Color.STEELBLUE)
      val label = new Text(s"${node.stage},${node.height}")
      label.setX(x - label.getLayoutBounds.getWidth / 2)
      label.setY(y + 4)
      treePane.getChildren.addAll(circle, label)
      circles(id) = circle
    val eventPlayer = new Player[SpidermanTree.Step](speed.scheduler(() => 350), step =>
      step match
        case SpidermanTree.Step.Branch(parent, child, move) =>
          val (x1, y1) = positions(parent)
          val (x2, y2) = positions(child)
          val span = math.hypot(x2 - x1, y2 - y1)
          val dx = (x2 - x1) * 25 / span
          val dy = (y2 - y1) * 25 / span
          val edge = new Line(x1 + dx, y1 + dy, x2 - dx, y2 - dy)
          edge.setStroke(Color.SLATEGRAY)
          val label = new Text((x1 + x2) / 2, (y1 + y2) / 2, move.toString)
          treePane.getChildren.addAll(edge, label)
          drawNode(child)
          val node = tree.nodes(child)
          treeStatus.setText(s"$move: etapa ${node.stage}, altura ${node.height} m")
          treeFocus = child
          followNode()
        case SpidermanTree.Step.Improvement(node, peak) =>
          circles.get(node).foreach(_.setFill(Color.LIGHTGREEN))
          treeFocus = node
          followNode()
          val state = tree.nodes(node)
          treeStatus.setText(s"Mejora: etapa ${state.stage}, altura ${state.height}, pico restante $peak m")
    )
    val warning = new Label()
    warning.getStyleClass.add("app-muted")
    warning.setWrapText(true)
    val resultPanel = new javafx.scene.layout.VBox(3)
    resultPanel.getStyleClass.addAll("app-card", "app-result")
    var showingTree = false
    val controls = new PlayerControls(speed,
      () => if showingTree then eventPlayer.play() else routePlayer.play(),
      () => if showingTree then eventPlayer.pause() else routePlayer.pause(),
      () => if showingTree then eventPlayer.next() else routePlayer.next(),
      () => if showingTree then
        treePane.getChildren.clear()
        circles.clear()
        treeFocus = 0
        drawNode(0)
        followNode()
        eventPlayer.load(tree.steps)
        treeStatus.setText("Raíz: etapa 0, altura 0 m")
      else routePlayer.restart())
    javafx.scene.layout.VBox.setVgrow(routePanel, Priority.ALWAYS)
    javafx.scene.layout.VBox.setVgrow(treePanel, Priority.ALWAYS)
    def showRoute(): Unit =
      showingTree = false
      treeButton.setText("Ver DP")
      treeTitle.setText("Recorrido de Spider-Man")
      resultPanel.getChildren.setAll(result, status)
      box.getChildren.setAll(top, viewHeader, routePanel, impossibleImage, controls, resultPanel)
    treeButton.setOnAction(_ =>
      if showingTree then
        eventPlayer.pause()
        showRoute()
      else if recorded.nonEmpty then
        routePlayer.pause()
        showingTree = true
        treeButton.setText("Volver")
        treeTitle.setText("Árbol de la DP · U a la izquierda, D a la derecha")
        resultPanel.getChildren.setAll(result, treeStatus, warning)
        box.getChildren.setAll(top, viewHeader, treePanel, controls, resultPanel)
        if !treeReady then
          prepareTree()
          eventPlayer.play()
    )

    def prepareTree(): Unit =
        tree = SpidermanTree.build(recorded)
        val moves = tree.steps.collect { case SpidermanTree.Step.Branch(_, child, move) => child -> move }.toMap
        val xs = Array.fill(tree.nodes.size)(0.0)
        var leaf = 0
        def place(id: Int): Double =
          val children = tree.nodes(id).children
          val x = if children.isEmpty then
            val value = 60.0 + leaf * 90.0
            leaf += 1
            value
          else if children.size == 1 then
            val childX = place(children.head)
            val childStep = moves(children.head)
            childX + (if childStep == 'U' then 35 else -35)
          else (place(children.head) + place(children.last)) / 2
          xs(id) = x
          x
        place(0)
        val offset = 60.0 - xs.min
        positions = tree.nodes.indices.map(i => (xs(i) + offset, 45.0 + tree.nodes(i).stage * 90.0)).toVector
        drawingSize(treePane, xs.max + offset + 60, tree.nodes.map(_.stage).max * 90.0 + 100)
        treePane.getChildren.clear()
        circles.clear()
        treeFocus = 0
        drawNode(0)
        treeStatus.setText("Raíz: etapa 0, altura 0 m")
        warning.setText(if partial then "Reproducción parcial: se alcanzó el límite de eventos; el resultado es completo." else "Los nodos repetidos representan estados consultados en la memoria.")
        eventPlayer.load(tree.steps)
        treeReady = true
        followNode()
    input.textProperty().addListener((_, _, _) =>
      clearImpossible()
      routePlayer.load(Seq.empty)
      eventPlayer.load(Seq.empty)
      recorded = Vector.empty
      partial = false
      treeReady = false
      showRoute()
      resetScene()
      result.setText("Entrada modificada. Pulsa Ejecutar.")
      status.setText("En el suelo")
      routePanel.setVisible(true)
      routePanel.setManaged(true)
      controls.setActionsDisabled(true)
      treeButton.setDisable(true)
    )
    run.setOnAction(_ =>
      clearImpossible()
      routePlayer.load(Seq.empty)
      eventPlayer.load(Seq.empty)
      recorded = Vector.empty
      partial = false
      treeReady = false
      showRoute()
      resetScene()
      routePanel.setVisible(true)
      routePanel.setManaged(true)
      controls.setActionsDisabled(true)
      treeButton.setDisable(true)
      try
        val tokens = input.getText.trim.split("\\s+").toVector
        if input.getText.trim.isEmpty then throw new IllegalArgumentException("Ingresa al menos una distancia")
        val distances = tokens.map(_.toInt)
        val solution = SpidermanSolver.solve(distances)
        solution match
          case None =>
            recorded = Vector.empty
            result.setText("IMPOSSIBLE: Spider-Man no puede hacer la ruta.")
            result.getStyleClass.add("app-error")
            impossibleImage.setVisible(true)
            impossibleImage.setManaged(true)
            status.setText("")
            routePanel.setVisible(false)
            routePanel.setManaged(false)
            treeButton.setDisable(true)
          case Some(answer) =>
            SpidermanSolver.traceTopDown(distances, e =>
              if recorded.size < 2000 then recorded :+= e else partial = true
            )
            treeButton.setDisable(false)
            controls.setActionsDisabled(false)
            result.setText(s"Ruta: ${answer.directions} · altura mínima del edificio: ${answer.buildingHeight} m")
            scale = 150.0 / answer.peak.max(1)
            var x = 73.0
            var height = 0
            var frames = Vector(initial)

            def drawBuilding(left: Double, width: Double, roofHeight: Int): Unit =
              val building = new ImageView(buildingImage)
              // The walkable surface is the cornice at source row 39. Keep the antenna above it.
              val sourceTop = 7.0
              val sourceRoof = 39.0
              val sourceGround = 227.0
              val renderedHeight = roofHeight * scale * (sourceGround - sourceTop) / (sourceGround - sourceRoof)
              building.setViewport(new Rectangle2D(25, sourceTop, 98, sourceGround - sourceTop))
              building.setFitWidth(width)
              building.setFitHeight(renderedHeight)
              building.setLayoutX(left)
              building.setLayoutY(groundY - renderedHeight)
              scene.getChildren.add(scene.getChildren.size - 1, building)

            def crossTo(center: Double, description: String, roomToWalk: Double => Boolean): Unit =
              val start = frames.last.x
              if start != center then
                val count = math.ceil(math.abs(center - start) / 12).toInt
                var walkFrame = 0
                for j <- 1 to count do
                  val position = SpidermanGeometry.interpolate(start, center, j, count)
                  val pose = if roomToWalk(position) then
                    val walking = SpidermanPose.roof(walkFrame)
                    walkFrame += 1
                    walking
                  else SpidermanPose.ClimbTop
                  frames :+= Frame(position, height, description, pose)

            for ((distance, move), index) <- distances.zip(answer.directions).zipWithIndex do
              val nextMove = answer.directions.lift(index + 1)
              val followsDescent = answer.directions.lift(index - 1).contains('D')
              val start = height
              val target = if move == 'U' then start + distance else start - distance
              val center = if move == 'U' then
                SpidermanGeometry.climbingCenter(x, wallWidth)
              else
                drawBuilding(x, SpidermanGeometry.buildingWidth, height)
                SpidermanGeometry.descendingCenter(x, idleWidth)

              val horizontalStep = if move == 'D' then "cruzar techo"
                else if height == 0 then "acercarse al edificio" else "cruzar descanso"
              crossTo(center, s"Paso ${index + 1}: $horizontalStep", position =>
                if move == 'U' then position + horizontalReach <= x
                else
                  val walkStart = x + (if followsDescent then horizontalReach else 0)
                  position >= walkStart && position <= x + SpidermanGeometry.buildingWidth
              )

              val count = 20
              for j <- 1 to count do
                val h = SpidermanGeometry.interpolate(start, target, j, count)
                val reachesRoof = move == 'U' && nextMove.contains('D') && j == count
                val pose = if move == 'D' then SpidermanPose.Original
                  else if reachesRoof then SpidermanPose.ClimbTop
                  else SpidermanPose.climb(j, count + 1)
                frames :+= Frame(center, h, s"Paso ${index + 1}: $move $distance m", pose)
              height = target
              if move == 'U' && nextMove.contains('D') then
                crossTo(x + wallWidth / 2, s"Paso ${index + 1}: alcanzar tejado", _ => false)
              if move == 'D' then
                x += SpidermanGeometry.buildingWidth
                val gap = SpidermanGeometry.gapAfterDescent(nextMove, idleWidth)
                if gap > 0 && height > 0 then drawBuilding(x, gap, height)
                x += gap
            frames :+= frames.last.copy(description = "Llegada al suelo")
            drawingSize(scene, frames.iterator.map(_.x).max + horizontalReach + 20, sceneHeight)
            routePlayer.load(frames)
            routePlayer.play()
      catch
        case _: NumberFormatException =>
          result.getStyleClass.add("app-error")
          result.setText("Entrada inválida: usa números enteros positivos.")
        case e: IllegalArgumentException =>
          result.getStyleClass.add("app-error")
          result.setText("Entrada inválida: " + e.getMessage)
    )
    showRoute()
    controls.setActionsDisabled(true)
    root
