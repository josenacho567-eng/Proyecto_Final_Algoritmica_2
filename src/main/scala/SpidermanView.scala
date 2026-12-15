import javafx.geometry.Insets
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
    def centeredViewport(drawing: Pane, background: String): ScrollPane =
      val layout = new StackPane(drawing)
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
    val scroll = centeredViewport(scene, "#e5f4ff")
    scroll.setPrefViewportHeight(220)
    val treePane = new Pane()
    val treeScroll = centeredViewport(treePane, "#f5f9ff")
    treeScroll.setPrefViewportHeight(260)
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
    val poses = Vector("spiderman.jpg", "paso-izq.png", "paso-centro.png", "paso-der.png",
      "subiendo-izq.png", "subiendo-der.png", "subiendo-tope.png")
      .map(name => new Image(getClass.getResourceAsStream(s"/spiderman/$name")))
    val buildingImage = new Image(getClass.getResourceAsStream("/spiderman/edificio.png"))
    val person = new ImageView(poses(SpidermanPose.Original))
    person.setFitWidth(34)
    person.setFitHeight(40)
    person.setBlendMode(BlendMode.MULTIPLY)
    val groundY = 185.0
    val sceneHeight = 205.0
    var currentFrame = Frame(20, 0, "Inicio", SpidermanPose.Original)

    def follow(viewport: ScrollPane, drawing: Pane, x: Double, y: Double): Unit =
      val area = viewport.getViewportBounds
      val extraWidth = drawing.getPrefWidth - area.getWidth
      val extraHeight = drawing.getPrefHeight - area.getHeight
      if extraWidth > 0 && area.getWidth > 0 then
        viewport.setHvalue(((x - area.getWidth / 2) / extraWidth).max(0).min(1))
      if extraHeight > 0 && area.getHeight > 0 then
        viewport.setVvalue(((y - area.getHeight / 2) / extraHeight).max(0).min(1))

    def resetScene(): Unit =
      currentFrame = Frame(20, 0, "Inicio", SpidermanPose.Original)
      scene.getChildren.clear()
      drawingSize(scene, 180, sceneHeight)
      val ground = new Line(0, groundY, 0, groundY)
      ground.endXProperty.bind(scene.prefWidthProperty())
      ground.setStroke(Color.FORESTGREEN)
      ground.setStrokeWidth(7)
      scene.getChildren.addAll(ground, person)
      person.setLayoutX(20 - person.getFitWidth / 2)
      person.setLayoutY(groundY - 40)
      person.setImage(poses(SpidermanPose.Original))
      scroll.setHvalue(0)
      scroll.setVvalue(1)
    resetScene()
    var scale = 1.0
    def followPerson(): Unit =
      follow(scroll, scene, currentFrame.x, groundY - 20 - currentFrame.height * scale)
    scroll.viewportBoundsProperty().addListener((_, _, _) => followPerson())
    val speed = new PlaybackSpeed
    val routePlayer = new Player[Frame](speed.scheduler(() => 75), frame =>
      currentFrame = frame
      person.setImage(poses(frame.pose))
      person.setLayoutX(frame.x - person.getFitWidth / 2)
      person.setLayoutY(groundY - 40 - frame.height * scale)
      followPerson()
      status.setText(frame.description + s" · altura ${math.round(frame.height)} m")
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
    javafx.scene.layout.VBox.setVgrow(scroll, Priority.ALWAYS)
    javafx.scene.layout.VBox.setVgrow(treeScroll, Priority.ALWAYS)
    def showRoute(): Unit =
      showingTree = false
      treeButton.setText("Ver DP")
      treeTitle.setText("Recorrido de Spider-Man")
      resultPanel.getChildren.setAll(result, status)
      box.getChildren.setAll(top, viewHeader, scroll, impossibleImage, controls, resultPanel)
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
        box.getChildren.setAll(top, viewHeader, treeScroll, controls, resultPanel)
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
      scroll.setVisible(true)
      scroll.setManaged(true)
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
      scroll.setVisible(true)
      scroll.setManaged(true)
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
            scroll.setVisible(false)
            scroll.setManaged(false)
            treeButton.setDisable(true)
          case Some(answer) =>
            SpidermanSolver.traceTopDown(distances, e =>
              if recorded.size < 2000 then recorded :+= e else partial = true
            )
            treeButton.setDisable(false)
            controls.setActionsDisabled(false)
            result.setText(s"Ruta: ${answer.directions} · altura mínima del edificio: ${answer.buildingHeight} m")
            scale = 150.0 / answer.peak.max(1)
            var x = 25.0
            var height = 0
            val personWidth = person.getFitWidth
            var frames = Vector(Frame(20.0, 0, "Inicio", SpidermanPose.Original))

            def drawBuilding(left: Double, width: Double, roofHeight: Int): Unit =
              val building = new ImageView(buildingImage)
              // Crop transparent margins so the sprite's roof meets the route.
              building.setViewport(new Rectangle2D(21, 7, 103, 220))
              building.setFitWidth(width)
              building.setFitHeight(roofHeight * scale)
              building.setLayoutX(left)
              building.setLayoutY(groundY - roofHeight * scale)
              scene.getChildren.add(scene.getChildren.size - 1, building)

            def crossTo(center: Double, description: String): Unit =
              val start = frames.last.x
              if start != center then
                val count = math.ceil(math.abs(center - start) / 10).toInt
                for j <- 1 to count do
                  val position = SpidermanGeometry.interpolate(start, center, j, count)
                  frames :+= Frame(position, height, description, SpidermanPose.roof(j - 1))

            for ((distance, move), index) <- distances.zip(answer.directions).zipWithIndex do
              val nextMove = answer.directions.lift(index + 1)
              val start = height
              val target = if move == 'U' then start + distance else start - distance
              val center = if move == 'U' then
                SpidermanGeometry.climbingCenter(x, personWidth)
              else
                drawBuilding(x, SpidermanGeometry.buildingWidth, height)
                SpidermanGeometry.descendingCenter(x, personWidth)

              val horizontalStep = if move == 'D' then "cruzar techo"
                else if height == 0 then "acercarse al edificio" else "cruzar descanso"
              crossTo(center, s"Paso ${index + 1}: $horizontalStep")

              val count = 20
              for j <- 1 to count do
                val h = SpidermanGeometry.interpolate(start, target, j, count)
                val reachesRoof = move == 'U' && nextMove.contains('D') && j == count
                val pose = if reachesRoof then SpidermanPose.ClimbTop
                  else if target == 0 && j == count then SpidermanPose.Original
                  else SpidermanPose.climb(j, count + 1)
                frames :+= Frame(center, h, s"Paso ${index + 1}: $move $distance m", pose)
              height = target
              if move == 'D' then
                x += SpidermanGeometry.buildingWidth
                val gap = SpidermanGeometry.gapAfterDescent(nextMove, personWidth)
                if gap > 0 && height > 0 then drawBuilding(x, gap, height)
                x += gap
            frames :+= frames.last.copy(pose = SpidermanPose.Original)
            drawingSize(scene, frames.iterator.map(_.x).max + personWidth / 2 + 20, sceneHeight)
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
