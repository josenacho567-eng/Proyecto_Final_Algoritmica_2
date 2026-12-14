import javafx.animation.PauseTransition
import javafx.geometry.Insets
import javafx.geometry.Rectangle2D
import javafx.scene.control.{Button, Label, ScrollPane, TextField}
import javafx.scene.image.{Image, ImageView}
import javafx.scene.layout.{HBox, Pane, Priority, Region}
import javafx.scene.paint.Color
import javafx.scene.effect.BlendMode
import javafx.scene.shape.{Circle, Line}
import javafx.scene.text.Text
import javafx.util.Duration

object SpidermanView:
  private case class Frame(x: Double, height: Double, description: String, pose: Int)
  private def scheduler(seconds: Double): Scheduler = new Scheduler:
    def schedule(callback: () => Unit): () => Unit =
      val timer = new PauseTransition(Duration.seconds(seconds))
      timer.setOnFinished(_ => callback())
      timer.play()
      () => timer.stop()

  def create(): scalafx.scene.layout.VBox =
    val root = new scalafx.scene.layout.VBox()
    val box = root.delegate
    box.getStyleClass.add("app-pane")
    box.setPadding(new Insets(14))
    box.setSpacing(8)
    val input = new TextField("20 20 20 20")
    input.setPromptText("Distancias positivas separadas por espacios")
    HBox.setHgrow(input, Priority.ALWAYS)
    val run = new Button("Ejecutar")
    run.getStyleClass.add("app-primary")
    val treeButton = new Button("Ver DP")
    treeButton.setDisable(true)
    val inputLabel = new Label("Distancias:")
    val top = new HBox(8, inputLabel, input, run, treeButton)
    top.getStyleClass.add("app-card")
    top.setAlignment(javafx.geometry.Pos.CENTER_LEFT)
    val result = new Label("Introduce las distancias y pulsa Ejecutar.")
    val impossibleImage = new ImageView(new Image(getClass.getResourceAsStream("/spiderman/imposible.png")))
    impossibleImage.setPreserveRatio(true)
    impossibleImage.setFitWidth(500)
    impossibleImage.setFitHeight(240)
    impossibleImage.setVisible(false)
    impossibleImage.setManaged(false)
    def clearImpossible(): Unit =
      result.setStyle("")
      impossibleImage.setVisible(false)
      impossibleImage.setManaged(false)
    val status = new Label("En el suelo")
    val scene = new Pane()
    scene.setPrefSize(700, 215)
    scene.setStyle("-fx-background-color: #e5f4ff;")
    val scroll = new ScrollPane(scene)
    scroll.getStyleClass.add("app-viewport")
    scroll.setFitToHeight(true)
    scroll.setPrefViewportHeight(220)
    val treePane = new Pane()
    treePane.setStyle("-fx-background-color: #f5f9ff;")
    val treeScroll = new ScrollPane(treePane)
    treeScroll.getStyleClass.add("app-viewport")
    treeScroll.setPannable(true)
    treeScroll.setPrefViewportHeight(260)
    val treeStatus = new Label()
    val treeTitle = new Label("Árbol de la DP: U a la izquierda, D a la derecha")
    val spacer = new Region()
    HBox.setHgrow(spacer, Priority.ALWAYS)
    val poses = Vector("spiderman.jpg", "paso-izq.png", "paso-centro.png", "paso-der.png",
      "subiendo-izq.png", "subiendo-der.png", "subiendo-tope.png")
      .map(name => new Image(getClass.getResourceAsStream(s"/spiderman/$name")))
    val buildingImage = new Image(getClass.getResourceAsStream("/spiderman/edificio.png"))
    val person = new ImageView(poses(SpidermanPose.Original))
    person.setFitWidth(34)
    person.setFitHeight(40)
    person.setBlendMode(BlendMode.MULTIPLY)
    val groundY = 185.0
    def resetScene(width: Double): Unit =
      scene.getChildren.clear()
      scene.setPrefWidth(width)
      val ground = new Line(0, groundY, width, groundY)
      ground.setStroke(Color.FORESTGREEN)
      ground.setStrokeWidth(7)
      scene.getChildren.addAll(ground, person)
      person.setLayoutX(20 - person.getFitWidth / 2)
      person.setLayoutY(groundY - 40)
      person.setImage(poses(SpidermanPose.Original))
    resetScene(700)
    var scale = 1.0
    val routePlayer = new Player[Frame](scheduler(0.075), frame =>
      person.setImage(poses(frame.pose))
      person.setLayoutX(frame.x - person.getFitWidth / 2)
      person.setLayoutY(groundY - 40 - frame.height * scale)
      val overflow = scene.getPrefWidth - scroll.getViewportBounds.getWidth
      if overflow > 0 then scroll.setHvalue(((frame.x - 100) / overflow).max(0).min(1))
      status.setText(frame.description + s" · altura ${math.round(frame.height)} m")
    )
    var recorded = Vector.empty[SpidermanSolver.Event]
    var partial = false
    var tree = SpidermanTree.build(Seq.empty)
    var positions = Vector.empty[(Double, Double)]
    val circles = scala.collection.mutable.Map.empty[Int, Circle]
    def drawNode(id: Int): Unit =
      val node = tree.nodes(id)
      val (x, y) = positions(id)
      val circle = new Circle(x, y, 25, Color.LIGHTBLUE)
      circle.setStroke(Color.STEELBLUE)
      val label = new Text(x - 17, y + 4, s"${node.stage},${node.height}")
      treePane.getChildren.addAll(circle, label)
      circles(id) = circle
    val eventPlayer = new Player[SpidermanTree.Step](scheduler(0.35), step =>
      step match
        case SpidermanTree.Step.Branch(parent, child, move) =>
          val (x1, y1) = positions(parent)
          val (x2, y2) = positions(child)
          val edge = new Line(x1, y1 + 25, x2, y2 - 25)
          edge.setStroke(Color.SLATEGRAY)
          val label = new Text((x1 + x2) / 2, (y1 + y2) / 2, move.toString)
          treePane.getChildren.addAll(edge, label)
          drawNode(child)
          val node = tree.nodes(child)
          treeStatus.setText(s"$move: etapa ${node.stage}, altura ${node.height} m")
          val dx = treePane.getPrefWidth - treeScroll.getViewportBounds.getWidth
          val dy = treePane.getPrefHeight - treeScroll.getViewportBounds.getHeight
          if dx > 0 then treeScroll.setHvalue(((x2 - treeScroll.getViewportBounds.getWidth / 2) / dx).max(0).min(1))
          if dy > 0 then treeScroll.setVvalue(((y2 - 80) / dy).max(0).min(1))
        case SpidermanTree.Step.Improvement(node, peak) =>
          circles.get(node).foreach(_.setFill(Color.LIGHTGREEN))
          val state = tree.nodes(node)
          treeStatus.setText(s"Mejora: etapa ${state.stage}, altura ${state.height}, pico restante $peak m")
    )
    def button(label: String)(f: => Unit): Button =
      val b = new Button(label)
      b.setOnAction(_ => f)
      b
    val controls = new HBox(6,
      button("Reproducir")(routePlayer.play()), button("Pausar") {
        routePlayer.pause()
        person.setImage(poses(SpidermanPose.Original))
      },
      button("Siguiente")(routePlayer.next()), button("Reiniciar")(routePlayer.restart()))
    controls.getStyleClass.add("app-card")
    val warning = new Label()
    val treeControls = new HBox(6,
      button("Reproducir")(eventPlayer.play()), button("Pausar")(eventPlayer.pause()),
      button("Siguiente")(eventPlayer.next()), button("Reiniciar") {
        treePane.getChildren.clear()
        circles.clear()
        drawNode(0)
        eventPlayer.load(tree.steps)
        treeStatus.setText("Raíz: etapa 0, altura 0 m")
      })
    treeControls.getStyleClass.add("app-card")
    var showingTree = false
    treeButton.setOnAction(_ =>
      if showingTree then
        eventPlayer.pause()
        showingTree = false
        treeButton.setText("Ver DP")
        top.getChildren.setAll(inputLabel, input, run, treeButton)
        box.getChildren.setAll(top, result, status, scroll, controls, impossibleImage)
      else if recorded.nonEmpty then
        routePlayer.pause()
        showingTree = true
        treeButton.setText("Volver")
        top.getChildren.setAll(treeTitle, spacer, treeButton)
        tree = SpidermanTree.build(recorded)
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
            val childStep = tree.steps.collectFirst { case SpidermanTree.Step.Branch(`id`, child, move) if child == children.head => move }.get
            childX + (if childStep == 'U' then 35 else -35)
          else (place(children.head) + place(children.last)) / 2
          xs(id) = x
          x
        place(0)
        val offset = 60.0 - xs.min
        positions = tree.nodes.indices.map(i => (xs(i) + offset, 45.0 + tree.nodes(i).stage * 90.0)).toVector
        treePane.setPrefSize((xs.max + offset + 60).max(700), (tree.nodes.map(_.stage).max * 90.0 + 100).max(260))
        treePane.getChildren.clear()
        circles.clear()
        drawNode(0)
        treeStatus.setText("Raíz: etapa 0, altura 0 m")
        warning.setText(if partial then "Reproducción parcial: se alcanzó el límite de eventos; el resultado es completo." else "Los nodos repetidos representan estados consultados en la memoria.")
        box.getChildren.setAll(top, warning, treeStatus, treeScroll, treeControls)
        eventPlayer.load(tree.steps)
        eventPlayer.play()
    )
    input.textProperty().addListener((_, _, _) =>
      clearImpossible()
      routePlayer.load(Seq.empty)
      eventPlayer.load(Seq.empty)
      recorded = Vector.empty
      partial = false
      resetScene(700)
      result.setText("Entrada modificada. Pulsa Ejecutar.")
      status.setText("En el suelo")
      scroll.setVisible(true)
      scroll.setManaged(true)
      controls.setVisible(true)
      controls.setManaged(true)
      treeButton.setDisable(true)
    )
    run.setOnAction(_ =>
      clearImpossible()
      routePlayer.load(Seq.empty)
      eventPlayer.load(Seq.empty)
      recorded = Vector.empty
      partial = false
      resetScene(700)
      scroll.setVisible(true)
      scroll.setManaged(true)
      controls.setVisible(true)
      controls.setManaged(true)
      treeButton.setDisable(true)
      try
        val tokens = input.getText.trim.split("\\s+").toVector
        if input.getText.trim.isEmpty then throw new IllegalArgumentException("Ingresa al menos una distancia")
        val distances = tokens.map(_.toInt)
        val solution = SpidermanSolver.solve(distances)
        solution match
          case None =>
            recorded = Vector.empty
            result.setText("IMPOSSIBLE: Spiderman no puede hacer la ruta.")
            result.setStyle("-fx-text-fill: red; -fx-font-weight: bold;")
            impossibleImage.setVisible(true)
            impossibleImage.setManaged(true)
            status.setText("")
            scroll.setVisible(false)
            scroll.setManaged(false)
            controls.setVisible(false)
            controls.setManaged(false)
            treeButton.setDisable(true)
          case Some(answer) =>
            SpidermanSolver.traceTopDown(distances, e =>
              if recorded.size < 2000 then recorded :+= e else partial = true
            )
            treeButton.setDisable(false)
            result.setText(s"Ruta: ${answer.directions} · altura mínima del edificio: ${answer.buildingHeight} m")
            scale = 150.0 / answer.peak.max(1)
            val width = (distances.size * 165 + 80).max(700).toDouble
            resetScene(width)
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
            routePlayer.load(frames)
            routePlayer.play()
      catch
        case _: NumberFormatException => result.setText("Entrada inválida: usa números enteros positivos.")
        case e: IllegalArgumentException => result.setText("Entrada inválida: " + e.getMessage)
    )
    box.getChildren.addAll(top, result, status, scroll, controls, impossibleImage)
    root
