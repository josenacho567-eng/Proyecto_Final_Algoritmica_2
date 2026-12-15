class MovieCollectionSuite extends munit.FunSuite:
  private def naiveSolve(movieCount: Int, requests: Seq[Int]): Vector[Int] =
    var stack = (1 to movieCount).toVector
    requests.toVector.map: movie =>
      val above = stack.indexOf(movie)
      stack = movie +: (stack.take(above) ++ stack.drop(above + 1))
      above

  test("ejemplos del PDF: 3 películas [3, 1, 1] y 5 películas [4, 4, 5]"):
    assertEquals(MovieCollectionSolver.solve(3, Seq(3, 1, 1)), Vector(2, 1, 0))
    assertEquals(MovieCollectionSolver.solve(5, Seq(4, 4, 5)), Vector(3, 0, 4))

  test("película solicitada varias veces"):
    val requests = Seq(3, 3, 2, 3, 2, 3)
    assertEquals(
      MovieCollectionSolver.solve(4, requests),
      Vector(2, 0, 2, 1, 1, 1)
    )

  test("consulta a la película que ya está arriba"):
    assertEquals(MovieCollectionSolver.solve(4, Seq(1)), Vector(0))
    assertEquals(MovieCollectionSolver.solve(4, Seq(1, 1, 4, 4)), Vector(0, 0, 3, 0))

  test("una película que ya está arriba no ocupa una posición nueva"):
    val result = MovieTrace.solveWithTrace(4, Seq(1, 1, 4, 4))
    val state = new MovieReplayState
    result.events.foreach(state.applyEvent)
    assertEquals(result.counts, Vector(0, 0, 3, 0))
    assertEquals(state.moviePos(4), 4)
    assertEquals(state.nextTop, 3)
    assertEquals(result.events.count(_.isInstanceOf[MovieTraceEvent.RemoveFromOldPos]), 1)
    assertEquals(result.events.count(_.isInstanceOf[MovieTraceEvent.PlaceAtNewTop]), 1)

  test("una sola película y sin solicitudes"):
    assertEquals(MovieCollectionSolver.solve(1, Seq(1, 1, 1)), Vector(0, 0, 0))
    assertEquals(MovieCollectionSolver.solve(5, Seq.empty), Vector.empty)

  test("coincide con simulación directa en múltiples secuencias"):
    val cases = Seq(
      (6, Seq(6, 5, 4, 3, 2, 1)),
      (6, Seq(1, 2, 3, 4, 5, 6, 1, 6)),
      (7, Seq(4, 2, 7, 4, 1, 7, 5, 2, 4))
    )
    for (m, reqs) <- cases do
      assertEquals(MovieCollectionSolver.solve(m, reqs), naiveSolve(m, reqs))

  test("caso grande con restricciones máximas del enunciado (m = 100000, r = 100000)"):
    val m = 100_000
    val requests = (1 to m).reverse
    val result = MovieCollectionSolver.solve(m, requests)
    assertEquals(result.size, m)
    assertEquals(result.head, m - 1)
    assertEquals(result.last, m - 1)

  test("valida entradas fuera de rango"):
    intercept[IllegalArgumentException]:
      MovieCollectionSolver.solve(0, Seq(1))
    intercept[IllegalArgumentException]:
      MovieCollectionSolver.solve(3, Seq(0))
    intercept[IllegalArgumentException]:
      MovieCollectionSolver.solve(3, Seq(4))

  test("traza incremental registra índices visitados, conteo antes de mover y actualizaciones BIT"):
    val res = MovieTrace.solveWithTrace(3, Seq(3, 1, 1))
    assertEquals(res.counts, Vector(2, 1, 0))
    assertEquals(res.isPartialTrace, false)
    assertEquals(res.tracedRequests, 3)

    val state = new MovieReplayState
    res.events.foreach(state.applyEvent)
    assertEquals(state.emittedCounts, Vector(2, 1, 0))
    // The last request already finds movie 1 on top, so it remains in slot 2.
    assertEquals(state.moviePos(1), 2)
    assertEquals(state.moviePos(3), 3)
    assertEquals(state.moviePos(2), 5)

    // Verify first request (movie 3 at pos 6) visits BIT[5] and BIT[4], and emits QueryResult before RemoveFromOldPos
    val req1Events = res.events.collect {
      case e: MovieTraceEvent.QueryStart if e.requestIndex == 1       => e
      case e: MovieTraceEvent.QueryVisit if e.requestIndex == 1       => e
      case e: MovieTraceEvent.QueryResult if e.requestIndex == 1      => e
      case e: MovieTraceEvent.RemoveFromOldPos if e.requestIndex == 1 => e
      case e: MovieTraceEvent.PlaceAtNewTop if e.requestIndex == 1    => e
    }
    val visitedIndices = req1Events.collect { case v: MovieTraceEvent.QueryVisit => v.visitedIndex }
    assertEquals(visitedIndices, Vector(5, 4))
    val resultIdx = req1Events.indexWhere(_.isInstanceOf[MovieTraceEvent.QueryResult])
    val removeIdx = req1Events.indexWhere(_.isInstanceOf[MovieTraceEvent.RemoveFromOldPos])
    val placeIdx = req1Events.indexWhere(_.isInstanceOf[MovieTraceEvent.PlaceAtNewTop])
    assert(resultIdx < removeIdx && removeIdx < placeIdx)

  test("casos grandes limitan la traza, marcan reproducción parcial y entregan todos los conteos"):
    val m = 100_000
    val r = 100_000
    val requests = (1 to r).reverse
    val res = MovieTrace.solveWithTrace(m, requests)
    assertEquals(res.isPartialTrace, true)
    assert(res.tracedRequests == MovieTrace.DefaultMaxTracedRequests)
    assert(res.events.size <= MovieTrace.DefaultMaxEvents + 25)
    assertEquals(res.counts.size, r)
    assertEquals(res.counts.head, m - 1)
    assertEquals(res.counts.last, m - 1)

  test("cambiar la entrada durante la reproducción cancela la ejecución anterior y reinicia"):
    final class FakeScheduler extends Scheduler:
      var callbacks = Vector.empty[() => Unit]
      var cancellations = 0
      def schedule(callback: () => Unit): () => Unit =
        callbacks :+= callback
        () => cancellations += 1
      def fireLast(): Unit = callbacks.last()

    val clock = new FakeScheduler
    val state = new MovieReplayState
    val player = new Player[MovieTraceEvent](clock, state.applyEvent)

    val first = MovieTrace.solveWithTrace(3, Seq(3, 1, 1))
    player.load(first.events)
    player.play()
    clock.fireLast() // advance one step mid-playback
    val staleCallback = clock.callbacks.last

    // Load new input mid-playback
    val second = MovieTrace.solveWithTrace(5, Seq(4, 4, 5))
    player.load(second.events)
    player.restart()
    staleCallback() // must be ignored

    assertEquals(state.movieCount, 5)
    assertEquals(state.emittedCounts, Vector.empty)
    assert(clock.cancellations >= 1)

    player.play()
    var guard = 0
    while state.emittedCounts.size < 3 && guard < 100 do
      clock.fireLast()
      guard += 1
    assertEquals(state.emittedCounts, Vector(3, 0, 4))

  test("parseo de entradas y recurso CSS en classpath"):
    assertEquals(MovieInput.parseMovieCount(" 5 "), Right(5))
    assert(MovieInput.parseMovieCount("0").isLeft)
    assertEquals(MovieInput.parseRequests("3, 1  1\n2", 3), Right(Vector(3, 1, 1, 2)))
    assert(MovieInput.parseRequests("4", 3).isLeft)
    assert(getClass.getResource("/movie-collection/theme.css") != null)

  test("parseo de cantidad de películas y secuencia de solicitudes"):
    assertEquals(MovieInput.parseMovieCount(" 5 "), Right(5))
    assert(MovieInput.parseMovieCount("").isLeft)
    assert(MovieInput.parseMovieCount("0").isLeft)
    assert(MovieInput.parseMovieCount("abc").isLeft)

    assertEquals(MovieInput.parseRequests("3, 1;\n 2 3", 3), Right(Vector(3, 1, 2, 3)))
    assertEquals(MovieInput.parseRequests("   ", 3), Right(Vector.empty))
    assert(MovieInput.parseRequests("1 4", 3).isLeft)
    assert(MovieInput.parseRequests("1 x", 3).isLeft)

  test("traza incremental reconstruye pila, Fenwick Tree y conteos sin copiar la pila"):
    val m = 4
    val reqs = Seq(3, 1, 4, 3)
    val result = MovieTrace.solveWithTrace(m, reqs)
    assert(!result.isPartialTrace)
    assertEquals(result.tracedRequests, reqs.size)
    assertEquals(result.counts, naiveSolve(m, reqs))

    val state = new MovieReplayState
    result.events.foreach(state.applyEvent)

    assertEquals(state.emittedCounts, result.counts)
    val stackMovies = (1 to state.totalSlots).flatMap { slot =>
      val movie = state.slotMovie(slot)
      if movie > 0 then Some(movie) else None
    }.toVector
    assertEquals(stackMovies, Vector(3, 4, 1, 2))
    for movie <- 1 to m do
      assertEquals(state.slotMovie(state.moviePos(movie)), movie)

    val expectedBit = FenwickTree(state.totalSlots)
    for slot <- 1 to state.totalSlots if state.slotMovie(slot) > 0 do
      expectedBit.actualizar(slot, 1)
    val expectedNodes = Vector.tabulate(state.totalSlots + 1) { index =>
      if index == 0 then 0
      else expectedBit.consulta(index) - expectedBit.consulta(index - (index & -index))
    }
    assertEquals(state.bitTree.toVector, expectedNodes)

    val visitEvents = result.events.collect { case e: MovieTraceEvent.QueryVisit => e }
    assert(visitEvents.nonEmpty)
    val removeEvents = result.events.collect { case e: MovieTraceEvent.RemoveFromOldPos => e }
    val placeEvents = result.events.collect { case e: MovieTraceEvent.PlaceAtNewTop => e }
    assertEquals(removeEvents.size, reqs.size)
    assertEquals(placeEvents.size, reqs.size)
    assert(removeEvents.forall(_.bitDeltas.size <= 5))
    assert(placeEvents.forall(_.bitDeltas.size <= 5))

  test("limita el registro en casos grandes, marca reproducción parcial y entrega todos los conteos"):
    val m = 100_000
    val reqs = (1 to m).reverse
    val result = MovieTrace.solveWithTrace(m, reqs)

    assert(result.isPartialTrace)
    assert(result.tracedRequests < reqs.size)
    assert(result.tracedRequests <= MovieTrace.DefaultMaxTracedRequests)
    assert(result.events.size <= MovieTrace.DefaultMaxEvents + 25)
    assertEquals(result.counts.size, reqs.size)
    assertEquals(result.counts, MovieCollectionSolver.solve(m, reqs))

    val state = new MovieReplayState
    result.events.foreach(state.applyEvent)
    assertEquals(state.emittedCounts, result.counts.take(result.tracedRequests))

  test("entrada nueva en Player[MovieTraceEvent] cancela y reinicia la animación"):
    final class FakeScheduler extends Scheduler:
      var callbacks = Vector.empty[() => Unit]
      var cancellations = 0
      def schedule(callback: () => Unit): () => Unit =
        callbacks :+= callback
        () => cancellations += 1
      def fireLast(): Unit = callbacks.last()

    val clock = new FakeScheduler
    val state = new MovieReplayState
    val player = new Player[MovieTraceEvent](clock, state.applyEvent)

    val first = MovieTrace.solveWithTrace(3, Seq(3, 1, 1))
    player.load(first.events)
    player.restart()
    assertEquals(state.movieCount, 3)
    assertEquals(state.emittedCounts, Vector.empty)

    player.play()
    clock.fireLast()
    clock.fireLast()
    val staleCallback = clock.callbacks.last

    val second = MovieTrace.solveWithTrace(5, Seq(4, 4, 5))
    player.load(second.events)
    player.restart()
    staleCallback()

    assertEquals(state.movieCount, 5)
    assertEquals(state.requestCount, 3)
    assertEquals(state.emittedCounts, Vector.empty)
    assertEquals(state.highlightedQueryIndices, Set.empty)
    assertEquals(state.highlightedUpdateIndices, Set.empty)
    assert(clock.cancellations >= 1)

    player.play()
    while clock.callbacks.nonEmpty && state.emittedCounts.size < 3 do
      val prevSize = clock.callbacks.size
      clock.fireLast()
      if clock.callbacks.size == prevSize && state.emittedCounts.size < 3 then
        fail("El reproductor dejó de programar eventos antes de completar la segunda traza")
    assertEquals(state.emittedCounts, Vector(3, 0, 4))
