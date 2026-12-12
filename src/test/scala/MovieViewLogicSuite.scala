class MovieViewLogicSuite extends munit.FunSuite:
  test("MovieStage.slotY calcula coordenadas Y monotónicas con paso constante"):
    val y1 = MovieStage.slotY(1)
    val y2 = MovieStage.slotY(2)
    val y5 = MovieStage.slotY(5)
    assertEquals(y1, MovieStage.TopPadding)
    assertEquals(y2 - y1, MovieStage.SlotStride)
    assertEquals(y5 - y1, 4 * MovieStage.SlotStride)

  test("MovieStage.slotIndicesToShow acota la ventana en casos grandes y maneja r = 0"):
    val emptyReqState = new MovieReplayState
    emptyReqState.applyEvent(MovieTraceEvent.Initial(1, 0))
    assertEquals(MovieStage.slotIndicesToShow(emptyReqState), Vector(1))

    val largeState = new MovieReplayState
    largeState.applyEvent(MovieTraceEvent.Initial(100_000, 100_000))
    val visible = MovieStage.slotIndicesToShow(largeState)
    assert(visible.size <= MovieStage.MaxFullRenderSlots)
    assert(visible.contains(1))
    assert(visible.contains(100_000))

  test("MovieFenwickView.rangeFor y levelFor calculan el rango (i - (i & -i), i] y su nivel"):
    assertEquals(MovieFenwickView.rangeFor(1), (1, 1))
    assertEquals(MovieFenwickView.levelFor(1), 0)

    assertEquals(MovieFenwickView.rangeFor(4), (1, 4))
    assertEquals(MovieFenwickView.levelFor(4), 2)

    assertEquals(MovieFenwickView.rangeFor(6), (5, 6))
    assertEquals(MovieFenwickView.levelFor(6), 1)

    assertEquals(MovieFenwickView.rangeFor(8), (1, 8))
    assertEquals(MovieFenwickView.levelFor(8), 3)

  test("MovieFenwickView.fenwickIndicesToShow acota los índices en m = 100000, r = 100000"):
    val largeState = new MovieReplayState
    largeState.applyEvent(MovieTraceEvent.Initial(100_000, 100_000))
    val visible = MovieFenwickView.fenwickIndicesToShow(largeState)
    assert(visible.size <= MovieFenwickView.MaxFullRenderSlots)
    assertEquals(visible.head, 1)

  test("MovieTiming.durationFor devuelve las duraciones fijas esperadas por evento"):
    assertEquals(MovieTiming.durationFor(MovieTraceEvent.Initial(3, 3)), MovieTiming.InitialMs)
    assertEquals(MovieTiming.durationFor(MovieTraceEvent.QueryStart(1, 3, 6, 5)), MovieTiming.QueryStartMs)
    assertEquals(MovieTiming.durationFor(MovieTraceEvent.QueryVisit(1, 3, 5, 1, 1)), MovieTiming.QueryVisitMs)
    assertEquals(MovieTiming.durationFor(MovieTraceEvent.QueryResult(1, 3, 6, 2)), MovieTiming.QueryResultMs)
    assertEquals(
      MovieTiming.durationFor(MovieTraceEvent.RemoveFromOldPos(1, 3, 6, Vector((6, 0)))),
      MovieTiming.RemoveFromOldPosMs
    )
    assertEquals(
      MovieTiming.durationFor(MovieTraceEvent.PlaceAtNewTop(1, 3, 6, 3, 2, Vector((3, 1)))),
      MovieTiming.PlaceAtNewTopMs
    )
    assertEquals(MovieTiming.PauseAfterEventMs, 150.0)
