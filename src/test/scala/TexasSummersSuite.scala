class TexasSummersSuite extends munit.FunSuite:
  import TexasSummers.{Point, solve}

  test("ejemplo 1 del PDF"):
    val shade = Vector(Point(1, 1), Point(2, -2), Point(5, -1))
    val result = solve(shade, Point(0, 0), Point(9, 0))
    assertEquals(result.output, "1\n2")
    assertEquals(result.cost, BigInt(35))
    assertEquals(TexasInput.run(Iterator("3", "1 1", "2 -2", "5 -1", "0 0", "9 0")), "1\n2")

  test("ejemplo 2 del PDF: cualquier ruta válida de costo 20"):
    val shade = Vector(Point(8, 2), Point(4, 0), Point(8, 0), Point(4, -1),
      Point(7, -1), Point(6, -2))
    val dormitory = Point(2, 1)
    val classroom = Point(9, 2)
    val result = solve(shade, dormitory, classroom)
    val indices = result.output.linesIterator.map(_.toInt).toList
    assert(indices.forall(shade.indices.contains))
    assertEquals(indices.distinct, indices)
    val route = dormitory :: indices.map(shade.apply) ::: List(classroom)
    val actualCost = route.zip(route.tail).map: (from, to) =>
      (from.x - to.x).pow(2) + (from.y - to.y).pow(2)
    assertEquals(actualCost.sum, BigInt(20))
    assertEquals(result.cost, BigInt(20))

  test("ejemplo 3 del PDF: ruta directa"):
    val result = solve(Vector(Point(-5, -5)), Point(0, 0), Point(10, 10))
    assertEquals(result.output, "-")
    assertEquals(result.cost, BigInt(200))

  test("cero puntos de sombra"):
    val result = solve(Vector.empty, Point(1, -2), Point(-2, 2))
    assertEquals(result.output, "-")
    assertEquals(result.cost, BigInt(25))

  test("el conjunto ordenado desempata por índice de sombra"):
    val shade = Vector(Point(2, 1), Point(2, -1))
    val result = solve(shade, Point(0, 0), Point(4, 0))
    assertEquals(result.shadeIndices, List(0))
    assertEquals(result.cost, BigInt(10))

  test("el costo cuadrático favorece el tramo directo del caso de revisión"):
    val result = solve(Vector(Point(1, 2)), Point(0, 0), Point(4, 0))
    assertEquals(result.output, "-")
    assertEquals(result.cost, BigInt(16))

  test("restas, cuadrados y costos acumulados pueden superar Long"):
    val low = BigInt(Long.MinValue)
    val high = BigInt(Long.MaxValue)
    val result = solve(Vector(Point(0, 0)), Point(low, low), Point(high, high))
    assertEquals(result.output, "0")
    assertEquals(result.cost, BigInt("340282366920938463426481119284349108226"))

  test("la traza incluye el costo anterior, el tramo y el nuevo acumulado"):
    import TexasSummers.Campus
    import TexasTrace.Event
    val campus = Campus(Vector(Point(2, 0)), Point(0, 0), Point(4, 0))
    val trace = TexasTrace.trace(campus, 6)
    assert(!trace.partial)
    assertEquals(trace.events, Vector(
      Event.Settled(1, 0),
      Event.Evaluated(1, 0, None, 4, 4, true),
      Event.Evaluated(1, 2, None, 16, 16, true),
      Event.Settled(0, 4),
      Event.Evaluated(0, 2, Some(BigInt(16)), 4, 8, true),
      Event.Settled(2, 8)
    ))
    val limited = TexasTrace.trace(campus, 2)
    assert(limited.partial)
    assertEquals(limited.events, trace.events.take(2))
    assertEquals(limited.result, trace.result)

  test("la traza vacía conserva la respuesta completa del solver"):
    val campus = TexasSummers.Campus(Vector(Point(2, 0)), Point(0, 0), Point(4, 0))
    val trace = TexasTrace.trace(campus, 0)
    assertEquals(trace.result, solve(campus.shade, campus.dormitory, campus.classroom))
    assertEquals(trace.events, Vector.empty)
    assert(trace.partial)

  test("el editor valida coordenadas y el plan usa la ruta calculada"):
    assertEquals(TexasInput.validateField("3\n1 1\n2 -2\n5 -1\n0 0\n9 0").map(_.shade.size), Right(3))
    assert(TexasInput.validateField("1\n0 0\n0 0").isLeft)
    val campus = TexasSummers.Campus(Vector(Point(2, 0)), Point(0, 0), Point(4, 0))
    val trace = TexasTrace.trace(campus, 6)
    val plan = TexasPlayback.plan(campus, trace)
    assertEquals(plan.search.last, TexasPlayback.Step.Optimal(trace.result, Vector(1, 0, 2)))
    assertEquals(plan.walk.size, 2 * TexasPlayback.FramesPerLeg + TexasPlayback.ShadeWaitTicks)
    assertEquals(plan.graph.last, TexasPlayback.Step.ForwardRoute)
