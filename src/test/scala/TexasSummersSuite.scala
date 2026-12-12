class TexasSummersSuite extends munit.FunSuite:
  import TexasSummers.{Point, solve}

  test("ejemplo 1 del PDF"):
    val shade = Vector(Point(1, 1), Point(2, -2), Point(5, -1))
    val result = solve(shade, Point(0, 0), Point(9, 0))
    assertEquals(result.output, "1\n2")
    assertEquals(result.cost, BigInt(35))
    assertEquals(TexasSummers.run(Iterator("3", "1 1", "2 -2", "5 -1", "0 0", "9 0")), "1\n2")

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
    import TexasSummers.{Campus, Event}
    val campus = Campus(Vector(Point(2, 0)), Point(0, 0), Point(4, 0))
    val trace = TexasSummers.trace(campus, 6)
    assert(!trace.partial)
    assertEquals(trace.events, Vector(
      Event.Settled(1, 0),
      Event.Evaluated(1, 0, None, 4, 4, true),
      Event.Evaluated(1, 2, None, 16, 16, true),
      Event.Settled(0, 4),
      Event.Evaluated(0, 2, Some(BigInt(16)), 4, 8, true),
      Event.Settled(2, 8)
    ))
    val limited = TexasSummers.trace(campus, 2)
    assert(limited.partial)
    assertEquals(limited.events, trace.events.take(2))
    assertEquals(limited.result, trace.result)
