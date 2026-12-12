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
