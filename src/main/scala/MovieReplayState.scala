/** Mutable incremental state used by the UI (and tests) to apply [[MovieTraceEvent]]s
  * without copying the stack or Fenwick tree on every step.
  */
final class MovieReplayState:
  var movieCount: Int = 0
  var requestCount: Int = 0
  var totalSlots: Int = 0
  var slotMovie: Array[Int] = Array.emptyIntArray
  var moviePos: Array[Int] = Array.emptyIntArray
  var bitTree: Array[Int] = Array.emptyIntArray
  var nextTop: Int = 0

  var activeMovie: Option[Int] = None
  var highlightedQueryIndices: Set[Int] = Set.empty
  var highlightedUpdateIndices: Set[Int] = Set.empty
  var highlightedOldPos: Option[Int] = None
  var highlightedNewPos: Option[Int] = None
  var runningSum: Option[Int] = None
  var lastCount: Option[Int] = None
  var emittedCounts: Vector[Int] = Vector.empty
  var statusText: String = "Ingresa los datos y pulsa Cargar."

  def applyEvent(event: MovieTraceEvent): Unit = event match
    case MovieTraceEvent.Initial(m, r) =>
      movieCount = m
      requestCount = r
      totalSlots = m + r
      slotMovie = Array.tabulate(totalSlots + 1)(slot =>
        if slot > r then slot - r else 0
      )
      moviePos = Array.tabulate(m + 1)(movie =>
        if movie == 0 then 0 else r + movie
      )
      bitTree = Array.tabulate(totalSlots + 1) { index =>
        if index == 0 then 0
        else math.max(0, index - math.max(index - (index & -index), r))
      }
      nextTop = r
      activeMovie = None
      highlightedQueryIndices = Set.empty
      highlightedUpdateIndices = Set.empty
      highlightedOldPos = None
      highlightedNewPos = None
      runningSum = None
      lastCount = None
      emittedCounts = Vector.empty
      statusText = s"Estado inicial: $m películas (1 arriba), $r espacios libres arriba."

    case MovieTraceEvent.QueryStart(reqNum, movie, currentPos, upper) =>
      activeMovie = Some(movie)
      highlightedQueryIndices = Set.empty
      highlightedUpdateIndices = Set.empty
      highlightedOldPos = Some(currentPos)
      highlightedNewPos = None
      runningSum = Some(0)
      lastCount = None
      statusText = s"Solicitud #$reqNum (película $movie en pos $currentPos): consultando prefixSum($upper)."

    case MovieTraceEvent.QueryVisit(reqNum, movie, visitedIndex, nodeValue, sum) =>
      activeMovie = Some(movie)
      highlightedQueryIndices = highlightedQueryIndices + visitedIndex
      runningSum = Some(sum)
      statusText = s"Solicitud #$reqNum (película $movie): visita BIT[$visitedIndex] = $nodeValue → suma = $sum."

    case MovieTraceEvent.QueryResult(reqNum, movie, currentPos, moviesAbove) =>
      activeMovie = Some(movie)
      highlightedOldPos = Some(currentPos)
      lastCount = Some(moviesAbove)
      emittedCounts = emittedCounts :+ moviesAbove
      statusText = s"Solicitud #$reqNum (película $movie): $moviesAbove películas encima."

    case MovieTraceEvent.RemoveFromOldPos(reqNum, movie, oldPos, bitDeltas) =>
      activeMovie = Some(movie)
      highlightedQueryIndices = Set.empty
      highlightedOldPos = Some(oldPos)
      highlightedNewPos = None
      if oldPos >= 1 && oldPos < slotMovie.length then slotMovie(oldPos) = 0
      val updated = Set.newBuilder[Int]
      for (idx, newVal) <- bitDeltas do
        if idx >= 1 && idx < bitTree.length then bitTree(idx) = newVal
        updated += idx
      highlightedUpdateIndices = updated.result()
      val indicesStr = bitDeltas.map(_._1).mkString(", ")
      statusText = s"Solicitud #$reqNum: retira película $movie de pos $oldPos (BIT -1 en [$indicesStr])."

    case MovieTraceEvent.PlaceAtNewTop(reqNum, movie, oldPos, newPos, nextTopAfter, bitDeltas) =>
      activeMovie = Some(movie)
      highlightedOldPos = Some(oldPos)
      highlightedNewPos = Some(newPos)
      if newPos >= 1 && newPos < slotMovie.length then slotMovie(newPos) = movie
      if movie >= 1 && movie < moviePos.length then moviePos(movie) = newPos
      nextTop = nextTopAfter
      val updated = Set.newBuilder[Int]
      for (idx, newVal) <- bitDeltas do
        if idx >= 1 && idx < bitTree.length then bitTree(idx) = newVal
        updated += idx
      highlightedUpdateIndices = updated.result()
      val indicesStr = bitDeltas.map(_._1).mkString(", ")
      statusText = s"Solicitud #$reqNum: coloca película $movie en pos $newPos (BIT +1 en [$indicesStr])."
