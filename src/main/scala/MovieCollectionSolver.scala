/** Point-in-time incremental events emitted by [[MovieCollectionSolver.solveWithTrace]].
  *
  * Each event records only localized changes (visited Fenwick indices or updated
  * positions) instead of copying the full stack or Fenwick array.
  */
enum MovieTraceEvent:
  case Initial(movieCount: Int, requestCount: Int)
  case QueryStart(requestIndex: Int, movie: Int, currentPos: Int, queryUpperBound: Int)
  case QueryVisit(requestIndex: Int, movie: Int, visitedIndex: Int, nodeValue: Int, runningSum: Int)
  case QueryResult(requestIndex: Int, movie: Int, currentPos: Int, moviesAbove: Int)
  case RemoveFromOldPos(requestIndex: Int, movie: Int, oldPos: Int, bitDeltas: Vector[(Int, Int)])
  case PlaceAtNewTop(
      requestIndex: Int,
      movie: Int,
      oldPos: Int,
      newPos: Int,
      nextTopAfter: Int,
      bitDeltas: Vector[(Int, Int)]
  )

/** Result of solving a Movie Collection instance with optional bounded playback trace. */
final case class MovieSolveResult(
    movieCount: Int,
    requests: Vector[Int],
    counts: Vector[Int],
    events: Vector[MovieTraceEvent],
    tracedRequests: Int,
    isPartialTrace: Boolean
):
  def totalSlots: Int = movieCount + requests.size

/** Binary Indexed Tree (1-based) tracking occupied slots in the movie stack.
  * Lower indices represent positions closer to the top of the stack.
  */
final class FenwickTree private (val size: Int, private val tree: Array[Int]):
  /** Adds `delta` to the value at 1-based `index`. */
  def add(index: Int, delta: Int): Unit =
    require(index >= 1 && index <= size, s"Fenwick index $index out of bounds [1, $size]")
    var i = index
    while i <= size do
      tree(i) += delta
      i += i & -i

  /** Adds `delta` to `index` and returns `(updatedIndex, newValue)` pairs. */
  def addTraced(index: Int, delta: Int): Vector[(Int, Int)] =
    require(index >= 1 && index <= size, s"Fenwick index $index out of bounds [1, $size]")
    val updates = Vector.newBuilder[(Int, Int)]
    var i = index
    while i <= size do
      tree(i) += delta
      updates += (i -> tree(i))
      i += i & -i
    updates.result()

  /** Returns the sum of values in `[1, index]` (or `0` when `index == 0`). */
  def prefixSum(index: Int): Int =
    require(index >= 0 && index <= size, s"Fenwick index $index out of bounds [0, $size]")
    var i = index
    var sum = 0
    while i > 0 do
      sum += tree(i)
      i -= i & -i
    sum

  /** Returns `(totalSum, visitedPairs)` where each pair is `(visitedIndex, nodeValue)`. */
  def prefixSumTraced(index: Int): (Int, Vector[(Int, Int)]) =
    require(index >= 0 && index <= size, s"Fenwick index $index out of bounds [0, $size]")
    val visited = Vector.newBuilder[(Int, Int)]
    var i = index
    var sum = 0
    while i > 0 do
      val nodeVal = tree(i)
      sum += nodeVal
      visited += (i -> nodeVal)
      i -= i & -i
    (sum, visited.result())

  /** Copies the underlying 1-based Fenwick array into a new `Array[Int]` (size + 1). */
  def toArray: Array[Int] = tree.clone()

object FenwickTree:
  /** Creates a Fenwick tree of `totalSize` slots, initialized to 0. */
  def apply(totalSize: Int): FenwickTree =
    require(totalSize >= 0, s"Fenwick size must be >= 0, got $totalSize")
    new FenwickTree(totalSize, new Array[Int](totalSize + 1))

  /** Builds a Fenwick tree in O(totalSize) where slots `[startIndex, totalSize]` start occupied (1). */
  def withOccupiedSuffix(totalSize: Int, startIndex: Int): FenwickTree =
    require(totalSize >= 0, s"Fenwick size must be >= 0, got $totalSize")
    require(startIndex >= 1 && startIndex <= totalSize + 1, s"startIndex $startIndex out of bounds")
    val tree = new Array[Int](totalSize + 1)
    var i = 1
    while i <= totalSize do
      if i >= startIndex then tree(i) += 1
      val parent = i + (i & -i)
      if parent <= totalSize then tree(parent) += tree(i)
      i += 1
    new FenwickTree(totalSize, tree)

/** Pure Scala solver for the Movie Collection problem (independent of ScalaFX). */
object MovieCollectionSolver:
  val DefaultMaxTracedRequests = 40
  val DefaultMaxEvents = 500

  /** Parses the number of movies `m` from a text field. */
  def parseMovieCount(raw: String): Either[String, Int] =
    val trimmed = raw.trim
    if trimmed.isEmpty then Left("Ingresa la cantidad de películas (m ≥ 1).")
    else
      trimmed.toIntOption match
        case Some(m) if m >= 1 => Right(m)
        case Some(_)           => Left("La cantidad de películas debe ser al menos 1.")
        case None              => Left(s"Cantidad de películas inválida: '$trimmed'.")

  /** Parses the sequence of movie requests separated by spaces, commas, or newlines. */
  def parseRequests(raw: String, movieCount: Int): Either[String, Vector[Int]] =
    val trimmed = raw.trim
    if trimmed.isEmpty then Right(Vector.empty)
    else
      val tokens = trimmed.split("[\\s,;]+").toVector.filter(_.nonEmpty)
      val parsed = Vector.newBuilder[Int]
      var error: Option[String] = None
      var idx = 0
      while idx < tokens.size && error.isEmpty do
        val token = tokens(idx)
        token.toIntOption match
          case Some(id) if id >= 1 && id <= movieCount =>
            parsed += id
          case Some(id) =>
            error = Some(s"La película $id está fuera del rango [1, $movieCount].")
          case None =>
            error = Some(s"Solicitud inválida: '$token'.")
        idx += 1
      error.toLeft(parsed.result())

  /** Solves a single Movie Collection test case without recording trace events. */
  def solve(movieCount: Int, requests: Seq[Int]): Vector[Int] =
    solveCore(movieCount, requests, recordTrace = false, 0, 0).counts

  /** Solves a single Movie Collection test case and records bounded incremental trace events.
    *
    * Always computes and returns all `r` counts, even when `events` is capped for large inputs.
    */
  def solveWithTrace(
      movieCount: Int,
      requests: Seq[Int],
      maxTracedRequests: Int = DefaultMaxTracedRequests,
      maxEvents: Int = DefaultMaxEvents
  ): MovieSolveResult =
    require(maxTracedRequests >= 0, s"maxTracedRequests must be >= 0, got $maxTracedRequests")
    require(maxEvents >= 1, s"maxEvents must be >= 1, got $maxEvents")
    solveCore(movieCount, requests, recordTrace = true, maxTracedRequests, maxEvents)

  private def solveCore(
      movieCount: Int,
      requests: Seq[Int],
      recordTrace: Boolean,
      maxTracedRequests: Int,
      maxEvents: Int
  ): MovieSolveResult =
    require(movieCount >= 1, s"movieCount must be >= 1, got $movieCount")
    val requestList = requests.toVector
    val requestCount = requestList.size
    require(
      movieCount.toLong + requestCount.toLong < Int.MaxValue,
      s"Total slots ($movieCount + $requestCount) exceeds Int range"
    )
    val totalSlots = movieCount + requestCount
    val occupancy = FenwickTree.withOccupiedSuffix(totalSlots, requestCount + 1)
    val position = Array.tabulate(movieCount + 1)(movie =>
      if movie == 0 then 0 else requestCount + movie
    )

    var nextTop = requestCount
    val counts = Vector.newBuilder[Int]
    counts.sizeHint(requestCount)

    val events = Vector.newBuilder[MovieTraceEvent]
    var eventCount = 0
    var tracedRequests = 0
    if recordTrace then
      events += MovieTraceEvent.Initial(movieCount, requestCount)
      eventCount += 1

    var idx = 0
    while idx < requestCount do
      val movie = requestList(idx)
      require(movie >= 1 && movie <= movieCount, s"Movie id $movie out of bounds [1, $movieCount]")

      val currentPos = position(movie)
      val shouldTrace =
        recordTrace && tracedRequests < maxTracedRequests && eventCount < maxEvents

      if shouldTrace then
        val reqNum = idx + 1
        val upper = currentPos - 1
        events += MovieTraceEvent.QueryStart(reqNum, movie, currentPos, upper)
        eventCount += 1

        val (moviesAbove, visited) = occupancy.prefixSumTraced(upper)
        var runningSum = 0
        var vIdx = 0
        while vIdx < visited.size do
          val (bitIdx, nodeVal) = visited(vIdx)
          runningSum += nodeVal
          events += MovieTraceEvent.QueryVisit(reqNum, movie, bitIdx, nodeVal, runningSum)
          eventCount += 1
          vIdx += 1

        events += MovieTraceEvent.QueryResult(reqNum, movie, currentPos, moviesAbove)
        eventCount += 1
        counts += moviesAbove

        val removeDeltas = occupancy.addTraced(currentPos, -1)
        events += MovieTraceEvent.RemoveFromOldPos(reqNum, movie, currentPos, removeDeltas)
        eventCount += 1

        val addDeltas = occupancy.addTraced(nextTop, 1)
        position(movie) = nextTop
        events += MovieTraceEvent.PlaceAtNewTop(
          reqNum,
          movie,
          currentPos,
          nextTop,
          nextTop - 1,
          addDeltas
        )
        eventCount += 1
        nextTop -= 1
        tracedRequests += 1
      else
        val moviesAbove = occupancy.prefixSum(currentPos - 1)
        counts += moviesAbove
        occupancy.add(currentPos, -1)
        occupancy.add(nextTop, 1)
        position(movie) = nextTop
        nextTop -= 1

      idx += 1

    val builtEvents = if recordTrace then events.result() else Vector.empty
    val isPartial = recordTrace && tracedRequests < requestCount
    MovieSolveResult(
      movieCount = movieCount,
      requests = requestList,
      counts = counts.result(),
      events = builtEvents,
      tracedRequests = tracedRequests,
      isPartialTrace = isPartial
    )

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
      bitTree = FenwickTree.withOccupiedSuffix(totalSlots, r + 1).toArray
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
