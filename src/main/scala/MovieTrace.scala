/** Point-in-time incremental events emitted by [[MovieTrace.solveWithTrace]].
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

/** Records a bounded animation trace after the solver computes every answer. */
object MovieTrace:
  val DefaultMaxTracedRequests = 40
  val DefaultMaxEvents = 500

  def solveWithTrace(
      movieCount: Int,
      requests: Seq[Int],
      maxTracedRequests: Int = DefaultMaxTracedRequests,
      maxEvents: Int = DefaultMaxEvents
  ): MovieSolveResult =
    require(maxTracedRequests >= 0, s"maxTracedRequests must be >= 0, got $maxTracedRequests")
    require(maxEvents >= 1, s"maxEvents must be >= 1, got $maxEvents")
    val requestList = requests.toVector
    val counts = MovieCollectionSolver.solve(movieCount, requestList)
    val requestCount = requestList.size
    val totalSlots = movieCount + requestCount
    val tree = new Array[Int](totalSlots + 1)
    val position = new Array[Int](movieCount + 1)

    def bitBajo(pos: Int): Int = pos & -pos

    def actualizar(pos: Int, delta: Int): Vector[(Int, Int)] =
      val updates = Vector.newBuilder[(Int, Int)]
      var i = pos
      while i <= totalSlots do
        tree(i) += delta
        updates += (i -> tree(i))
        i += bitBajo(i)
      updates.result()

    def consultaConPasos(pos: Int): Vector[(Int, Int)] =
      val visits = Vector.newBuilder[(Int, Int)]
      var i = pos
      while i > 0 do
        visits += (i -> tree(i))
        i -= bitBajo(i)
      visits.result()

    var movie = 1
    while movie <= movieCount do
      position(movie) = requestCount + movie
      actualizar(position(movie), 1)
      movie += 1

    val events = Vector.newBuilder[MovieTraceEvent]
    events += MovieTraceEvent.Initial(movieCount, requestCount)
    var eventCount = 1
    var tracedRequests = 0
    var nextTop = requestCount
    while tracedRequests < requestCount &&
        tracedRequests < maxTracedRequests &&
        eventCount < maxEvents do
      val requestIndex = tracedRequests + 1
      val requested = requestList(tracedRequests)
      val oldPos = position(requested)
      events += MovieTraceEvent.QueryStart(requestIndex, requested, oldPos, oldPos - 1)
      eventCount += 1

      val visits = consultaConPasos(oldPos - 1)
      var runningSum = 0
      for (index, value) <- visits do
        runningSum += value
        events += MovieTraceEvent.QueryVisit(requestIndex, requested, index, value, runningSum)
        eventCount += 1

      val moviesAbove = counts(tracedRequests)
      events += MovieTraceEvent.QueryResult(requestIndex, requested, oldPos, moviesAbove)
      eventCount += 1
      if moviesAbove != 0 then
        val removeDeltas = actualizar(oldPos, -1)
        events += MovieTraceEvent.RemoveFromOldPos(requestIndex, requested, oldPos, removeDeltas)
        eventCount += 1
        val addDeltas = actualizar(nextTop, 1)
        position(requested) = nextTop
        events += MovieTraceEvent.PlaceAtNewTop(
          requestIndex, requested, oldPos, nextTop, nextTop - 1, addDeltas
        )
        eventCount += 1
        nextTop -= 1
      tracedRequests += 1

    MovieSolveResult(
      movieCount = movieCount,
      requests = requestList,
      counts = counts,
      events = events.result(),
      tracedRequests = tracedRequests,
      isPartialTrace = tracedRequests < requestCount
    )

