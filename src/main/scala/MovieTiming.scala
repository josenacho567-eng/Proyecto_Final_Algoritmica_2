/** Fixed, medium-paced durations (in milliseconds) for Movie Collection animations and playback. */
object MovieTiming:
  val InitialMs: Double = 0.0
  val QueryStartMs: Double = 450.0
  val QueryVisitMs: Double = 500.0
  val QueryResultMs: Double = 600.0
  val RemoveFromOldPosMs: Double = 650.0
  val PlaceAtNewTopMs: Double = 850.0
  val PauseAfterEventMs: Double = 150.0
  val ScrollDurationMs: Double = 220.0
  val BubbleFadeMs: Double = 160.0

  def durationFor(event: MovieTraceEvent): Double = event match
    case _: MovieTraceEvent.Initial          => InitialMs
    case _: MovieTraceEvent.QueryStart       => QueryStartMs
    case _: MovieTraceEvent.QueryVisit       => QueryVisitMs
    case _: MovieTraceEvent.QueryResult      => QueryResultMs
    case _: MovieTraceEvent.RemoveFromOldPos => RemoveFromOldPosMs
    case _: MovieTraceEvent.PlaceAtNewTop    => PlaceAtNewTopMs
