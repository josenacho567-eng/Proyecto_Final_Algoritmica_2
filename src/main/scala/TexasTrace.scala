import TexasSummers.{Campus, Result}

/** Traza acotada de una ejecución del solver. */
object TexasTrace:
  enum Event:
    case Settled(node: Int, cost: BigInt)
    case Evaluated(from: Int, to: Int, previous: Option[BigInt], segment: BigInt,
        candidate: BigInt, improved: Boolean)
  final case class Trace(result: Result, events: Vector[Event], partial: Boolean)

  def trace(campus: Campus, limit: Int): Trace =
    require(limit >= 0)
    val events = Vector.newBuilder[Event]
    var size = 0
    var partial = false
    def record(event: => Event): Unit =
      if size < limit then
        events += event
        size += 1
      else partial = true
    val observer = new TexasDijkstraObserver:
      def settled(node: Int, cost: BigInt): Unit =
        if Thread.currentThread().isInterrupted then
          throw new java.util.concurrent.CancellationException
        record(Event.Settled(node, cost))
      def evaluated(from: Int, to: Int, previous: Option[BigInt], segment: BigInt,
          candidate: BigInt, improved: Boolean): Unit =
        record(Event.Evaluated(from, to, previous, segment, candidate, improved))
    val result = TexasSummers.solveObserved(campus.shade, campus.dormitory,
      campus.classroom, Some(observer))
    Trace(result, events.result(), partial)
