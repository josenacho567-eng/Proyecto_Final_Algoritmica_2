import TexasSummers.{Campus, Result}
import TexasTrace.{Event, Trace}

/** Pasos de animación derivados de la respuesta y la traza. */
object TexasPlayback:
  val FramesPerLeg = 10
  val ShadeWaitTicks = 9

  enum Step:
    case Ready
    case Search(event: Event)
    case Optimal(result: Result, route: Vector[Int])
    case Walk(from: Int, to: Int, frame: Int, shadeStop: Boolean)
    case Backtrack(from: Int, to: Int)
    case ForwardRoute

  final case class Plan(search: Vector[Step], walk: Vector[Step.Walk], graph: Vector[Step])

  def plan(campus: Campus, trace: Trace): Plan =
    val route = Vector(campus.shade.size) ++ trace.result.shadeIndices :+ (campus.shade.size + 1)
    val walk = route.iterator.zip(route.iterator.drop(1)).flatMap { (from, to) =>
      val stopsAtShade = to < campus.shade.size
      val ticks = FramesPerLeg + (if stopsAtShade then ShadeWaitTicks else 0)
      (1 to ticks).iterator.map[Step.Walk]: tick =>
        Step.Walk(from, to, tick.min(FramesPerLeg), stopsAtShade && tick >= FramesPerLeg)
    }.toVector
    val graph = route.reverseIterator.zip(route.reverseIterator.drop(1))
      .map { case (from, to) => Step.Backtrack(from, to) }.toVector :+ Step.ForwardRoute
    val search = Vector(Step.Ready) ++ trace.events.map(Step.Search.apply) :+
      Step.Optimal(trace.result, route)
    Plan(search, walk, graph)
