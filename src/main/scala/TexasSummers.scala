object TexasSummers:
  final case class Point(x: BigInt, y: BigInt)

  final case class Campus(shade: Vector[Point], dormitory: Point, classroom: Point):
    def points: Vector[Point] = shade :+ dormitory :+ classroom

  final case class Result(shadeIndices: List[Int], cost: BigInt):
    def output: String = if shadeIndices.isEmpty then "-" else shadeIndices.mkString("\n")

  enum Event:
    case Settled(node: Int, cost: BigInt)
    case Evaluated(from: Int, to: Int, previous: Option[BigInt], segment: BigInt,
        candidate: BigInt, improved: Boolean)

  final case class Trace(result: Result, events: Vector[Event], partial: Boolean)

  private final class Recorder(limit: Int):
    val events = Vector.newBuilder[Event]
    var size = 0
    var partial = false

    def reserve(): Boolean =
      if size < limit then
        size += 1
        true
      else
        partial = true
        false

  def segmentCost(from: Point, to: Point): BigInt =
    val dx = from.x - to.x
    val dy = from.y - to.y
    dx * dx + dy * dy

  def solve(shade: IndexedSeq[Point], dormitory: Point, classroom: Point): Result =
    dijkstra(shade, dormitory, classroom, None)

  def trace(campus: Campus, limit: Int): Trace =
    require(limit >= 0)
    val recorder = new Recorder(limit)
    val result = dijkstra(campus.shade, campus.dormitory, campus.classroom, Some(recorder))
    Trace(result, recorder.events.result(), recorder.partial)

  private def dijkstra(shade: IndexedSeq[Point], dormitory: Point, classroom: Point,
      recording: Option[Recorder]): Result =
    val points = (shade.iterator ++ Iterator(dormitory, classroom)).toArray
    val start = shade.length
    val destination = start + 1
    val distance = new Array[BigInt](points.length)
    val predecessor = Array.fill(points.length)(start)
    val settled = new Array[Boolean](points.length)

    distance(start) = BigInt(0)
    var current = -1
    while current != destination do
      if recording.nonEmpty && Thread.currentThread().isInterrupted then
        throw new java.util.concurrent.CancellationException
      current = -1
      var node = 0
      while node < points.length do
        if !settled(node) && distance(node) != null &&
            (current == -1 || distance(node) < distance(current)) then
          current = node
        node += 1
      settled(current) = true
      if recording.exists(_.reserve()) then
        recording.get.events += Event.Settled(current, distance(current))

      if current != destination then
        node = 0
        while node < points.length do
          if !settled(node) then
            val previous = distance(node)
            val segment = segmentCost(points(current), points(node))
            val candidate = distance(current) + segment
            val improved = previous == null || candidate < previous
            if recording.exists(_.reserve()) then
              recording.get.events += Event.Evaluated(current, node, Option(previous), segment,
                candidate, improved)
            if improved then
              distance(node) = candidate
              predecessor(node) = current
          node += 1

    var route = List.empty[Int]
    var node = predecessor(destination)
    while node != start do
      route = node :: route
      node = predecessor(node)
    Result(route, distance(destination))

  def parse(input: Iterator[String]): Campus =
    val tokens = input.flatMap(_.split("\\s+").iterator.filter(_.nonEmpty))
    def readPoint(): Point = Point(BigInt(tokens.next()), BigInt(tokens.next()))

    val count = tokens.next().toInt
    require(count >= 0 && count <= 2500, "Debe haber entre 0 y 2500 sombras.")
    val shade = Vector.fill(count)(readPoint())
    val dormitory = readPoint()
    val classroom = readPoint()
    require(shade.distinct.size == shade.size, "Las coordenadas de las sombras deben ser distintas.")
    require(!tokens.hasNext, "Sobran datos después de las coordenadas del aula.")
    Campus(shade, dormitory, classroom)

  def run(input: Iterator[String]): String =
    val campus = parse(input)
    solve(campus.shade, campus.dormitory, campus.classroom).output

  def main(args: Array[String]): Unit =
    println(run(scala.io.Source.stdin.getLines()))
