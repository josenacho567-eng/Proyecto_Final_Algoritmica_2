/** Datos del problema y única implementación de la ruta mínima de Texas Summers. */
object TexasSummers:
  final case class Point(x: BigInt, y: BigInt)
  final case class Campus(shade: Vector[Point], dormitory: Point, classroom: Point):
    def points: Vector[Point] = shade :+ dormitory :+ classroom
  final case class Result(shadeIndices: List[Int], cost: BigInt):
    def output: String = if shadeIndices.isEmpty then "-" else shadeIndices.mkString("\n")

  /** Observaciones de la búsqueda para generar una traza sin repetir Dijkstra. */
  trait Observer:
    def settled(node: Int, cost: BigInt): Unit
    def evaluated(from: Int, to: Int, previous: Option[BigInt], segment: BigInt,
        candidate: BigInt, improved: Boolean): Unit

  def segmentCost(from: Point, to: Point): BigInt =
    val dx = from.x - to.x
    val dy = from.y - to.y
    dx * dx + dy * dy

  def solve(shade: IndexedSeq[Point], dormitory: Point, classroom: Point): Result =
    solveObserved(shade, dormitory, classroom, None)

  def solveObserved(shade: IndexedSeq[Point], dormitory: Point, classroom: Point,
      observer: Option[Observer]): Result =
    val points = (shade.iterator ++ Iterator(dormitory, classroom)).toArray
    val start = shade.length
    val destination = start + 1
    val distance = new Array[BigInt](points.length)
    val predecessor = Array.fill(points.length)(start)
    val settled = new Array[Boolean](points.length)
    distance(start) = BigInt(0)
    var current = -1
    while current != destination do
      if observer.nonEmpty && Thread.currentThread().isInterrupted then
        throw new java.util.concurrent.CancellationException
      current = -1
      var node = 0
      while node < points.length do
        if !settled(node) && distance(node) != null &&
            (current == -1 || distance(node) < distance(current)) then
          current = node
        node += 1
      settled(current) = true
      observer.foreach(_.settled(current, distance(current)))
      if current != destination then
        node = 0
        while node < points.length do
          if !settled(node) then
            val previous = distance(node)
            val segment = segmentCost(points(current), points(node))
            val candidate = distance(current) + segment
            val improved = previous == null || candidate < previous
            observer.foreach(_.evaluated(current, node, Option(previous), segment,
              candidate, improved))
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
