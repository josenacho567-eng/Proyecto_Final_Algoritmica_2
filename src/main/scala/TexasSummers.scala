/** Datos del problema y única implementación de la ruta mínima de Texas Summers. */
object TexasSummers:
  final case class Point(x: BigInt, y: BigInt)
  final case class Campus(shade: Vector[Point], dormitory: Point, classroom: Point):
    def points: Vector[Point] = shade :+ dormitory :+ classroom
  final case class Result(shadeIndices: List[Int], cost: BigInt):
    def output: String = if shadeIndices.isEmpty then "-" else shadeIndices.mkString("\n")

  def segmentCost(from: Point, to: Point): BigInt =
    val dx = from.x - to.x
    val dy = from.y - to.y
    dx * dx + dy * dy

  def solve(shade: IndexedSeq[Point], dormitory: Point, classroom: Point): Result =
    solveObserved(shade, dormitory, classroom, None)

  def solveObserved(shade: IndexedSeq[Point], dormitory: Point, classroom: Point,
      observer: Option[TexasDijkstraObserver]): Result =
    val points = (shade.iterator ++ Iterator(dormitory, classroom)).toArray
    val start = shade.length
    val destination = start + 1
    val graph = Array.ofDim[BigInt](points.length, points.length)
    var from = 0
    while from < points.length do
      var to = from + 1
      while to < points.length do
        val weight = segmentCost(points(from), points(to))
        graph(from)(to) = weight
        graph(to)(from) = weight
        to += 1
      from += 1

    val distance = new Array[BigInt](points.length)
    val predecessor = Array.fill(points.length)(start)
    val settled = new Array[Boolean](points.length)
    distance(start) = BigInt(0)

    val queue = new java.util.TreeSet[(BigInt, Int)](new java.util.Comparator[(BigInt, Int)]:
      def compare(left: (BigInt, Int), right: (BigInt, Int)): Int =
        val byCost = left._1.compare(right._1)
        if byCost != 0 then byCost else left._2.compare(right._2)
    )
    queue.add((BigInt(0), start))
    var reachedDestination = false
    while !queue.isEmpty && !reachedDestination do
      val (currentCost, current) = queue.pollFirst()
      settled(current) = true
      observer.foreach(_.settled(current, currentCost))
      if current == destination then reachedDestination = true
      else
        var neighbor = 0
        while neighbor < points.length do
          if !settled(neighbor) then
            val previous = distance(neighbor)
            val segment = graph(current)(neighbor)
            val candidate = currentCost + segment
            val improved = previous == null || candidate < previous
            observer.foreach(_.evaluated(current, neighbor, Option(previous), segment,
              candidate, improved))
            if improved then
              if previous != null then queue.remove((previous, neighbor))
              distance(neighbor) = candidate
              predecessor(neighbor) = current
              queue.add((candidate, neighbor))
          neighbor += 1
    var route = List.empty[Int]
    var node = predecessor(destination)
    while node != start do
      route = node :: route
      node = predecessor(node)
    Result(route, distance(destination))
