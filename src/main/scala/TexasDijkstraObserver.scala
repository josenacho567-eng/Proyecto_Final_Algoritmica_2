/** Puntos de observación de una ejecución de Dijkstra. */
trait TexasDijkstraObserver:
  def settled(node: Int, cost: BigInt): Unit
  def evaluated(from: Int, to: Int, previous: Option[BigInt], segment: BigInt,
      candidate: BigInt, improved: Boolean): Unit
