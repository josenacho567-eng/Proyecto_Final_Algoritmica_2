/** Fenwick Tree de posiciones ocupadas; los índices menores están más arriba. */
final class FenwickTree private (val size: Int, private val tree: Array[Int]):
  private def bitBajo(pos: Int): Int = pos & -pos

  /** Suma delta en una posición, igual que actualizar en la versión C++. */
  @annotation.tailrec
  final def actualizar(pos: Int, delta: Int): Unit =
    if pos > size then ()
    else
      require(pos >= 1, s"Fenwick index $pos out of bounds [1, $size]")
      tree(pos) += delta
      actualizar(pos + bitBajo(pos), delta)

  /** Cuenta las posiciones ocupadas desde 1 hasta pos. */
  def consulta(pos: Int): Int =
    require(pos >= 0 && pos <= size, s"Fenwick index $pos out of bounds [0, $size]")
    var i = pos
    var acum = 0
    while i > 0 do
      acum += tree(i)
      i -= bitBajo(i)
    acum

object FenwickTree:
  def apply(size: Int): FenwickTree =
    require(size >= 0, s"Fenwick size must be >= 0, got $size")
    new FenwickTree(size, new Array[Int](size + 1))

/** Resuelve Movie Collection sin depender de la interfaz ni de su animación. */
object MovieCollectionSolver:
  /** Devuelve cuántas películas hay encima en cada solicitud. */
  def solve(movieCount: Int, requests: Seq[Int]): Vector[Int] =
    require(movieCount >= 1, s"movieCount must be >= 1, got $movieCount")
    val requestList = requests.toVector
    val requestCount = requestList.size
    require(
      movieCount.toLong + requestCount.toLong < Int.MaxValue,
      s"Total slots ($movieCount + $requestCount) exceeds Int range"
    )

    val fenwick = FenwickTree(movieCount + requestCount)
    val position = new Array[Int](movieCount + 1)
    var movie = 1
    while movie <= movieCount do
      position(movie) = requestCount + movie
      fenwick.actualizar(position(movie), 1)
      movie += 1

    var nextTop = requestCount
    val answers = Vector.newBuilder[Int]
    answers.sizeHint(requestCount)
    for requested <- requestList do
      require(
        requested >= 1 && requested <= movieCount,
        s"Movie id $requested out of bounds [1, $movieCount]"
      )
      val oldPos = position(requested)
      val moviesAbove = fenwick.consulta(oldPos - 1)
      answers += moviesAbove
      if moviesAbove != 0 then
        fenwick.actualizar(oldPos, -1)
        position(requested) = nextTop
        fenwick.actualizar(nextTop, 1)
        nextTop -= 1

    answers.result()
