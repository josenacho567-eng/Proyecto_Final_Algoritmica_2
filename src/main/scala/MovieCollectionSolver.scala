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

  /** Returns the sum of values in `[1, index]` (or `0` when `index == 0`). */
  def prefixSum(index: Int): Int =
    require(index >= 0 && index <= size, s"Fenwick index $index out of bounds [0, $size]")
    var i = index
    var sum = 0
    while i > 0 do
      sum += tree(i)
      i -= i & -i
    sum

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
  /** Solves a single Movie Collection test case.
    *
    * Initial stack has movies `1, 2, ..., movieCount` with movie `1` at the top.
    * For each request `a_i`, returns the number of movies above `a_i` before
    * removing it and placing it at the top of the stack.
    */
  def solve(movieCount: Int, requests: Seq[Int]): Vector[Int] =
    require(movieCount >= 1, s"movieCount must be >= 1, got $movieCount")
    val requestList = requests.toIndexedSeq
    val requestCount = requestList.size
    val totalSlots = movieCount + requestCount
    val occupancy = FenwickTree.withOccupiedSuffix(totalSlots, requestCount + 1)
    val position = Array.tabulate(movieCount + 1)(movie =>
      if movie == 0 then 0 else requestCount + movie
    )

    var nextTop = requestCount
    val counts = Vector.newBuilder[Int]
    counts.sizeHint(requestCount)

    var idx = 0
    while idx < requestCount do
      val movie = requestList(idx)
      require(movie >= 1 && movie <= movieCount, s"Movie id $movie out of bounds [1, $movieCount]")

      val currentPos = position(movie)
      val moviesAbove = occupancy.prefixSum(currentPos - 1)
      counts += moviesAbove

      occupancy.add(currentPos, -1)
      occupancy.add(nextTop, 1)
      position(movie) = nextTop
      nextTop -= 1
      idx += 1

    counts.result()
