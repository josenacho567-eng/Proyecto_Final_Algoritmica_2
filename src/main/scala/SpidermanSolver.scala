/** Finds a legal route with the smallest possible maximum height. */
object SpidermanSolver:
  final case class Solution(directions: String, peak: Int)

  def solve(distances: Seq[Int]): Option[Solution] =
    require(distances.nonEmpty, "At least one distance is required")
    require(distances.size <= 40, "At most 40 distances are allowed")
    require(distances.forall(_ > 0), "Distances must be positive")
    val total = distances.map(_.toLong).sum
    require(total <= 1000, "The total distance must be at most 1000")

    val steps = distances.toVector
    val limit = total.toInt
    val impossible = Int.MaxValue
    val memo = Array.fill(limit + 1, steps.size)(-1)
    val transition = Array.fill(limit + 1, steps.size)(' ')

    // Same state and recurrence as resolver(h, i) in Spiderman.cpp.
    def resolve(height: Int, index: Int): Int =
      if height < 0  then impossible
      else if index == steps.size then
        if height == 0 then 0 else impossible
      else if memo(height)(index) != -1 then memo(height)(index)
      else
        val up = resolve(height + steps(index), index + 1)
        val down = resolve(height - steps(index), index + 1)
        transition(height)(index) = if up <= down then 'U' else 'D'
        val best = height.max(up.min(down))
        memo(height)(index) = best
        best

    val peak = resolve(0, 0)
    if peak == impossible then None
    else
      val route = new StringBuilder
      var height = 0
      for index <- steps.indices do
        val move = transition(height)(index)
        route += move
        height += (if move == 'U' then steps(index) else -steps(index))
      Some(Solution(route.result(), peak))
