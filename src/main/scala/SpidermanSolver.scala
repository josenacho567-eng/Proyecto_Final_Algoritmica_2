/** Solves one workout independently of the user interface. */
object SpidermanSolver:
  final case class Event(stage: Int, height: Int, move: Char, nextHeight: Int, improved: Boolean, peak: Int)
  final case class Solution(directions: String, peak: Int):
    def buildingHeight: Int = peak + 2

  /** Returns None when no legal route returns to street level. */
  def solve(distances: Seq[Int], onEvent: Event => Unit = _ => ()): Option[Solution] =
    require(distances.nonEmpty, "At least one distance is required")
    require(distances.size <= 40, "At most 40 distances are allowed")
    require(distances.forall(_ > 0), "Distances must be positive")
    val total = distances.map(_.toLong).sum
    require(total <= 1000, "The total distance must be at most 1000")

    val steps = distances.toVector
    val limit = total.toInt
    val unreachable = Int.MaxValue
    val peaks = Array.fill(steps.size + 1, limit + 1)(unreachable)
    val previous = Array.fill(steps.size + 1, limit + 1)(-1)
    val direction = Array.fill(steps.size + 1, limit + 1)(' ')
    peaks(0)(0) = 0

    for i <- steps.indices do
      for height <- 0 to limit if peaks(i)(height) != unreachable do
        def consider(next: Int, move: Char): Unit =
          if next >= 0 && next <= limit then
            val candidate = peaks(i)(height).max(next)
            val improved = candidate < peaks(i + 1)(next)
            onEvent(Event(i, height, move, next, improved, candidate))
            if improved then
              peaks(i + 1)(next) = candidate
              previous(i + 1)(next) = height
              direction(i + 1)(next) = move
        consider(height + steps(i), 'U')
        consider(height - steps(i), 'D')

    if peaks(steps.size)(0) == unreachable then None
    else
      val route = Array.ofDim[Char](steps.size)
      var height = 0
      for i <- steps.size to 1 by -1 do
        route(i - 1) = direction(i)(height)
        height = previous(i)(height)
      Some(Solution(route.mkString, peaks(steps.size)(0)))

  def output(distances: Seq[Int]): String =
    solve(distances).fold("IMPOSSIBLE")(_.directions)

  /** Explore the same state space recursively for the optional tree playback. */
  def traceTopDown(distances: Seq[Int], onEvent: Event => Unit): Unit =
    val steps = distances.toVector
    val limit = steps.map(_.toLong).sum
    require(steps.nonEmpty && steps.size <= 40 && steps.forall(_ > 0) && limit <= 1000)
    val memo = Array.fill(steps.size + 1, limit.toInt + 1)(-1)
    val inf = Int.MaxValue
    def visit(stage: Int, height: Int): Int =
      if memo(stage)(height) != -1 then memo(stage)(height)
      else
        var best = if stage == steps.size && height == 0 then 0 else inf
        if stage < steps.size then
          for (move, next) <- Seq(('U', height + steps(stage)), ('D', height - steps(stage))) do
            if next >= 0 && next <= limit then
              onEvent(Event(stage, height, move, next, false, -1))
              val suffix = visit(stage + 1, next)
              val candidate = if suffix == inf then inf else height.max(suffix)
              if candidate < best then
                best = candidate
                onEvent(Event(stage, height, move, next, true, best))
        memo(stage)(height) = best
        best
    visit(0, 0)
