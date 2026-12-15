/** Records the recursive search for the optional DP tree animation. */
object SpidermanTrace:
  final case class Event(stage: Int, height: Int, move: Char, nextHeight: Int, improved: Boolean, peak: Int)

  def record(distances: Seq[Int], onEvent: Event => Unit): Unit =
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
