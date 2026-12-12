object SpidermanGeometry:
  /** A second consecutive descent starts at the next building's roof. */
  def gapAfterDescent(nextMove: Option[Char], personWidth: Double): Double =
    if nextMove.contains('D') || nextMove.isEmpty then 0.0 else personWidth
