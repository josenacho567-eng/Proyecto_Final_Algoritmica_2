object SpidermanGeometry:
  val buildingWidth = 90.0

  /** Center the climbing sprite across the left corner of the building. */
  def climbingCenter(leftEdge: Double, personWidth: Double): Double =
    leftEdge + personWidth * 0.12

  def descendingCenter(leftEdge: Double, personWidth: Double): Double =
    leftEdge + buildingWidth + personWidth / 2

  /** A second consecutive descent starts at the next building's roof. */
  def gapAfterDescent(nextMove: Option[Char], personWidth: Double): Double =
    if nextMove.contains('D') || nextMove.isEmpty then 0.0 else personWidth

  def interpolate(from: Double, to: Double, frame: Int, frameCount: Int): Double =
    from + (to - from) * frame / frameCount
