object SpidermanPose:
  val Original = 0
  val WalkLeft = 1
  val WalkMiddle = 2
  val WalkRight = 3
  val ClimbLeft = 4
  val ClimbRight = 5
  val ClimbTop = 6

  def roof(frame: Int): Int =
    Vector(WalkLeft, WalkMiddle, WalkRight, WalkMiddle)((frame / 2) % 4)

  def climb(frame: Int, totalFrames: Int): Int =
    if frame == totalFrames then ClimbTop
    else if ((frame / 2) % 2) == 0 then ClimbLeft else ClimbRight
