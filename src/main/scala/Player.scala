/** A scheduler invokes its callback on the same thread as the player. */
trait Scheduler:
  def schedule(callback: () => Unit): () => Unit

/** All methods and callbacks must be called on the scheduler's thread. */
final class Player[A](scheduler: Scheduler, show: A => Unit):
  private var steps = Vector.empty[A]
  private var nextIndex = 0
  private var playing = false
  private var cancelTimer: () => Unit = () => ()
  private var generation = 0L

  private def cancelPending(): Unit =
    generation += 1
    cancelTimer()
    cancelTimer = () => ()

  private def scheduleNext(): Unit =
    val expected = generation
    cancelTimer = scheduler.schedule(() =>
      if playing && expected == generation then advance()
    )

  private def advance(): Unit =
    val expected = generation
    if nextIndex < steps.size then
      val step = steps(nextIndex)
      nextIndex += 1
      show(step)
    if expected == generation then
      if nextIndex >= steps.size then playing = false
      else if playing then scheduleNext()

  def load(newSteps: IterableOnce[A]): Unit =
    cancelPending()
    playing = false
    steps = newSteps.iterator.toVector
    nextIndex = 0

  def play(): Unit =
    if !playing && nextIndex < steps.size then
      playing = true
      advance()

  def pause(): Unit =
    playing = false
    cancelPending()

  def next(): Unit =
    cancelPending()
    advance()

  /** Return to the beginning, display the first step, and remain paused. */
  def restart(): Unit =
    pause()
    nextIndex = 0
    advance()
