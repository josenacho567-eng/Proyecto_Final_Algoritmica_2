import scala.collection.mutable

/** Turns the depth-first trace into occurrences in a call tree, including memo hits. */
object SpidermanTree:
  final case class Node(stage: Int, height: Int, children: Vector[Int])
  enum Step:
    case Branch(parent: Int, child: Int, move: Char)
    case Improvement(node: Int, peak: Int)
  final case class Tree(nodes: Vector[Node], steps: Vector[Step])

  def build(events: Seq[SpidermanSolver.Event]): Tree =
    val nodes = mutable.ArrayBuffer(Node(0, 0, Vector.empty))
    val stack = mutable.ArrayBuffer(0)
    val steps = Vector.newBuilder[Step]
    events.foreach { event =>
      while stack.size > event.stage + 1 do stack.remove(stack.size - 1)
      require(stack.size == event.stage + 1, "Invalid trace nesting")
      val parent = stack.last
      require(nodes(parent).height == event.height, "Trace does not match its parent")
      if event.improved then steps += Step.Improvement(parent, event.peak)
      else
        val child = nodes.size
        nodes += Node(event.stage + 1, event.nextHeight, Vector.empty)
        nodes(parent) = nodes(parent).copy(children = nodes(parent).children :+ child)
        stack += child
        steps += Step.Branch(parent, child, event.move)
    }
    Tree(nodes.toVector, steps.result())
