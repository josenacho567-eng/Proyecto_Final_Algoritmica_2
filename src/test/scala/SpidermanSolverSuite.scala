class SpidermanSolverSuite extends munit.FunSuite:
  test("walking sprites appear only on roofs and climbing ends at the top pose"):
    assertEquals((0 until 8).map(SpidermanPose.roof).toVector,
      Vector(1, 1, 2, 2, 3, 3, 2, 2))
    assertEquals((1 to 5).map(SpidermanPose.climb(_, 5)).toVector,
      Vector(4, 5, 5, 4, 6))
    assertEquals(SpidermanPose.Original, 0)

  test("the next building leaves room after descending, except at a neighboring roof"):
    assertEquals(SpidermanGeometry.gapAfterDescent(Some('U'), 34), 34.0)
    assertEquals(SpidermanGeometry.gapAfterDescent(Some('D'), 34), 0.0)
    assertEquals(SpidermanGeometry.gapAfterDescent(None, 34), 0.0)

  test("the climber overlaps the left facade and the idle descent stays outside the right wall"):
    val left = 100.0
    val width = 38.0
    val center = SpidermanGeometry.climbingCenter(left, width)
    assert(center > left && center - width / 2 < left)
    assertEquals(SpidermanGeometry.descendingCenter(left, width) - width / 2, left + 90)

  test("short climbs and descents move on every animation frame"):
    val climb = (0 to 20).map(SpidermanGeometry.interpolate(2, 3, _, 20))
    val descent = (0 to 20).map(SpidermanGeometry.interpolate(3, 2, _, 20))
    assertEquals((climb.head, climb.last), (2.0, 3.0))
    assertEquals(descent, climb.reverse)
    assert(climb.sliding(2).forall(pair => pair.head < pair.last))

  private def checkRoute(distances: Seq[Int], expectedPeak: Int): Unit =
    val solution = SpidermanSolver.solve(distances).getOrElse(fail("Expected a solution"))
    assertEquals(solution.directions.length, distances.length)
    var height = 0
    var peak = 0
    for (distance, move) <- distances.zip(solution.directions) do
      assert(move == 'U' || move == 'D')
      height += (if move == 'U' then distance else -distance)
      assert(height >= 0, "A route cannot go below street level")
      peak = peak.max(height)
    assertEquals(height, 0)
    assertEquals(peak, expectedPeak)
    assertEquals(solution.peak, expectedPeak)

  test("PDF: four equal distances have the optimal route UDUD"):
    val distances = Seq(20, 20, 20, 20)
    assertEquals(SpidermanSolver.output(distances), "UDUD")
    checkRoute(distances, 20)
    assertEquals(SpidermanSolver.solve(distances).get.buildingHeight, 22)

  test("PDF: six distances have optimal peak five"):
    checkRoute(Seq(3, 2, 5, 3, 1, 2), 5)

  test("PDF: impossible workout"):
    assertEquals(SpidermanSolver.output(Seq(3, 4, 2, 1, 6, 4, 5)), "IMPOSSIBLE")

  test("tied optimal routes remain legal and attain the minimum peak"):
    checkRoute(Seq(1, 1, 2, 1, 1), 2)

  test("a positive total can still be impossible"):
    assertEquals(SpidermanSolver.solve(Seq(1, 2, 5)), None)

  test("invalid distances are rejected"):
    intercept[IllegalArgumentException](SpidermanSolver.solve(Seq.empty))
    intercept[IllegalArgumentException](SpidermanSolver.solve(Seq(1, 0)))
    intercept[IllegalArgumentException](SpidermanSolver.solve(Seq(1001)))
    intercept[IllegalArgumentException](SpidermanSolver.solve(Seq.fill(41)(1)))

  test("top-down trace reports real transitions and improvements"):
    var events = Vector.empty[SpidermanSolver.Event]
    SpidermanSolver.traceTopDown(Seq(20, 20, 20, 20), e => events :+= e)
    assert(events.exists(e => e.stage == 0 && e.height == 0 && e.move == 'U' && e.nextHeight == 20 && !e.improved))
    assert(events.exists(e => e.stage == 0 && e.height == 0 && e.improved && e.peak == 20))
    assert(events.forall(e => e.nextHeight >= 0))

  test("the animated tree connects each trace transition to its call parent"):
    var events = Vector.empty[SpidermanSolver.Event]
    SpidermanSolver.traceTopDown(Seq(20, 20, 20, 20), e => events :+= e)
    val tree = SpidermanTree.build(events)
    assertEquals((tree.nodes.head.stage, tree.nodes.head.height), (0, 0))
    val branches = tree.steps.collect { case SpidermanTree.Step.Branch(parent, child, move) => (parent, child, move) }
    assert(branches.exists(_._3 == 'U'))
    assert(branches.exists(_._3 == 'D'))
    branches.foreach { (parent, child, move) =>
      assertEquals(tree.nodes(child).stage, tree.nodes(parent).stage + 1)
      assertEquals(tree.nodes(child).height, tree.nodes(parent).height + (if move == 'U' then 20 else -20))
      assert(tree.nodes(parent).children.contains(child))
    }
    assert(tree.steps.exists { case SpidermanTree.Step.Improvement(0, 20) => true; case _ => false })

  test("pausing preserves the current height and loading a new route discards the old one"):
    var callback: () => Unit = () => ()
    val scheduler = new Scheduler:
      def schedule(next: () => Unit): () => Unit =
        callback = next
        () => ()
    var height = -1
    val player = new Player[Int](scheduler, h => height = h)
    player.load(Seq(0, 20, 0))
    player.play()
    callback()
    assertEquals(height, 20)
    val stale = callback
    player.pause()
    stale()
    assertEquals(height, 20)
    player.load(Seq(0, 3, 0))
    player.play()
    stale()
    assertEquals(height, 0)
    callback()
    assertEquals(height, 3)
