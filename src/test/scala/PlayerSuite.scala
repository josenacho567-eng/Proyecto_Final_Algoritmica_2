class PlayerSuite extends munit.FunSuite:
  final class FakeScheduler extends Scheduler:
    var callbacks = Vector.empty[() => Unit]
    var cancellations = 0
    def schedule(callback: () => Unit): () => Unit =
      callbacks :+= callback
      () => cancellations += 1
    def fireLast(): Unit = callbacks.last()

  test("reproduce desde el primer paso y se detiene al final"):
    val clock = new FakeScheduler
    var shown = Vector.empty[Int]
    val player = new Player[Int](clock, value => shown :+= value)
    player.load(Seq(1, 2, 3))
    player.play()
    assertEquals(shown, Vector(1))
    clock.fireLast()
    clock.fireLast()
    assertEquals(shown, Vector(1, 2, 3))
    player.play()
    player.next()
    assertEquals(shown, Vector(1, 2, 3))

  test("pausar y cargar pasos nuevos cancelan incluso callbacks atrasados"):
    val clock = new FakeScheduler
    var shown = Vector.empty[String]
    val player = new Player[String](clock, value => shown :+= value)
    player.load(Seq("viejo 1", "viejo 2", "viejo 3"))
    player.play()
    val stale = clock.callbacks.last
    player.pause()
    stale()
    player.play()
    val staleAfterLoad = clock.callbacks.last
    player.load(Seq("nuevo 1", "nuevo 2"))
    player.play()
    staleAfterLoad()
    clock.fireLast()
    assertEquals(shown, Vector("viejo 1", "viejo 2", "nuevo 1", "nuevo 2"))
    assert(clock.cancellations >= 2)

  test("siguiente, reiniciar y secuencias vacías"):
    val clock = new FakeScheduler
    var shown = Vector.empty[Int]
    val player = new Player[Int](clock, value => shown :+= value)
    player.load(Seq(10, 20, 30))
    player.next()
    player.restart()
    player.play()
    player.next()
    assertEquals(shown, Vector(10, 10, 20, 30))
    player.load(Seq.empty)
    player.restart()
    player.play()
    player.next()
    assertEquals(shown, Vector(10, 10, 20, 30))
