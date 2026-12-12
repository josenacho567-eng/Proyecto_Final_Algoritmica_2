# Algorítmica II

Aplicación de escritorio ScalaFX con una pestaña para cada proyecto. Requiere JDK 21, sbt 2.1.2 y conexión para descargar las dependencias. Se mantienen Scala 3.10.1 y sbt 2.1.2; ScalaFX 23.0.1-R34 usa JavaFX 23, compatible con JDK 21. sbt resuelve los módulos JavaFX y los binarios nativos de la plataforma.

## Importar con Metals

1. Instala JDK 21 y configura `JAVA_HOME`. Instala la extensión Scala (Metals) en VS Code.
2. Abre en VS Code la carpeta que contiene `build.sbt` (no su carpeta padre).
3. Acepta **Import build** cuando Metals lo proponga; espera a que termine de descargar e importar. Si no aparece, ejecuta **Metals: Import build** desde la paleta de comandos.

Desde esa misma carpeta, ejecuta:

```sh
sbt compile
sbt run
sbt test
```

## Vistas y reproductor

Cada integrante puede reemplazar el contenido de `create()` en su archivo: `src/main/scala/SpidermanView.scala`, `TexasView.scala` o `MovieView.scala`. Mantén el método `create()` devolviendo un nodo compatible con la ventana o adapta la conexión correspondiente en `Main.scala`. `PlayerControls.scala` contiene una demostración ficticia independiente en cada pestaña; se puede sustituir por controles propios.

`Player[A]` acepta cualquier tipo de evento. Se usa desde el hilo de JavaFX, al igual que el `Scheduler`: su función `schedule` debe programar el callback en ese hilo y devolver una función que lo cancele. Un ejemplo con el mismo scheduler de `PlayerControls`:

```scala
case class Evento(texto: String)
val player = new Player[Evento](scheduler, evento => etiqueta.text = evento.texto)
player.load(Seq(Evento("Inicio"), Evento("Resultado")))
player.play() // muestra Inicio y programa los siguientes pasos
```

Conecta los botones a `play()`, `pause()`, `next()` y `restart()`. `load` cancela la ejecución anterior y deja el siguiente paso al principio; `play` lo muestra inmediatamente y continúa con el temporizador. `next` avanza una vez y conserva el estado de reproducción; `restart` muestra el primer paso y queda en pausa. Al terminar, vuelve a pulsar Reiniciar para repetir. Las listas vacías no producen eventos.
