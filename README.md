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

## Movie Collection: complejidad y costo de registrar pasos

- **Organización**: `MovieCollectionSolver.scala` contiene únicamente el Fenwick Tree y el algoritmo que responde las solicitudes. `MovieTrace.scala` llama al solver para obtener todos los conteos y simula solo las solicitudes trazadas para registrar sus pasos; `MovieReplayState.scala` mantiene el estado de la animación y `MovieInput.scala` valida los campos de entrada.
- **Algoritmo (`solve`)**: con $m$ películas y $r$ solicitudes, se reserva un arreglo de $n = m + r$ posiciones. Como en la versión C++, cada película inicial se inserta con `actualizar` en $O(\log n)$. Cada solicitud hace una `consulta` de prefijo y, si hay películas encima, dos actualizaciones en $O(\log n)$. El tiempo total es $O((m + r)\log(m + r))$ y el espacio es $O(m + r)$.
- **Registro de pasos (`solveWithTrace`)**: cada solicitud trazada registra únicamente cambios puntuales ($1$ `QueryStart`, $O(\log n)$ `QueryVisit`, $1$ `QueryResult` y $2$ eventos de actualización con $O(\log n)$ pares `(índice, valor)` en el BIT), evitando copiar la pila o el arreglo completo de tamaño $O(m + r)$ por evento. En casos grandes, el registro se acota mediante `DefaultMaxTracedRequests` (40) y `DefaultMaxEvents` (500), informando la reproducción parcial mientras se calculan y entregan los $r$ conteos completos.

## Movie Collection: interfaz animada

- **Archivos nuevos**: `MovieTiming.scala` (duraciones fijas en milisegundos), `MovieResources.scala` (carga perezosa de sprites con respaldo CSS/dibujo), `MovieStage.scala` (pila con posiciones absolutas y nodos persistentes por película), `MovieActor.scala` (carril del personaje con caminata procedural, sombra y globos de texto) y `MovieFenwickView.scala` (ventana independiente del BIT).
- **Imágenes (`src/main/resources/movie-collection/`)**: `background.png` (fondo de la escena), `dvd-box-blue.png`, `dvd-box-green.png`, `dvd-box-orange.png` (variantes de caja DVD) y `person-idle.png`, `person-reach.png`, `person-lift.png`, `person-place.png` (poses del actor). Si falta alguna imagen, la vista usa los estilos de `theme.css` o el dibujo `Circle`/`Line` como respaldo.
- **Sincronización de la ventana del Fenwick Tree**: el `ToggleButton` **"Ver Fenwick Tree"** abre o oculta un `Stage` separado; `MovieView.renderState` invoca `fenwickView.update(event, replayState)` en cada evento y al reabrir la ventana, mostrando celdas, barras de rango `(i - (i & -i), i]`, flechas de consulta/actualización y fórmula acumulada (acotado con `"…"` cuando `totalSlots > 64`).
