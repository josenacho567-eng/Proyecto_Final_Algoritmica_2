import scalafx.scene.image.Image
import scala.collection.concurrent.TrieMap
import scala.util.Try

/** Lazy loader for Movie Collection sprite and background resources. */
object MovieResources:
  val Background = "background.png"
  val DvdBoxBlue = "dvd-box-blue.png"
  val DvdBoxGreen = "dvd-box-green.png"
  val DvdBoxOrange = "dvd-box-orange.png"
  val PersonIdle = "person-idle.png"
  val PersonReach = "person-reach.png"
  val PersonLift = "person-lift.png"
  val PersonPlace = "person-place.png"

  private val BasePath = "/movie-collection/"
  private val cache = TrieMap.empty[String, Option[Image]]

  def image(name: String): Option[Image] =
    cache.getOrElseUpdate(name, loadImage(BasePath + name))

  private def loadImage(resourcePath: String): Option[Image] =
    Try(Option(getClass.getResource(resourcePath))).toOption.flatten.flatMap { url =>
      Try {
        val img = new Image(url.toExternalForm)
        if img.isError then None else Some(img)
      }.toOption.flatten
    }
