import TexasSummers.{Campus, Point}
import scala.util.{Failure, Success, Try}

/** Parseo de la entrada y validación del campo de coordenadas. */
object TexasInput:
  def parse(input: Iterator[String]): Campus =
    val tokens = input.flatMap(_.split("\\s+").iterator.filter(_.nonEmpty))
    def readPoint(): Point = Point(BigInt(tokens.next()), BigInt(tokens.next()))
    val count = tokens.next().toInt
    require(count >= 0 && count <= 2500, "Debe haber entre 0 y 2500 sombras.")
    val shade = Vector.fill(count)(readPoint())
    val dormitory = readPoint()
    val classroom = readPoint()
    require(shade.distinct.size == shade.size, "Las coordenadas de las sombras deben ser distintas.")
    require(!tokens.hasNext, "Sobran datos después de las coordenadas del aula.")
    Campus(shade, dormitory, classroom)

  def validateField(raw: String): Either[String, Campus] =
    Try(parse(raw.linesIterator)) match
      case Success(campus) => Right(campus)
      case Failure(error: IllegalArgumentException) if !error.isInstanceOf[NumberFormatException] =>
        Left(error.getMessage.stripPrefix("requirement failed: "))
      case Failure(_) => Left("Ingresa la cantidad de sombras y un par de enteros por punto.")

  def run(input: Iterator[String]): String =
    val campus = parse(input)
    TexasSummers.solve(campus.shade, campus.dormitory, campus.classroom).output

  def main(args: Array[String]): Unit =
    println(run(scala.io.Source.stdin.getLines()))
