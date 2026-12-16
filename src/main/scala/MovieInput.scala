object MovieInput:
  /** Parses the number of movies `m` from a text field. */
  def parseMovieCount(raw: String): Either[String, Int] =
    val trimmed = raw.trim
    if trimmed.isEmpty then Left("Ingresa la cantidad de películas (m ≥ 1).")
    else
      trimmed.toIntOption match
        case Some(m) if m >= 1 => Right(m)
        case Some(_)           => Left("La cantidad de películas debe ser al menos 1.")
        case None              => Left(s"Cantidad de películas inválida: '$trimmed'.")

  /** Parses the sequence of movie requests separated by spaces, commas, or newlines. */
  def parseRequests(raw: String, movieCount: Int): Either[String, Vector[Int]] =
    val trimmed = raw.trim
    if trimmed.isEmpty then Right(Vector.empty)
    else
      val tokens = trimmed.split("[\\s,;]+").toVector.filter(_.nonEmpty)
      val parsed = Vector.newBuilder[Int]
      var error: Option[String] = None
      var idx = 0
      while idx < tokens.size && error.isEmpty do
        val token = tokens(idx)
        token.toIntOption match
          case Some(id) if id >= 1 && id <= movieCount =>
            parsed += id
          case Some(id) =>
            error = Some(s"La película $id está fuera del rango [1, $movieCount].")
          case None =>
            error = Some(s"Solicitud inválida: '$token'.")
        idx += 1
      error.toLeft(parsed.result())

