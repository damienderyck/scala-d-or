package apps.ul2025app42

import ujson.Value

object Wire:

  /**
   * Helper: Converts a generic ujson Value into a Movie Case Class.
   * 
   * @param item ujson Value representing a Movie
   * 
   * @return Movie case class
   */
  def jsonToMovie(item: ujson.Value): Movie =
    Movie(
      id        = item("id").str,
      title     = item("title").str,
      director  = item("director").str,
      year      = item("year").num.toInt,
      actors    = item("actors").arr.map(_.str).toSeq,
      synopsis  = item("synopsis").str,
      posterUrl = item("posterUrl").str
    )

  /**
   * Helper: Converts a Movie Case Class into a generic ujson Object.
   * 
   * @param m Movie case class
   * 
   * @return ujson Object representing the Movie
   */
  def movieToJson(m: Movie): ujson.Obj =
    ujson.Obj(
      "id"        -> m.id,
      "title"     -> m.title,
      "director"  -> m.director,
      "year"      -> m.year,
      "actors"    -> m.actors,
      "synopsis"  -> m.synopsis,
      "posterUrl" -> m.posterUrl
    )

  /**
   * Serializes a list of Movies into a JSON string.
   * 
   * @param movies List of Movie case classes
   * 
   * @return JSON string representing the list of Movies
   */
  def serializeLibrary(movies: List[Movie]): String =
    val jsonList = movies.map(movieToJson)
    ujson.write(jsonList, indent = 2)

  /**
   * Deserializes a JSON string into a list of Movies.
   * 
   * @param jsonString JSON string representing a list of Movies
   * 
   * @return List of Movie case classes
   */
  def deserializeLibrary(jsonString: String): List[Movie] =
    val data = ujson.read(jsonString)
    data.arr.map(jsonToMovie).toList