package apps.ul2025app42

import java.nio.file.{Files, Paths}
import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*
import ujson.Value

object Logic:

  /**
   * Loads all JSON files from the specified directory and converts them to Movies.
   */
  def loadMoviesFromDisk(directoryPath: String): List[Movie] =
    val dir = Paths.get(directoryPath)

    if !Files.exists(dir) || !Files.isDirectory(dir) then
      println(s"[WARN] Directory $directoryPath not found. Returning empty list.")
      return List.empty

    val stream = Files.newDirectoryStream(dir)
    try
      stream.iterator().asScala
        .filter(path => path.toString.endsWith(".json"))
        .map { path =>
          val jsonString = Files.readString(path, StandardCharsets.UTF_8)
          val jsonValue = ujson.read(jsonString)
          Wire.jsonToMovie(jsonValue)
        }
        .toList
    finally
      stream.close()