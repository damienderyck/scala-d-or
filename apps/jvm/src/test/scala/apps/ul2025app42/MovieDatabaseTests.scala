package apps.ul2025app42

import munit.FunSuite
import java.nio.file.{Files, Paths}
import java.nio.charset.StandardCharsets
import java.util.Comparator

class MovieDatabaseTests extends FunSuite:

  val testMovie = Movie(
    id = "test-id",
    title = "Test Movie",
    director = "Test Director",
    year = 2024,
    actors = Seq("Actor A", "Actor B"),
    synopsis = "A test synopsis.",
    posterUrl = "http://test.url/img.jpg"
  )

  val tinyLibrary = List(
    testMovie,
    testMovie.copy(id = "test-id-2", title = "Sequel")
  )

  val bigLibrary = (1 to 10).map { i => 
    testMovie.copy(id = s"id-$i", title = s"Movie $i") 
  }.toList

  def withTempDir(testCode: String => Unit): Unit =
    val tempDir = Files.createTempDirectory("movie_db_test_")
    try {
      testCode(tempDir.toString)
    } finally {
      Files.walk(tempDir)
        .sorted(Comparator.reverseOrder())
        .forEach(path => Files.delete(path))
    }

  def saveMovieForTest(m: Movie, dir: String): Unit =
    val path = Paths.get(dir, s"${m.id}.json")
    val jsonString = ujson.write(Wire.movieToJson(m))
    Files.write(path, jsonString.getBytes(StandardCharsets.UTF_8))

  test("Wire: movieToJson should create a valid JSON object") {
    val json = Wire.movieToJson(testMovie)
    
    assertEquals(json("id").str, "test-id")
    assertEquals(json("title").str, "Test Movie")
    assertEquals(json("year").num.toInt, 2024)
    assertEquals(json("actors").arr.map(_.str).toSeq, Seq("Actor A", "Actor B"))
  }

  test("Wire: Round Trip serialize -> deserialize") {
    val jsonString = Wire.serializeLibrary(tinyLibrary)
    val restoredList = Wire.deserializeLibrary(jsonString)

    assertEquals(restoredList, tinyLibrary)
  }

  test("Logic: loadMoviesFromDisk should read files correctly") {
    withTempDir { tempPath =>
      tinyLibrary.foreach(m => saveMovieForTest(m, tempPath))
      val loadedMovies = Logic.loadMoviesFromDisk(tempPath)

      assertEquals(loadedMovies.size, tinyLibrary.size)
      assertEquals(loadedMovies.toSet, tinyLibrary.toSet)
    }
  }

  test("Logic: loadMoviesFromDisk should return empty list for bad path") {
    val result = Logic.loadMoviesFromDisk("path/that/does/not/exist/12345")

    assertEquals(result, List.empty[Movie])
  }
        
  test("Logic: selectRandomMovies should return exactly N movies") {
    val n = 3
    val selection = Logic.selectRandomMovies(bigLibrary, n)
    
    assertEquals(selection.size, n)
  }

  test("Logic: selectRandomMovies should not return duplicates") {
    val selection = Logic.selectRandomMovies(bigLibrary, 5)

    assertEquals(selection.toSet.size, selection.size)
  }

  test("Logic: selectRandomMovies should throw exception if N > corpus size") {
    intercept[IllegalArgumentException] {
      Logic.selectRandomMovies(tinyLibrary, 5)
    }
  }