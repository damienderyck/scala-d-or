package apps.ul2025app42

import munit.FunSuite
import java.nio.file.{Files, Paths}
import java.nio.charset.StandardCharsets
import java.util.Comparator

class MovieDatabaseTests extends FunSuite:

  private val logic = Logic()

  private val testMovie = Movie(
    id = "test-id",
    title = "Test Movie",
    director = "Test Director",
    year = 2024,
    actors = Seq("Actor A", "Actor B"),
    synopsis = "A test synopsis.",
    posterUrl = "http://test.url/img.jpg",
    videoUrl = "http://test.url/video.mp4"
  )

  private val tinyLibrary = List(
    testMovie,
    testMovie.copy(id = "test-id-2", title = "Sequel")
  )

  private val bigLibrary = (1 to 10).map { i => 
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

  test("Wire: Round Trip serialize -> deserialize") {
    val jsonString = Wire.serializeMovies(tinyLibrary)
    val restoredList = Wire.deserializeMovies(jsonString)

    assertEquals(restoredList, tinyLibrary)
  }

  test("Logic: loadMoviesFromDisk should read movies from resources") {
    val loadedMovies = logic.loadMoviesFromDisk("movies.json")

    assert(loadedMovies.nonEmpty)
    assertEquals(loadedMovies.head.title, "A Trip to the Moon")
  }

  test("Logic: loadMoviesFromDisk should return empty list for missing file") {
    val result = logic.loadMoviesFromDisk("path/that/does/not/exist/movies.json")
    
    assertEquals(result, List.empty[Movie])
  }
        
  test("Logic: selectRandomMovies should return exactly N movies") {
    val n = 3
    val selection = logic.selectRandomMovies(bigLibrary, n)
    
    assertEquals(selection.size, n)
  }

  test("Logic: selectRandomMovies should not return duplicates") {
    val selection = logic.selectRandomMovies(bigLibrary, 5)

    assertEquals(selection.toSet.size, selection.size)
  }

  test("Logic: selectRandomMovies should throw exception if N > corpus size") {
    intercept[IllegalArgumentException] {
      logic.selectRandomMovies(tinyLibrary, 5)
    }
  }

  test("Logic: selectRandomMovies should throw exception if N <= 0") {
    intercept[IllegalArgumentException] {
      logic.selectRandomMovies(tinyLibrary, 0)
    }
  }

  test("Logic: selectRandomMovies should exclude movies in the exclude set") {
    val excludedMovies = bigLibrary.take(5).toSet
    val expectedMovies = bigLibrary.drop(5).toSet
    val selection = logic.selectRandomMovies(bigLibrary, 5, excludedMovies)
    
    assertEquals(selection.toSet, expectedMovies)
    assertEquals(selection.size, 5)
  }

  test("Wire: serializeMovies should throw exception for empty Movie ID") {
    val invalidMovie = testMovie.copy(id = "")
    intercept[IllegalArgumentException] {
      Wire.serializeMovies(List(invalidMovie))
    }
  }

  test("Wire: serializeMovies should throw exception for empty Movie Title") {
    val invalidMovie = testMovie.copy(title = "")
    intercept[IllegalArgumentException] {
      Wire.serializeMovies(List(invalidMovie))
    }
  }

  test("Wire: serializeMovies should throw exception for empty Movie Director") {
    val invalidMovie = testMovie.copy(director = "")
    intercept[IllegalArgumentException] {
      Wire.serializeMovies(List(invalidMovie))
    }
  }

  test("Wire: serializeMovies should throw exception for empty Movie Synopsis") {
    val invalidMovie = testMovie.copy(synopsis = "")
    intercept[IllegalArgumentException] {
      Wire.serializeMovies(List(invalidMovie))
    }
  }

  test("Wire: serializeMovies should throw exception for empty Movie PosterUrl") {
    val invalidMovie = testMovie.copy(posterUrl = "")
    intercept[IllegalArgumentException] {
      Wire.serializeMovies(List(invalidMovie))
    }
  }