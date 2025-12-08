package apps.ul2025app42

import cs214.webapp.{*, given}
import cs214.webapp.{DecodingException, UserId}
import scala.util.{Failure, Success, Try}

/**
 * Helper function to construct UserId from String.
 * UserId is an opaque type, so we use a cast to create instances.
 */
private[ul2025app42] def mkUserId(s: String): UserId = s.asInstanceOf[UserId]

/**
 * Wire protocol implementation for serializing Events and Views to/from JSON.
 */
object Wire extends AppWire[Event, View]:
  import Event.*
  import ujson.*

  /**
   * Serializes a list of Movies into a JSON string.
   * 
   * @param movies List of Movie case classes
   * 
   * @return JSON string representing the list of Movies
   */
  def serializeMovies(movies: List[Movie]): String =
    require(movies.nonEmpty, "Movie list cannot be empty")
    ujson.write(ujson.Arr.from(movies.map(movieToJson)), indent = 2)

  /**
   * Deserializes a JSON string into a list of Movies.
   * 
   * @param jsonString JSON string representing a list of Movies
   * 
   * @return List of Movie case classes
   */
  def deserializeMovies(jsonString: String): List[Movie] =
    require(jsonString.nonEmpty, "JSON string of movies cannot be empty")
    ujson.read(jsonString).arr.map(jsonToMovie).toList

  // =========================================================================
  // CLIENT-SERVER COMMUNICATION
  // =========================================================================

  override object eventFormat extends WireFormat[Event]:

    override def encode(event: Event): Value =
      event match
        case ConfigureGame(numRounds, voteMethod) =>
          Obj(
            "type" -> Str("ConfigureGame"),
            "numRounds" -> Num(numRounds),
            "voteMethod" -> Str(voteMethod.toString)
          )

        case StartGame =>
          Obj(
            "type" -> Str("StartGame")
          )

        case SubmitRanking(ranking, comments) =>
          val rankingJson = Obj.from(
            ranking.map { case (movie, position) =>
              movie.id -> Num(position)
            }
          )

          val commentsJson = comments match
            case Some(commentMap) =>
              Obj.from(
                commentMap.map { case (movie, comment) =>
                  movie.id -> Str(comment)
                }
              )
            case None =>
              Null

          Obj(
            "type" -> Str("SubmitRanking"),
            "ranking" -> rankingJson,
            "comments" -> commentsJson
          )

    override def decode(json: Value): Try[Event] =
      Try {
        val obj = json.obj
        obj("type").str match
          case "ConfigureGame" =>
            val numRounds = obj("numRounds").num.toInt
            val voteMethodStr = obj("voteMethod").str

            val voteMethod = voteMethodStr match
              case "Borda"    => VoteMethod.Borda
              case "Copeland" => VoteMethod.Copeland
              case "Kemeny"   => VoteMethod.Kemeny
              case other      => throw DecodingException(s"Invalid vote method: $other")

            ConfigureGame(numRounds, voteMethod)

          case "StartGame" =>
            StartGame

          case "SubmitRanking" =>
            val rankingObj = obj("ranking").obj
            val ranking = rankingObj.map { case (movieId, posJson) =>
              Movie(movieId, "", "", 0, Seq.empty, "", "", "") -> posJson.num.toInt
            }.toMap

            val comments =
              if obj("comments") == Null then None
              else
                val commentsObj = obj("comments").obj
                Some(commentsObj.map { case (movieId, commentJson) =>
                  Movie(movieId, "", "", 0, Seq.empty, "", "", "") -> commentJson.str
                }.toMap)

            SubmitRanking(ranking, comments)

          case other =>
            throw DecodingException(s"Unknown event type: $other")
      }

  override object viewFormat extends WireFormat[View]:

    override def encode(view: View): Value =
      view match
        case LobbyView(isCreator, configuration, waitingForCreator, players) =>
          val configJson = configuration match
            case Some(GameConfiguration(numRounds, voteMethod)) =>
              Obj(
                "numRounds" -> Num(numRounds),
                "voteMethod" -> Str(voteMethod.toString)
              )
            case None =>
              Null

          Obj(
            "viewType" -> Str("LobbyView"),
            "isCreator" -> Bool(isCreator),
            "configuration" -> configJson,
            "waitingForCreator" -> Bool(waitingForCreator),
            "players" -> Arr.from(players.map(uid => Str(uid.toString)))
          )

        case RankingView(movies, roundNumber, isFinalRound, hasSubmitted, playersReady) =>
          val moviesJson = Arr.from(movies.map(movieToJson))

          val playersReadyJson = Obj.from(
            playersReady.map { case (uid, ready) =>
              uid.toString -> Bool(ready)
            }
          )

          Obj(
            "viewType" -> Str("RankingView"),
            "movies" -> moviesJson,
            "roundNumber" -> Num(roundNumber),
            "isFinalRound" -> Bool(isFinalRound),
            "hasSubmitted" -> Bool(hasSubmitted),
            "playersReady" -> playersReadyJson
          )

        case RoundResultsView(roundNumber, winner, allVotes, voteMethod, totalRounds) =>
          val winnerJson = movieToJson(winner)

          val votesJson = Obj.from(
            allVotes.map { case (uid, vote) =>
              uid.toString -> encodeVote(vote)
            }
          )

          Obj(
            "viewType" -> Str("RoundResultsView"),
            "roundNumber" -> Num(roundNumber),
            "winner" -> winnerJson,
            "allVotes" -> votesJson,
            "voteMethod" -> Str(voteMethod.toString),
            "totalRounds" -> Num(totalRounds)
          )

        case FinalResultsView(ultimateWinner, roundHistory, finalRoundVotes, voteMethod) =>
          val winnerJson = movieToJson(ultimateWinner)

          val historyJson = Arr.from(
            roundHistory.map { summary =>
              Obj(
                "roundNumber" -> Num(summary.roundNumber),
                "movies" -> Arr.from(summary.movies.map(movieToJson)),
                "winner" -> movieToJson(summary.winner)
              )
            }
          )

          val votesJson = Obj.from(
            finalRoundVotes.map { case (uid, vote) =>
              uid.toString -> encodeVote(vote)
            }
          )

          Obj(
            "viewType" -> Str("FinalResultsView"),
            "ultimateWinner" -> winnerJson,
            "roundHistory" -> historyJson,
            "finalRoundVotes" -> votesJson,
            "voteMethod" -> Str(voteMethod.toString)
          )

    override def decode(json: Value): Try[View] =
      Try {
        val obj = json.obj
        obj("viewType").str match
          case "LobbyView" =>
            val isCreator = obj("isCreator").bool
            val waitingForCreator = obj("waitingForCreator").bool

            val configuration =
              if obj("configuration") == Null then None
              else
                val configObj = obj("configuration").obj
                Some(GameConfiguration(
                  numRounds = configObj("numRounds").num.toInt,
                  voteMethod = decodeVoteMethod(configObj("voteMethod").str)
                ))

            val players = obj("players").arr.map(uid => mkUserId(uid.str)).toSeq
            LobbyView(isCreator, configuration, waitingForCreator, players)

          case "RankingView" =>
            val movies = obj("movies").arr.map(jsonToMovie).toSeq
            val roundNumber = obj("roundNumber").num.toInt
            val isFinalRound = obj("isFinalRound").bool
            val hasSubmitted = obj("hasSubmitted").bool

            val playersReadyObj = obj("playersReady").obj
            val playersReady = playersReadyObj.map { case (uidStr, readyJson) =>
              mkUserId(uidStr) -> readyJson.bool
            }.toMap

            RankingView(movies, roundNumber, isFinalRound, hasSubmitted, playersReady)

          case "RoundResultsView" =>
            val roundNumber = obj("roundNumber").num.toInt
            val winner = jsonToMovie(obj("winner"))
            val voteMethod = decodeVoteMethod(obj("voteMethod").str)
            val totalRounds = obj("totalRounds").num.toInt

            val votesObj = obj("allVotes").obj
            val allVotes = votesObj.map { case (uidStr, voteJson) =>
              mkUserId(uidStr) -> decodeVote(voteJson)
            }.toMap

            RoundResultsView(roundNumber, winner, allVotes, voteMethod, totalRounds)

          case "FinalResultsView" =>
            val ultimateWinner = jsonToMovie(obj("ultimateWinner"))
            val voteMethod = decodeVoteMethod(obj("voteMethod").str)

            val historyArr = obj("roundHistory").arr
            val roundHistory = historyArr.map { summaryJson =>
              val summaryObj = summaryJson.obj
              RoundSummary(
                roundNumber = summaryObj("roundNumber").num.toInt,
                movies = summaryObj("movies").arr.map(jsonToMovie).toSeq,
                winner = jsonToMovie(summaryObj("winner"))
              )
            }.toSeq

            val votesObj = obj("finalRoundVotes").obj
            val finalRoundVotes = votesObj.map { case (uidStr, voteJson) =>
              mkUserId(uidStr) -> decodeVote(voteJson)
            }.toMap

            FinalResultsView(ultimateWinner, roundHistory, finalRoundVotes, voteMethod)

          case other =>
            throw DecodingException(s"Unknown view type: $other")
      }

  /**
   * Helper: Validates movie requirements.
   * 
   * @param m Movie case class
   * 
   * @return Movie case class if requirements are met
   * @throws IllegalArgumentException if requirements are not met
   */
  private def movieRequirements(m: Movie): Movie =
    require(m.id.nonEmpty, "Movie ID cannot be empty")
    require(m.title.nonEmpty, "Movie title cannot be empty")
    require(m.director.nonEmpty, "Movie director cannot be empty")
    require(m.synopsis.nonEmpty, "Movie synopsis cannot be empty")
    require(m.posterUrl.nonEmpty, "Movie poster URL cannot be empty")
    m

  /**
   * Helper: Converts a generic ujson Value into a Movie Case Class.
   * 
   * @param item ujson Value representing a Movie
   * 
   * @return Movie case class if requirements are met
   * @throws IllegalArgumentException if a required field is missing
   */
  private def jsonToMovie(item: ujson.Value): Movie =
    require(item.obj.contains("id"), "Movie must have an id")
    require(item.obj.contains("title"), "Movie must have a title")
    require(item.obj.contains("director"), "Movie must have a director")
    require(item.obj.contains("year"), "Movie must have a year")
    require(item.obj.contains("actors"), "Movie must have actors or an empty list")
    require(item.obj.contains("synopsis"), "Movie must have a synopsis")
    require(item.obj.contains("posterUrl"), "Movie must have a poster URL")
    require(item.obj.contains("videoUrl"), "Movie must have a video URL")

    movieRequirements(Movie(
      id = item("id").str,
      title = item("title").str,
      director = item("director").str,
      year = item("year").num.toInt,
      actors = item("actors").arr.map(_.str).toSeq,
      synopsis = item("synopsis").str,
      posterUrl = item("posterUrl").str,
      videoUrl = item("videoUrl").str
    ))

  /**
   * Helper: Converts a Movie Case Class into a generic ujson Object.
   * 
   * @param m Movie case class
   * 
   * @return ujson Object representing the Movie
   */
  private def movieToJson(m: Movie): ujson.Obj =
    movieRequirements(m)
    ujson.Obj(
      "id" -> m.id,
      "title" -> m.title,
      "director" -> m.director,
      "year" -> m.year,
      "actors" -> ujson.Arr.from(m.actors.map(ujson.Str(_))),
      "synopsis" -> m.synopsis,
      "posterUrl" -> m.posterUrl,
      "videoUrl" -> m.videoUrl
    )

  private def encodeVote(vote: Vote): Value =
    val rankingJson = Obj.from(
      vote.ranking.map { case (movie, position) =>
        movie.id -> Num(position)
      }
    )

    val commentsJson = vote.comments match
      case Some(commentMap) =>
        Obj.from(
          commentMap.map { case (movie, comment) =>
            movie.id -> Str(comment)
          }
        )
      case None => Null

    Obj(
      "userId" -> Str(vote.userId.toString),
      "ranking" -> rankingJson,
      "comments" -> commentsJson
    )

  private def decodeVote(json: Value): Vote =
    val obj = json.obj
    val userId = mkUserId(obj("userId").str)

    val rankingObj = obj("ranking").obj
    val ranking = rankingObj.map { case (movieId, posJson) =>
      Movie(movieId, "", "", 0, Seq.empty, "", "", "") -> posJson.num.toInt
    }.toMap

    val comments =
      if obj("comments") == Null then None
      else
        val commentsObj = obj("comments").obj
        Some(commentsObj.map { case (movieId, commentJson) =>
          Movie(movieId, "", "", 0, Seq.empty, "", "", "") -> commentJson.str
        }.toMap)

    Vote(userId, ranking, comments)

  private def decodeVoteMethod(str: String): VoteMethod =
    str match
      case "Borda"    => VoteMethod.Borda
      case "Copeland" => VoteMethod.Copeland
      case "Kemeny"   => VoteMethod.Kemeny
      case other      => throw DecodingException(s"Invalid vote method: $other")

end Wire