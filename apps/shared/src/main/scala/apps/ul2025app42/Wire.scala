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

  // =========================================================================
  // DATABASE HELPERS (for file I/O - Damien's implementation)
  // =========================================================================

  /**
   * Convert JSON to Movie object (for database deserialization).
   */
  def jsonToMovie(item: ujson.Value): Movie =
    Movie(
      id = item("id").str,
      title = item("title").str,
      director = item("director").str,
      year = item("year").num.toInt,
      actors = item("actors").arr.map(_.str).toSeq,
      synopsis = item("synopsis").str,
      posterUrl = item("posterUrl").str
    )

  /**
   * Convert Movie to JSON object (for database serialization).
   */
  def movieToJson(m: Movie): ujson.Obj =
    ujson.Obj(
      "id" -> m.id,
      "title" -> m.title,
      "director" -> m.director,
      "year" -> m.year,
      "actors" -> ujson.Arr.from(m.actors),
      "synopsis" -> m.synopsis,
      "posterUrl" -> m.posterUrl
    )

  /**
   * Serialize a list of movies to JSON string (for database storage).
   */
  def serializeLibrary(movies: List[Movie]): String =
    ujson.write(ujson.Arr.from(movies.map(movieToJson)))

  /**
   * Deserialize JSON string to list of movies (for database loading).
   */
  def deserializeLibrary(jsonString: String): List[Movie] =
    ujson.read(jsonString).arr.map(jsonToMovie).toList

  // =========================================================================
  // CLIENT-SERVER COMMUNICATION (AppWire implementation)
  // =========================================================================

  //  serialize : client to server

  /**
   * Format
   */
  override object eventFormat extends WireFormat[Event]:

    /**
     * Encode an Event into JSON format.
     *
     * @param event The event to encode
     * @return JSON representation of the event
     */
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
          // Encode ranking
          val rankingJson = Obj.from(
            ranking.map { case (movie, position) =>
              movie.id -> Num(position)
            }
          )

          // Encode optional comments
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

    /**
     * Decode JSON into an Event object.
     *
     * @param json The JSON value to decode
     * @return Try containing the decoded Event or a failure
     */
    override def decode(json: Value): Try[Event] =
      Try {
        val obj = json.obj
        obj("type").str match
          case "ConfigureGame" =>
            val numRounds = obj("numRounds").num.toInt
            val voteMethodStr = obj("voteMethod").str

            // Parse VoteMethod enum from string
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
              Movie(movieId, "", "", 0, Seq.empty, "", "") -> posJson.num.toInt
            }.toMap

            // Decode optional comments
            val comments =
              if obj("comments") == Null then None
              else
                val commentsObj = obj("comments").obj
                Some(commentsObj.map { case (movieId, commentJson) =>
                  Movie(movieId, "", "", 0, Seq.empty, "", "") -> commentJson.str
                }.toMap)

            SubmitRanking(ranking, comments)

          case other =>
            throw DecodingException(s"Unknown event type: $other")
      }


  // serialise : server to client

  /**
   * Format
   */
  override object viewFormat extends WireFormat[View]:

    /**
     * Encode view to json
     *
     * @param view The view to encode
     * @return JSON representation of the view
     */
    override def encode(view: View): Value =
      view match
        case LobbyView(isCreator, configuration, waitingForCreator, players) =>
          // Encode optional configuration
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
          // Encode movies
          val moviesJson = Arr.from(movies.map(encodeMovie))

          // Encode playersReady map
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
          // Encode winner movie
          val winnerJson = encodeMovie(winner)

          // Encode all votes: Map[UserId, Vote]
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
          // Encode ultimate winner
          val winnerJson = encodeMovie(ultimateWinner)

          // Encode round history
          val historyJson = Arr.from(
            roundHistory.map { summary =>
              Obj(
                "roundNumber" -> Num(summary.roundNumber),
                "movies" -> Arr.from(summary.movies.map(encodeMovie)),
                "winner" -> encodeMovie(summary.winner)
              )
            }
          )

          // Encode final round votes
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

    /**
     * Decode json to view
     *
     * @param json The JSON value to decode
     * @return Try containing the decoded View or a failure
     */
    override def decode(json: Value): Try[View] =
      Try {
        val obj = json.obj
        obj("viewType").str match
          case "LobbyView" =>
            val isCreator = obj("isCreator").bool
            val waitingForCreator = obj("waitingForCreator").bool

            // Decode optional configuration
            val configuration =
              if obj("configuration") == Null then None
              else
                val configObj = obj("configuration").obj
                Some(GameConfiguration(
                  numRounds = configObj("numRounds").num.toInt,
                  voteMethod = decodeVoteMethod(configObj("voteMethod").str)
                ))

            // Decode players list
            val players = obj("players").arr.map(uid => mkUserId(uid.str)).toSeq

            LobbyView(isCreator, configuration, waitingForCreator, players)

          case "RankingView" =>
            val movies = obj("movies").arr.map(decodeMovie).toSeq
            val roundNumber = obj("roundNumber").num.toInt
            val isFinalRound = obj("isFinalRound").bool
            val hasSubmitted = obj("hasSubmitted").bool

            // Decode playersReady map
            val playersReadyObj = obj("playersReady").obj
            val playersReady = playersReadyObj.map { case (uidStr, readyJson) =>
              mkUserId(uidStr) -> readyJson.bool
            }.toMap

            RankingView(movies, roundNumber, isFinalRound, hasSubmitted, playersReady)

          case "RoundResultsView" =>
            val roundNumber = obj("roundNumber").num.toInt
            val winner = decodeMovie(obj("winner"))
            val voteMethod = decodeVoteMethod(obj("voteMethod").str)
            val totalRounds = obj("totalRounds").num.toInt

            // Decode all votes
            val votesObj = obj("allVotes").obj
            val allVotes = votesObj.map { case (uidStr, voteJson) =>
              mkUserId(uidStr) -> decodeVote(voteJson)
            }.toMap

            RoundResultsView(roundNumber, winner, allVotes, voteMethod, totalRounds)

          case "FinalResultsView" =>
            val ultimateWinner = decodeMovie(obj("ultimateWinner"))
            val voteMethod = decodeVoteMethod(obj("voteMethod").str)

            // Decode round history
            val historyArr = obj("roundHistory").arr
            val roundHistory = historyArr.map { summaryJson =>
              val summaryObj = summaryJson.obj
              RoundSummary(
                roundNumber = summaryObj("roundNumber").num.toInt,
                movies = summaryObj("movies").arr.map(decodeMovie).toSeq,
                winner = decodeMovie(summaryObj("winner"))
              )
            }.toSeq

            // Decode final round votes
            val votesObj = obj("finalRoundVotes").obj
            val finalRoundVotes = votesObj.map { case (uidStr, voteJson) =>
              mkUserId(uidStr) -> decodeVote(voteJson)
            }.toMap

            FinalResultsView(ultimateWinner, roundHistory, finalRoundVotes, voteMethod)

          case other =>
            throw DecodingException(s"Unknown view type: $other")
      }

   // helpers
    /**
     * Encode a Movie object to JSON.
     * w/ all movie metadata
     */
    private def encodeMovie(movie: Movie): Value =
      Obj(
        "id" -> Str(movie.id),
        "title" -> Str(movie.title),
        "director" -> Str(movie.director),
        "year" -> Num(movie.year),
        "actors" -> Arr.from(movie.actors.map(Str(_))),
        "synopsis" -> Str(movie.synopsis),
        "posterUrl" -> Str(movie.posterUrl)
      )

    /**
     * Encode a Vote object to JSON.
     */
    private def encodeVote(vote: Vote): Value =
      // Encode ranking: Map[Movie, Int] → JSON object with movie IDs as keys
      val rankingJson = Obj.from(
        vote.ranking.map { case (movie, position) =>
          movie.id -> Num(position)
        }
      )

      // Encode optional comments
      val commentsJson = vote.comments match
        case Some(commentMap) =>
          Obj.from(
            commentMap.map { case (movie, comment) =>
              movie.id -> Str(comment)
            }
          )
        case None =>
          Null

      Obj(
        "userId" -> Str(vote.userId.toString),
        "ranking" -> rankingJson,
        "comments" -> commentsJson
      )

    // helpers to decode

    /**
     * Decode a Movie object from JSON.
     * Reconstructs metadata
     */
    private def decodeMovie(json: Value): Movie =
      val obj = json.obj
      Movie(
        id = obj("id").str,
        title = obj("title").str,
        director = obj("director").str,
        year = obj("year").num.toInt,
        actors = obj("actors").arr.map(_.str).toSeq,
        synopsis = obj("synopsis").str,
        posterUrl = obj("posterUrl").str
      )

    /**
     * Decode a Vote object from JSON.
     */
    private def decodeVote(json: Value): Vote =
      val obj = json.obj
      val userId = mkUserId(obj("userId").str)

      // Decode ranking
      val rankingObj = obj("ranking").obj
      val ranking = rankingObj.map { case (movieId, posJson) =>
        Movie(movieId, "", "", 0, Seq.empty, "", "") -> posJson.num.toInt
      }.toMap

      // Decode optional comments
      val comments =
        if obj("comments") == Null then None
        else
          val commentsObj = obj("comments").obj
          Some(commentsObj.map { case (movieId, commentJson) =>
            Movie(movieId, "", "", 0, Seq.empty, "", "") -> commentJson.str
          }.toMap)

      Vote(userId, ranking, comments)

    /**
     * Decode a VoteMethod enum from string.
     */
    private def decodeVoteMethod(str: String): VoteMethod =
      str match
        case "Borda"    => VoteMethod.Borda
        case "Copeland" => VoteMethod.Copeland
        case "Kemeny"   => VoteMethod.Kemeny
        case other      => throw DecodingException(s"Invalid vote method: $other")

end Wire
