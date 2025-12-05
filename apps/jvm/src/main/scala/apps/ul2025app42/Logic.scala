package apps.ul2025app42

import cs214.webapp.*
import cs214.webapp.server.StateMachine
import java.nio.file.{Files, Paths}
import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Success, Failure}

/**
 * State machine implementation for the movie voting game.
 *
 * Game flow: Lobby → RoundActive → RoundResults → (repeat) → FinalRound → FinalResults
 */
class Logic extends StateMachine[Event, State, View]:

  // Constants
  private val MOVIES_PER_ROUND = 5
  private val RESULTS_PAUSE_MS = 3000
  private val MIN_PLAYERS = 2
  private val VALID_ROUND_COUNTS = Set(1, 2, 3)
  private val MOVIE_DB_NAME = "movies.json"

  // Load movie library at class instantiation
  private val movieLibrary: List[Movie] = Logic.loadMoviesFromDisk(MOVIE_DB_NAME)

  val appInfo: AppInfo = AppInfo(
    id = "ul2025app42",
    name = "Movie Night Voting Game",
    description = "Collaborative movie selection using ranked-choice voting (Borda, Copeland, Kemeny)",
    year = 2025
  )

  override val wire = apps.ul2025app42.Wire

  /**
   * Creates initial game state with all players in lobby.
   */
  override def init(clients: Seq[UserId]): State =
    require(movieLibrary.size >= MOVIES_PER_ROUND,
      s"Need at least $MOVIES_PER_ROUND movies in database, found ${movieLibrary.size}")
    require(clients.nonEmpty, "Need at least one player")

    State.initial(clients.head, clients)
      .ensuring(state =>
        state.currentPhase == GamePhase.Lobby &&
        state.players == clients &&
        state.players.nonEmpty &&
        state.currentRoundNumber == 0
      )

  /**
   * Handles state transitions based on user events.
   * Returns sequence of actions (Render, Pause) to execute.
   */
  override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] =
    require(state.players.contains(userId), s"User $userId is not a player in this game")

    event match
      case Event.ConfigureGame(numRounds, voteMethod) =>
        handleConfigureGame(state, userId, numRounds, voteMethod)

      case Event.StartGame =>
        handleStartGame(state, userId)

      case Event.SubmitRanking(ranking, comments) =>
        handleSubmitRanking(state, userId, ranking, comments)

  /**
   * Projects internal state to user-specific view.
   */
  override def project(state: State)(userId: UserId): View =
    require(state.players.contains(userId), s"User $userId is not a player in this game")

    state.currentPhase match
      case GamePhase.Lobby =>
        LobbyView(
          isCreator = state.isCreator(userId),
          configuration =
            if state.isConfigured then
              Some(GameConfiguration(state.numRounds.get, state.voteMethod.get))
            else None,
          waitingForCreator = !state.isConfigured,
          players = state.players
        )

      case GamePhase.RoundActive =>
        require(state.currentMovies.nonEmpty, "RoundActive must have movies")
        require(state.voteMethod.isDefined, "RoundActive must have vote method configured")

        RankingView(
          movies = state.currentMovies,
          roundNumber = state.currentRoundNumber,
          isFinalRound = false,
          hasSubmitted = state.hasVoted.getOrElse(userId, false),
          playersReady = state.hasVoted
        )

      case GamePhase.FinalRound =>
        require(state.currentMovies.nonEmpty, "FinalRound must have movies")
        require(state.roundWinners.nonEmpty, "FinalRound must have previous winners")

        RankingView(
          movies = state.currentMovies,
          roundNumber = state.currentRoundNumber,
          isFinalRound = true,
          hasSubmitted = state.hasVoted.getOrElse(userId, false),
          playersReady = state.hasVoted
        )

      case GamePhase.RoundResults =>
        require(state.roundWinners.nonEmpty, "RoundResults must have a winner")
        require(state.voteMethod.isDefined, "RoundResults must have vote method configured")

        RoundResultsView(
          roundNumber = state.currentRoundNumber,
          winner = state.roundWinners.last,
          allVotes = state.votes,
          voteMethod = state.voteMethod.get,
          totalRounds = state.numRounds.get
        )

      case GamePhase.FinalResults =>
        require(state.roundWinners.nonEmpty, "FinalResults must have winners")
        require(state.voteMethod.isDefined, "FinalResults must have vote method configured")

        FinalResultsView(
          ultimateWinner = state.roundWinners.last,
          roundHistory = state.roundHistory,
          finalRoundVotes = state.votes,
          voteMethod = state.voteMethod.get
        )


  // helpers
  /**
   * Handle ConfigureGame event - only creator can set rounds and vote method.
   */
  private def handleConfigureGame(
    state: State,
    userId: UserId,
    numRounds: Int,
    voteMethod: VoteMethod
  ): Try[Seq[Action[State]]] =
    if !state.isCreator(userId) then
      Failure(IllegalMoveException("Only the game creator can configure settings"))
    else if state.currentPhase != GamePhase.Lobby then
      Failure(IllegalMoveException("Can only configure game in lobby"))
    else if !VALID_ROUND_COUNTS.contains(numRounds) then
      Failure(IllegalMoveException(s"Invalid round count: $numRounds (must be 1, 2, or 3)"))
    else
      val newState = state.copy(
        numRounds = Some(numRounds),
        voteMethod = Some(voteMethod)
      ).ensuring(state =>
        state.numRounds.contains(numRounds) &&
        state.voteMethod.contains(voteMethod) &&
        state.isConfigured
      )

      Success(Seq(Action.Render(newState)))

  /**
   * Handle StartGame event - transitions from Lobby to first RoundActive.
   */
  private def handleStartGame(state: State, userId: UserId): Try[Seq[Action[State]]] =
    if !state.isCreator(userId) then
      Failure(IllegalMoveException("Only the game creator can start the game"))
    else if state.currentPhase != GamePhase.Lobby then
      Failure(IllegalMoveException("Game has already started"))
    else if !state.isConfigured then
      Failure(IllegalMoveException("Game not configured (set rounds and vote method first)"))
    else if state.players.size < MIN_PLAYERS then
      Failure(IllegalMoveException(s"Need at least $MIN_PLAYERS players to start"))
    else
      val movies = selectRandomMovies(MOVIES_PER_ROUND)
      val newState = state.copy(
        currentPhase = GamePhase.RoundActive,
        currentRoundNumber = 1,
        currentMovies = movies,
        votes = Map.empty,
        hasVoted = state.players.map(_ -> false).toMap
      ).ensuring(state =>
        state.currentPhase == GamePhase.RoundActive &&
        state.currentRoundNumber == 1 &&
        state.currentMovies.size == MOVIES_PER_ROUND &&
        state.votes.isEmpty &&
        state.hasVoted.size == state.players.size &&
        state.hasVoted.values.forall(_ == false)
      )

      Success(Seq(Action.Render(newState)))

  /**
   * Handle SubmitRanking event
   */
  private def handleSubmitRanking(
    state: State,
    userId: UserId,
    ranking: Map[Movie, Int],
    comments: Option[Map[Movie, String]]
  ): Try[Seq[Action[State]]] =
    require(ranking.nonEmpty, "Ranking cannot be empty")

    // Validate phase
    if state.currentPhase != GamePhase.RoundActive && state.currentPhase != GamePhase.FinalRound then
      Failure(IllegalMoveException("Cannot submit ranking in current phase"))
    // Validate not already voted
    else if state.hasVoted.getOrElse(userId, false) then
      Failure(IllegalMoveException("You have already submitted your ranking this round"))
    // Validate ranking structure
    else
      validateRanking(ranking, state.currentMovies) match
        case Failure(ex) => Failure(ex)
        case Success(_) =>
          // Resolve stub movies to actual movies from current round
          val resolvedVote = resolveVote(
            Vote(userId, ranking, comments),
            state.currentMovies
          )

          // Update state with new vote
          val newVotes = state.votes + (userId -> resolvedVote)
          val newHasVoted = state.hasVoted.updated(userId, true)
          val tempState = state.copy(votes = newVotes, hasVoted = newHasVoted)
            .ensuring(state =>
              state.votes.contains(userId) &&
              state.hasVoted(userId) == true &&
              state.votes.size <= state.players.size
            )

          // Check if all players have voted
          if tempState.allPlayersVoted then
            handleRoundComplete(tempState)
          else
            Success(Seq(Action.Render(tempState)))

  /**
   * Handle round completion - compute winner and transition to results or next phase.
   */
  private def handleRoundComplete(state: State): Try[Seq[Action[State]]] =
    require(state.allPlayersVoted, "All players must have voted")
    require(state.votes.nonEmpty, "Must have at least one vote")
    require(state.voteMethod.isDefined, "Vote method must be configured")

    // Aggregate votes to determine winner
    val winner = RankAggregator.aggregate(
      state.voteMethod.get,
      state.votes.values.toList
    )

    require(state.currentMovies.contains(winner), "Winner must be from current round movies")

    val newRoundWinners = state.roundWinners :+ winner

    // Build round summary for history
    val roundSummary = RoundSummary(
      roundNumber = state.currentRoundNumber,
      movies = state.currentMovies,
      winner = winner
    )
    val newRoundHistory = state.roundHistory :+ roundSummary

    // State showing results
    val resultState = state.copy(
      currentPhase = GamePhase.RoundResults,
      roundWinners = newRoundWinners,
      roundHistory = newRoundHistory
    ).ensuring(state =>
      state.currentPhase == GamePhase.RoundResults &&
      state.roundWinners.nonEmpty &&
      state.roundHistory.nonEmpty &&
      state.roundWinners.size == state.roundHistory.size
    )

    // Determine next phase after showing results
    val nextPhaseState = determineNextPhase(resultState)

    Success(Seq(
      Action.Render(resultState),
      Action.Pause(RESULTS_PAUSE_MS),
      Action.Render(nextPhaseState)
    ))

  /**
   * Determines next phase after RoundResults based on game progress.
   */
  private def determineNextPhase(state: State): State =
    require(state.currentPhase == GamePhase.RoundResults, "Must be in RoundResults phase")
    require(state.numRounds.isDefined, "Number of rounds must be configured")

    val totalRounds = state.numRounds.get

    // Single round game - go directly to final results
    if totalRounds == 1 then
      state.copy(currentPhase = GamePhase.FinalResults)
        .ensuring(_.currentPhase == GamePhase.FinalResults)

    // More regular rounds to play
    else if state.currentRoundNumber < totalRounds then
      val movies = selectRandomMovies(MOVIES_PER_ROUND)
      state.copy(
        currentPhase = GamePhase.RoundActive,
        currentRoundNumber = state.currentRoundNumber + 1,
        currentMovies = movies,
        votes = Map.empty,
        hasVoted = state.players.map(_ -> false).toMap
      ).ensuring(state =>
        state.currentPhase == GamePhase.RoundActive &&
        state.currentMovies.size == MOVIES_PER_ROUND &&
        state.votes.isEmpty &&
        state.hasVoted.values.forall(_ == false)
      )

    // All regular rounds complete - start final round with winners
    else
      require(state.roundWinners.size == totalRounds,
        s"Must have exactly $totalRounds winners before final round")

      state.copy(
        currentPhase = GamePhase.FinalRound,
        currentRoundNumber = state.currentRoundNumber + 1,
        currentMovies = state.roundWinners,
        votes = Map.empty,
        hasVoted = state.players.map(_ -> false).toMap
      ).ensuring(state =>
        state.currentPhase == GamePhase.FinalRound &&
        state.currentMovies == state.roundWinners &&
        state.votes.isEmpty &&
        state.hasVoted.values.forall(_ == false)
      )

  /**
   * Validates ranking has correct structure (all movies, positions 1-5).
   */
  private def validateRanking(
    ranking: Map[Movie, Int],
    expectedMovies: Seq[Movie]
  ): Try[Unit] =
    require(expectedMovies.nonEmpty, "Expected movies cannot be empty")

    val rankingMovieIds = ranking.keySet.map(_.id)
    val expectedMovieIds = expectedMovies.map(_.id).toSet

    if rankingMovieIds != expectedMovieIds then
      Failure(IllegalMoveException("Ranking must include exactly the movies from this round"))
    else if ranking.values.toSet != (1 to expectedMovies.size).toSet then
      Failure(IllegalMoveException(s"Ranking positions must be unique and range from 1 to ${expectedMovies.size}"))
    else
      Success(())

  /**
   * Resolves stub Movie objects from wire deserialization to actual Movie objects.
   * Wire protocol only sends movie IDs, so we need to match them with full metadata.
   */
  private def resolveVote(vote: Vote, actualMovies: Seq[Movie]): Vote =
    require(actualMovies.nonEmpty, "Actual movies cannot be empty")
    require(vote.ranking.nonEmpty, "Vote ranking cannot be empty")

    val movieMap = actualMovies.map(m => m.id -> m).toMap

    val resolvedRanking = vote.ranking.map { case (stubMovie, position) =>
      movieMap.getOrElse(stubMovie.id, stubMovie) -> position
    }

    val resolvedComments = vote.comments.map { commentMap =>
      commentMap.map { case (stubMovie, comment) =>
        movieMap.getOrElse(stubMovie.id, stubMovie) -> comment
      }
    }

    Vote(vote.userId, resolvedRanking, resolvedComments)
      .ensuring(resolved =>
        resolved.ranking.size == vote.ranking.size &&
        resolved.userId == vote.userId
      )

  /**
   * Selects N random movies from the library.
   */
  private def selectRandomMovies(n: Int): Seq[Movie] =
    require(n > 0, "Number of movies must be positive")
    require(n <= movieLibrary.size, s"Cannot select $n movies, only ${movieLibrary.size} available")

    Logic.selectRandomMovies(movieLibrary, n)
      .ensuring(movies =>
        movies.size == n &&
        movies.distinct.size == n
      )

end Logic

object Logic:

  /**
   * Loads the movie library from a single JSON file.
   * 
   * @param fileName Name of the JSON database file (e.g., "movies.json")
   * 
   * @return List of Movie objects loaded from the file
   * @throws IllegalArgumentException if fileName is empty
   */
  def loadMoviesFromDisk(fileName: String): List[Movie] =
    require(fileName.nonEmpty, "File name cannot be empty")
    try
      val resourceStream = getClass.getClassLoader.getResourceAsStream(fileName)
      require(resourceStream != null, s"Resource file $fileName not found")

      val jsonString = scala.io.Source.fromInputStream(resourceStream).mkString
      Wire.deserializeMovies(jsonString)
        .ensuring(movies => movies.forall(m => m.id.nonEmpty && m.title.nonEmpty))
    catch
      case e: Exception =>
        println(s"[ERROR] Failed to parse database file: ${e.getMessage}")
        List.empty

  /**
   * Pure function that returns N random movies from the list.
   * 
   * @param movies List of Movie objects to select from
   * @param n Number of random movies to select (default is 5)
   * 
   * @return List of N randomly selected Movie objects
   * @throws IllegalArgumentException if n is less than or equal to 0 or greater than the size of the movies list
   */
  def selectRandomMovies(movies: List[Movie], n: Int = 5): List[Movie] =
    require(n > 0 && n <= movies.size, "Cannot select less than or equal to 0 or more movies than available in database")

    scala.util.Random.shuffle(movies).take(n)
      .ensuring(result =>
        result.size == n &&
        result.distinct.size == n &&
        result.forall(movies.contains)
      )