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

  /**
   * Handles state transitions based on user events.
   * Returns sequence of actions (Render, Pause) to execute.
   */
  override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] =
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
        RankingView(
          movies = state.currentMovies,
          roundNumber = state.currentRoundNumber,
          isFinalRound = false,
          hasSubmitted = state.hasVoted.getOrElse(userId, false),
          playersReady = state.hasVoted
        )

      case GamePhase.FinalRound =>
        RankingView(
          movies = state.currentMovies,
          roundNumber = state.currentRoundNumber,
          isFinalRound = true,
          hasSubmitted = state.hasVoted.getOrElse(userId, false),
          playersReady = state.hasVoted
        )

      case GamePhase.RoundResults =>
        RoundResultsView(
          roundNumber = state.currentRoundNumber,
          winner = state.roundWinners.last,
          allVotes = state.votes,
          voteMethod = state.voteMethod.get,
          totalRounds = state.numRounds.get
        )

      case GamePhase.FinalResults =>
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
      val movies = Logic.selectRandomMovies(movieLibrary, MOVIES_PER_ROUND, Set.empty)
      val newState = state.copy(
        currentPhase = GamePhase.RoundActive,
        currentRoundNumber = 1,
        currentMovies = movies,
        votes = Map.empty,
        hasVoted = state.players.map(_ -> false).toMap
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

          // Check if all players have voted
          if tempState.allPlayersVoted then
            handleRoundComplete(tempState)
          else
            Success(Seq(Action.Render(tempState)))

  /**
   * Handle round completion - compute winner and transition to results or next phase.
   */
  private def handleRoundComplete(state: State): Try[Seq[Action[State]]] =
    // Aggregate votes to determine winner
    val winner = RankAggregator.aggregate(
      state.voteMethod.get,
      state.votes.values.toList
    )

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
    val totalRounds = state.numRounds.get

    // Single round game - go directly to final results
    if totalRounds == 1 then
      state.copy(currentPhase = GamePhase.FinalResults)

    // More regular rounds to play
    else if state.currentRoundNumber < totalRounds then
      val previousMovies = state.roundHistory.flatMap(_.movies).toSet
      val movies = Logic.selectRandomMovies(movieLibrary, MOVIES_PER_ROUND, previousMovies)
      state.copy(
        currentPhase = GamePhase.RoundActive,
        currentRoundNumber = state.currentRoundNumber + 1,
        currentMovies = movies,
        votes = Map.empty,
        hasVoted = state.players.map(_ -> false).toMap
      )

    // All regular rounds complete - start final round with winners
    else
      state.copy(
        currentPhase = GamePhase.FinalRound,
        currentRoundNumber = state.currentRoundNumber + 1,
        currentMovies = state.roundWinners,
        votes = Map.empty,
        hasVoted = state.players.map(_ -> false).toMap
      )

  /**
   * Validates ranking has correct structure (all movies, positions 1-5).
   */
  private def validateRanking(
    ranking: Map[Movie, Int],
    expectedMovies: Seq[Movie]
  ): Try[Unit] =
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
      val jsonString = scala.io.Source.fromInputStream(resourceStream).mkString
      Wire.deserializeMovies(jsonString)
    catch
      case e: Exception =>
        println(s"[ERROR] Failed to parse database file: ${e.getMessage}")
        List.empty

  /**
   * Pure function that returns N random movies from the list, excluding specified movies.
   * 
   * @param movies List of Movie objects to select from
   * @param n Number of random movies to select (default is 5)
   * @param exclude Set of movies to exclude from selection
   * 
   * @return List of N randomly selected Movie objects
   * @throws IllegalArgumentException if n is less than or equal to 0 or greater than the size of the available movies
   */
  def selectRandomMovies(movies: List[Movie], n: Int = 5, exclude: Set[Movie] = Set.empty): List[Movie] =
    val availableMovies = movies.filterNot(exclude.contains)
    require(n > 0 && n <= availableMovies.size, s"Cannot select $n movies from ${availableMovies.size} available movies (total: ${movies.size}, excluded: ${exclude.size})")
    scala.util.Random.shuffle(availableMovies).take(n)