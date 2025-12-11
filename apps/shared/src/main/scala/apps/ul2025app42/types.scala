package apps.ul2025app42
import cs214.webapp.UserId

/**
 * A movie case class used as the candidate in voting.
 *
 * @param id IMDb.com unique identifier
 * @param title movie title
 * @param director director name
 * @param year publication/release year
 * @param actors cast list (may be empty)
 * @param synopsis short description used by the UI
 * @param posterUrl poster image URL
 * @param videoUrl video URL (e.g., YouTube)
 */
case class Movie(id: String, title: String, director: String, year: Int, actors: Seq[String], synopsis: String, posterUrl: String, videoUrl: String) {
    require(id.nonEmpty, "Movie ID cannot be empty")
    require(title.nonEmpty, "Movie title cannot be empty")
    require(director.nonEmpty, "Movie director cannot be empty")
    require(synopsis.nonEmpty, "Movie synopsis cannot be empty")
    require(posterUrl.nonEmpty, "Movie poster URL cannot be empty")
    require(videoUrl.nonEmpty, "Movie poster URL cannot be empty")
}

/**
 * A ranked vote submitted by a user (also known as tier list).
 *
 * `ranking` is a complete mapping from every candidate `Movie` in the election
 * to a unique integer position (1 = top choice). The `ranking` needs to
 * be complete (every candidate listed) and contain no duplicate positions
 * otherwise `RankAggregator`'s methods preconditions will fail.
 *
 * `comments` is an optional map of text notes per movie and is not used
 * by the aggregation algorithms. If is not None, will be displayed on the UI.
 *
 * @param userId Id associated with the voting player
 * @param ranking map from Movie -> Int (position)
 * @param comments optional comments attached to movies
 */
case class Vote(userId: UserId, ranking: Map[Movie, Int], comments: Option[Map[Movie, String]]) {
    require(ranking.nonEmpty, "Vote ranking cannot be empty")
    require(ranking.values.toSet.size == ranking.size, "Vote rankings must have unique positions")
    require(ranking.values.forall(_ >= 1), "Vote positions must be positive")
    require(ranking.values.toSet == (1 to ranking.size).toSet, "Vote positions must be consecutive from 1 to N")
    require(comments.forall(_.keySet.subsetOf(ranking.keySet)), "Comments must only be for ranked movies")
}

/**
 * Supported aggregation methods. If there is any additions here
 * they should also be implemented in `RankAggregator.aggregate`.
 */
enum VoteMethod {
    case Borda
    case Copeland
    case Kemeny
}

/**
 * Game phase state machine:
 * Lobby → RoundActive → RoundResults → (repeat) → FinalRound → FinalResults
 */
enum GamePhase {
    case Lobby
    case RoundActive
    case RoundResults
    case FinalRound
    case FinalResults
}

/**
 * User actions that trigger state transitions.
 */
enum Event {
    case ConfigureGame(numRounds: Int, voteMethod: VoteMethod)
    case StartGame
    case SubmitRanking(ranking: Map[Movie, Int], comments: Option[Map[Movie, String]])
}

/**
 * Complete game state maintained by the server.
 */
case class State(
    currentPhase: GamePhase,
    players: Seq[UserId],
    creator: UserId,
    numRounds: Option[Int],
    voteMethod: Option[VoteMethod],
    currentRoundNumber: Int,
    currentMovies: Seq[Movie],
    roundWinners: Seq[Movie],
    votes: Map[UserId, Vote],
    hasVoted: Map[UserId, Boolean],
    roundHistory: Seq[RoundSummary] = Seq.empty
) {
    require(players.nonEmpty, "Players list cannot be empty")
    require(players.contains(creator), "Creator must be in players list")
    require(currentRoundNumber >= 0 && currentRoundNumber <= numRounds.getOrElse(3) + 1, "Round number cannot be negative or exceed numRounds + 1 (final round)")
    require(hasVoted.keySet == players.toSet, "hasVoted must contain exactly all players")
    require(votes.keySet.subsetOf(players.toSet), "All votes must be from players")
    require(numRounds.forall(n => n >= 1 && n <= 3), "numRounds must be between 1 and 3 if defined")
    require(roundWinners.size <= numRounds.getOrElse(3) + 1, "Cannot have more winners than rounds + 1 (final round)")
    require(roundHistory.size == roundWinners.size, "Round history size must match winners size")

    def isConfigured: Boolean = (numRounds.isDefined && voteMethod.isDefined)
      .ensuring(result => !result || (numRounds.isDefined && voteMethod.isDefined))

    def allPlayersVoted: Boolean = hasVoted.values.forall(identity)
      .ensuring(result => result == players.forall(p => hasVoted.getOrElse(p, false)))

    def isCreator(userId: UserId): Boolean = (userId == creator)
      .ensuring(result => result == (userId == creator))

    def votedCount: Int = hasVoted.count(_._2)
      .ensuring(count => count >= 0 && count <= players.size)
}

/**
 * Companion object for State providing helper methods.
 */
object State {
    def initial(creator: UserId, allPlayers: Seq[UserId]): State =
        require(allPlayers.nonEmpty, "Must have at least one player")
        require(allPlayers.contains(creator), "Creator must be in the player list")

        State(
            currentPhase = GamePhase.Lobby,
            players = allPlayers,
            creator = creator,
            numRounds = None,
            voteMethod = None,
            currentRoundNumber = 0,
            currentMovies = Seq.empty,
            roundWinners = Seq.empty,
            votes = Map.empty,
            hasVoted = allPlayers.map(_ -> false).toMap
        ).ensuring(state =>
            state.currentPhase == GamePhase.Lobby &&
            state.players == allPlayers &&
            state.creator == creator &&
            state.currentRoundNumber == 0 &&
            !state.isConfigured &&
            state.hasVoted.size == allPlayers.size
        )
}

/**
 * Client view projections.
 */
sealed trait View

/**
 * View shown during the lobby phase.
 *
 * @param isCreator whether the viewing user is the game creator
 * @param configuration optional game configuration if set
 * @param waitingForCreator whether waiting for the creator to start/configure
 * @param players list of current players in the lobby
 */
case class LobbyView(
    isCreator: Boolean,
    configuration: Option[GameConfiguration],
    waitingForCreator: Boolean,
    players: Seq[UserId]
) extends View {
    require(players.nonEmpty, "Players list cannot be empty")
    require(!configuration.isDefined || !waitingForCreator, "Cannot be waiting if configured")
}

/**
 * Game configuration set by the creator before starting.
 *
 * @param numRounds number of rounds (1 to 3)
 * @param voteMethod aggregation method to use
 */
case class GameConfiguration(
    numRounds: Int,
    voteMethod: VoteMethod
) {
    require(numRounds >= 1 && numRounds <= 3, s"Number of rounds must be between 1 and 3, got $numRounds")
}

/**
 * View shown during an active ranking round.
 *
 * @param movies list of movies to rank
 * @param roundNumber current round number (1-based)
 * @param isFinalRound whether this is the final round
 * @param hasSubmitted whether the viewing user has submitted their ranking
 * @param playersReady map of players to their ready status
 */
case class RankingView(
    movies: Seq[Movie],
    roundNumber: Int,
    isFinalRound: Boolean,
    hasSubmitted: Boolean,
    playersReady: Map[UserId, Boolean]
) extends View {
    require(movies.nonEmpty, "Movies list cannot be empty")
    require(roundNumber >= 1, s"Round number must be positive, got $roundNumber")
    require(playersReady.nonEmpty, "Must have at least one player")
}

/**
 * View shown after a round concludes, displaying results.
 *
 * @param roundNumber current round number (1-based)
 * @param winner winning movie of the round
 * @param allVotes map of all votes submitted in the round
 * @param voteMethod aggregation method used
 * @param totalRounds total number of rounds in the game
 */
case class RoundResultsView(
    roundNumber: Int,
    winner: Movie,
    allVotes: Map[UserId, Vote],
    voteMethod: VoteMethod,
    totalRounds: Int
) extends View {
    require(roundNumber >= 1, s"Round number must be positive, got $roundNumber")
    require(allVotes.nonEmpty, "Must have at least one vote")
    require(totalRounds >= 1 && totalRounds <= 3, s"Total rounds must be between 1 and 3, got $totalRounds")
    require(roundNumber <= totalRounds, s"Current round ($roundNumber) cannot exceed total rounds ($totalRounds)")
}

/**
 * View shown after the final round concludes, displaying overall results.
 *
 * @param ultimateWinner overall winning movie of the game
 * @param roundHistory sequence of round summaries
 * @param finalRoundVotes map of all votes submitted in the final round
 * @param voteMethod aggregation method used
 */
case class FinalResultsView(
    ultimateWinner: Movie,
    roundHistory: Seq[RoundSummary],
    finalRoundVotes: Map[UserId, Vote],
    voteMethod: VoteMethod
) extends View {
    require(roundHistory.nonEmpty, "Round history cannot be empty")
    require(finalRoundVotes.nonEmpty, "Final round votes cannot be empty")
}

/**
 * Summary of a completed round for historical record.
 *
 * @param roundNumber round number (1-based)
 * @param movies list of movies in the round
 * @param winner winning movie of the round
 */
case class RoundSummary(
    roundNumber: Int,
    movies: Seq[Movie],
    winner: Movie
) {
    require(roundNumber >= 1, s"Round number must be positive, got $roundNumber")
    require(movies.nonEmpty, "Movies list cannot be empty")
    require(movies.contains(winner), "Winner must be one of the round's movies")
}