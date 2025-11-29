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
 */
case class Movie(id: String, title: String, director: String, year: Int, actors: Seq[String], synopsis: String, posterUrl: String)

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
case class Vote(userId: UserId, ranking: Map[Movie, Int], comments: Option[Map[Movie, String]])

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
    def isConfigured: Boolean = numRounds.isDefined && voteMethod.isDefined
    def allPlayersVoted: Boolean = hasVoted.values.forall(identity)
    def isCreator(userId: UserId): Boolean = userId == creator
    def votedCount: Int = hasVoted.count(_._2)
}

object State {
    def initial(creator: UserId, allPlayers: Seq[UserId]): State =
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
        )
}

/**
 * Client view projections.
 */
sealed trait View

case class LobbyView(
    isCreator: Boolean,
    configuration: Option[GameConfiguration],
    waitingForCreator: Boolean,
    players: Seq[UserId]
) extends View

case class GameConfiguration(
    numRounds: Int,
    voteMethod: VoteMethod
)

case class RankingView(
    movies: Seq[Movie],
    roundNumber: Int,
    isFinalRound: Boolean,
    hasSubmitted: Boolean,
    playersReady: Map[UserId, Boolean]
) extends View

case class RoundResultsView(
    roundNumber: Int,
    winner: Movie,
    allVotes: Map[UserId, Vote],
    voteMethod: VoteMethod,
    totalRounds: Int
) extends View

case class FinalResultsView(
    ultimateWinner: Movie,
    roundHistory: Seq[RoundSummary],
    finalRoundVotes: Map[UserId, Vote],
    voteMethod: VoteMethod
) extends View

case class RoundSummary(
    roundNumber: Int,
    movies: Seq[Movie],
    winner: Movie
)