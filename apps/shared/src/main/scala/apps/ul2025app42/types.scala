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

// game pahses 
/**
 * Represents the different phases of the movie voting game.
 * State machine: 
 * Lobby → RoundActive → RoundResults → (repeat) → FinalRound → FinalResults
 *
 * (if one round then direct to final results after first round)
 */
enum GamePhase {
    /**
     * Game creator configures game while others wait
     */
    case Lobby

    /**
     * all player vote phase for a regular round.
     */
    case RoundActive

    /**
     * Display winners
     * After a pause transitions to:
     * - Next RoundActive (if any regular rounds left)
     * - FinalRound (if all regular rounds complete and numRounds > 1)
     * - FinalResults (if numRounds == 1)
     */
    case RoundResults

    /**
     * Special final voting phase where players rank only the winners
     * iff numRounds > 1.
     * after vote => ultimate winner
     */
    case FinalRound

    /**
     * show ultimate winner and end game
     */
    case FinalResults
}

// EVENTS (User Actions)
/**
 * Events represent user actions that trigger state transitions.
 * The server validates each event based on the current game phase
 * and the user sending it.
 */
enum Event {
    /**
     * Sent by the game creator to configure game settings.
     *
     * Valid only in Lobby phase.
     * Only the creator can use this event.
     *
     * @param numRounds Number of voting rounds [1 ; 3]
     * @param voteMethod Aggregation method to use throughout the game
     */
    case ConfigureGame(numRounds: Int, voteMethod: VoteMethod)

    /**
     * Sent by the game creator to start the game.
     *
     * Valid only in Lobby phase, after ConfigureGame has been called.
     * Triggers movie selection and transition to first RoundActive.
     */
    case StartGame

    /**
     * Sent by any player to submit their ranking for the current round.
     *
     * Valid in RoundActive and FinalRound phases.
     * Each player can submit only once per round.
     *
     * @param ranking Map from Movie to ranking position (1 = best)
     *                Must include all movies in current round with unique positions
     * @param comments Optional map of per-movie text comments to justify rankings
     */
    case SubmitRanking(ranking: Map[Movie, Int], comments: Option[Map[Movie, String]])
}


// Complete Game State
/**
 * game state maintained by the server.
 */
case class State(
    /** Current phase of the game */
    currentPhase: GamePhase,

    /** All players in the session (order preserved from init) */
    players: Seq[UserId],

    /** The game creator, who can configure and start game */
    creator: UserId,

    /** Number of rounds configured by creator (null before config, then [1;3]) */
    numRounds: Option[Int],

    /** Voting method configured by creator. None until configured. */
    voteMethod: Option[VoteMethod],

    // Round Management
    /** Current round number (0 Lobby, 1-3 during regular rounds, increases for final round) */
    currentRoundNumber: Int,

    /** Movies for the current voting round : 5 movies in regular rounds, 2-3 in final round empty if Lobby. */
    currentMovies: Seq[Movie],

    /** Winners from each completed regular round*/
    roundWinners: Seq[Movie],

    //Voting state
    /** Current round's votes */
    votes: Map[UserId, Vote],

    /** Tracks which players have submitted their ranking this round */
    hasVoted: Map[UserId, Boolean]
) {
    //Helper

    /**
     * Check if the game has been configured (both settings provided).
     */
    def isConfigured: Boolean = numRounds.isDefined && voteMethod.isDefined

    /**
     * Check if all players have submitted their votes for the current round.
     */
    def allPlayersVoted: Boolean = hasVoted.values.forall(identity)

    /**
     * Check if a specific user is the game creator.
     */
    def isCreator(userId: UserId): Boolean = userId == creator

    /**
     * Get the number of players who have voted in the current round.
     */
    def votedCount: Int = hasVoted.count(_._2)
}

object State {
    /**
     * Creates the initial game state when a session starts.
     *
     * @param creator The first player (game creator)
     * @param allPlayers All players in the session
     * @return Initial state in Lobby phase with no configuration
     */
    def initial(creator: UserId, allPlayers: Seq[UserId]): State = {
        // Initialize ready status for all players as false
        val initialHasVoted = allPlayers.map(_ -> false).toMap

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
            hasVoted = initialHasVoted
        )
    }
}

// views for clients

/**
 * what the client sees to render ui 
 */
sealed trait View

/**
 * View for the Lobby phase where the game is being configured.
 *
 * config views only for creator 
 */
case class LobbyView(
    /** True if the viewing player is the game creator */
    isCreator: Boolean,

    /** Current game configuration (None before setup)  */
    configuration: Option[GameConfiguration],

    /** True if this player should see "waiting for creator" message */
    waitingForCreator: Boolean,

    /** List of all players in the lobby */
    players: Seq[UserId]
) extends View

/**
 * Game configuration settings chosen by the creator.
 */
case class GameConfiguration(
    numRounds: Int,
    voteMethod: VoteMethod
)

/**
 * View for active voting phases (RoundActive / FinalRound).
 *
 * Players see movies to rank, round info & sub status
 */
case class RankingView(
    /** Movies to rank  */
    movies: Seq[Movie],

    /** Current round  */
    roundNumber: Int,

    /** True if this is the final round (diff ui) */
    isFinalRound: Boolean,

    /** True if the viewing player has already submitted their ranking */
    hasSubmitted: Boolean,

    /** Map showing which players have submitted (for waiting screen) */
    playersReady: Map[UserId, Boolean]
) extends View

/**
 * View for displaying results after a regular round completes.
 */
case class RoundResultsView(
    /** The round number that just completed */
    roundNumber: Int,

    /** The winning movie from this round */
    winner: Movie,

    /** All players' votes including rankings and comments */
    allVotes: Map[UserId, Vote],

    /** The voting method used to determine the winner */
    voteMethod: VoteMethod,

    /** Total number of rounds in the game */
    totalRounds: Int
) extends View

/**
 * View for the final results after all rounds complete.
 *
 * Shows the ultimate winner, complete game history, and final round details.
 */
case class FinalResultsView(
    /** The ultimate winning movie*/
    ultimateWinner: Movie,

    /** Summary of each completed regular round */
    roundHistory: Seq[RoundSummary],

    /** Votes from the final round*/
    finalRoundVotes: Map[UserId, Vote],

    /** The voting method used throughout the game */
    voteMethod: VoteMethod
) extends View

/**
 * Summary of a single round's results for display in game history.
 */
case class RoundSummary(
    /** Round number */
    roundNumber: Int,

    /** Movies that were voted on in this round */
    movies: Seq[Movie],

    /** The winning movie from this round */
    winner: Movie
)