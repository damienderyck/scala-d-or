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
 * Supported aggregation methods. AIf there is any additions here 
 * they should also be implemented in `RankAggregator.aggregate`.
 */
enum VoteMethod {
    case Borda
    case Copeland
    case Kemeny
}