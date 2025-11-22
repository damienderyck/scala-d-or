package apps.ul2025app42
import cs214.webapp.UserId

case class Movie(id: String, title: String, director: String, year: Int, actors: Seq[String], synopsis: String, posterUrl: String)

case class Vote(userId: UserId, ranking: Map[Movie, Int], comments: Map[Movie, String]) // type?

enum VoteMethod { 
    case Borda
    case Copeland
    case Kemeny }