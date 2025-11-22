package apps.ul2025app42

object RankAggregator:
  def aggregate(method: VoteMethod, votes: List[Vote]): Movie = 
    method match
      case VoteMethod.Borda   => bordaWinner(votes)
      case VoteMethod.Copeland => copelandWinner(votes)
      case VoteMethod.Kemeny  => kemenyWinner(votes)

  private def verifyVotes(votes: List[Vote]): Set[Movie] =
    require(votes.nonEmpty)

    val candidateSet = votes.head.ranking.keySet

    require(candidateSet.nonEmpty)
    require(votes.forall(_.ranking.keySet == candidateSet))

    val expectedPositions = (1 to candidateSet.size).toSet

    votes.foreach { vote =>
      val ranks = vote.ranking.values
      require(
        ranks.size == candidateSet.size &&
        ranks.toSet.size == ranks.size &&
        ranks.forall(expectedPositions.contains)
      )
    }

    candidateSet

  private def bordaWinner(votes: List[Vote]): Movie =
    val candidateSet = verifyVotes(votes)
    val scores = scala.collection.mutable.Map.from(candidateSet.map(_ -> 0))
    val maxPointsPerVote = candidateSet.size
    
    votes.foreach { vote =>
      val orderedMovies = vote.ranking.toSeq.sortBy(_._2) 

      orderedMovies.zipWithIndex.foreach { case ((movie, _), idx) =>
        val points = maxPointsPerVote - idx
        scores.update(movie, scores(movie) + points)
      }
    }

    val (winner, winnerScore) = scores.maxBy(_._2)
    (winner)
      .ensuring { winner =>
        candidateSet.contains(winner) &&
        scores.values.forall(score => { score <= scores(winner) }) &&
        scores(winner) == winnerScore
      }

  private def copelandWinner(votes: List[Vote]): Movie =
    ???   

  private def kemenyWinner(votes: List[Vote]): Movie =
    ??? 
