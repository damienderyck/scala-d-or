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
    val candidateSet = verifyVotes(votes)
    val candidateList = candidateSet.toList
    val baseScores = candidateList.map(_ -> 0.0).toMap

    val pairScores = candidateList.combinations(2).foldLeft(baseScores) { (scores, pair) =>
      pair match
        case List(a, b) =>
          val (aWins, bWins) = votes.foldLeft((0, 0)) { case ((aw, bw), vote) =>
            val rankA = vote.ranking(a)
            val rankB = vote.ranking(b)
            
            if rankA < rankB then (aw + 1, bw)
            else if rankB < rankA then (aw, bw + 1)
            else (aw, bw)
          }

          if aWins > bWins then scores.updated(a, scores(a) + 1)
          else if bWins > aWins then scores.updated(b, scores(b) + 1)
          else scores.updated(a, scores(a) + 0.5).updated(b, scores(b) + 0.5)
        case _ => scores
    }

    val (winner, winnerScore) = pairScores.maxBy(_._2)
    winner.ensuring { w =>
      candidateSet.contains(w) &&
      pairScores.values.forall(_ <= winnerScore)
    }

  private def kemenyWinner(votes: List[Vote]): Movie =
    val candidateSet = verifyVotes(votes)
    val candidates = candidateSet.toList

    val pairPreferences = candidates.flatMap { a =>
      candidates.filter(_ != a).map { b =>
        val preferredCount = votes.count(vote => vote.ranking(a) < vote.ranking(b))
        ((a, b), preferredCount)
      }
    }.toMap

    def orderingScore(order: List[Movie]): Int =
      val pairs = for
        i <- order.indices
        j <- (i + 1) until order.length
      yield pairPreferences((order(i), order(j)))
      pairs.sum

    val (bestOrder, bestScore) = candidates.permutations.foldLeft((candidates, Int.MinValue)) {
      case ((currentBestOrder, currentBestScore), order) =>
        val score = orderingScore(order)
        if score > currentBestScore then (order, score)
        else (currentBestOrder, currentBestScore)
    }

    bestOrder.head.ensuring { winner =>
      candidateSet.contains(winner)
    }
