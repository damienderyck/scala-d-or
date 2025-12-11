package apps.ul2025app42

/**
 * Aggregates multiple ranked votes into a single winner.
 *
 * The object exposes `aggregate` which receives a `VoteMethod` 
 * and a `List[Vote]`. All algorithms expect the same validated input: 
  each `Vote` must rank exactly the same candidate set with unique 
  positions (see `verifyVotes`).
 */
object RankAggregator:

  /**
   * Aggregate the given `votes` using the provided `method` and return
   * the selected winning `Movie`.
   *
   * This function is simply a dispatcher. Algorithm-specific behaviour
   * is implemented in the private helper methods.
   * 
   * @param method aggregation method to use
   * @param votes list of ranked votes to aggregate
   * 
   * @return the winning Movie according to the aggregation method
   */
  def aggregate(method: VoteMethod, votes: List[Vote]): Movie = 
    method match
      case VoteMethod.Borda   => bordaWinner(votes)
      case VoteMethod.Copeland => copelandWinner(votes)
      case VoteMethod.Kemeny  => kemenyWinner(votes)

  /**
   * Validate a list of votes and return the set of candidates.
   *
   * Preconditions enforced:
   * - `votes` is non-empty
   * - every `Vote` ranks the exact same candidate set
   * - each `Vote.ranking` contains exactly N distinct positions in
   *   `1..N` where `N` is the number of candidates
   *
   * The returned `Set[Movie]` is used by the ranking algorithms.
   * 
   * @param votes list of votes to validate
   * 
   * @return the set of candidates ranked in the votes
   */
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

  /**
   * Borda count implementation.
   *
   * Each vote contributes points to candidates proportional to their
   * position: top choice receives `N` points, next `N-1`, ... bottom 1.
   * 
   * Borda rewards broad & average support across all rankings.
   * 
   * @param votes list of votes to aggregate
   * 
   * @return the winning Movie according to Borda count
   */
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

  /**
   * Copeland method implementation.
   *
   * For every unordered pair of candidates (a, b) we count how many
   * voters prefer a over b and vice versa. The candidate wins a pairwise
   * duel scores +1 for a win, +0.5 for a tie.
   * 
   * Copeland rewards options that win the most head-to-head matchups.
   * 
   * @param votes list of votes to aggregate
   * 
   * @return the winning Movie according to Copeland method
   */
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

  /**
   * Kemeny ranking implementation (brute-force).
   *
   * The algorithm computes pairwise preference counts then evaluates
   * every permutation of candidates. Each permutation is scored by summing
   * the number of voters whose *pairwise* preferences agree with that
   * ordering. The ordering with the largest score is chosen
   * and its top element is returned as the winner.
   * 
   * Kemeny rewards the option that best fits the global consensus and 
   * minimizes total disagreement with all voters rankings.
   *
   * Ps: As this is the exact implementation of the Kemeny-Young Method 
   * the algo has O(N! * N^2) complexity and is only suitable 
   * for small candidate sets.
   * 
   * @param votes list of votes to aggregate
   * 
   * @return the winning Movie according to Kemeny method
   */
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
