package apps.ul2025app42

import cs214.webapp.UserId
import munit.FunSuite

class Tests extends FunSuite:

	private val movieA = Movie("a", "A bout de souffle", "Godard", 2020, Seq.empty, "Synopsis A", "http://poster.a")
	private val movieB = Movie("b", "B bout de souffle", "Godard", 2020, Seq.empty, "Synopsis B", "http://poster.b")
	private val movieC = Movie("c", "C bout de souffle", "Godard", 2020, Seq.empty, "Synopsis C", "http://poster.c")
	private val movieD = Movie("d", "D bout de souffle", "Godard", 2020, Seq.empty, "Synopsis D", "http://poster.d")

	private def vote(id: String, ranking: (Movie, Int)*): Vote =
		Vote(id, ranking.toMap, None)

	test("bordaWinner returns highest-scoring movie for one vote") {
		val votes = List(
			vote(
				"u1",
				movieA -> 1,
				movieB -> 2,
				movieC -> 3
			)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Borda, votes), movieA)
	}

	test("copelandWinner returns highest-scoring movie for one vote") {
		val votes = List(
			vote(
				"u1",
				movieA -> 1,
				movieB -> 2,
				movieC -> 3
			)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Copeland, votes), movieA)
	}

	test("kemenyWinner returns highest-scoring movie for one vote") {
		val votes = List(
			vote(
				"u1",
				movieA -> 1,
				movieB -> 2,
				movieC -> 3
			)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Kemeny, votes), movieA)
	}

	test("bordaWinner correctly aggregates multiple votes with different rankings") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u3", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u4", movieA -> 2, movieB -> 3, movieC -> 1),
			vote("u5", movieA -> 3, movieB -> 2, movieC -> 1),
			vote("u6", movieA -> 3, movieB -> 2, movieC -> 1)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Borda, votes), movieA)
	}

	test("copelandWinner correctly aggregates multiple votes with different rankings") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u3", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u4", movieA -> 2, movieB -> 3, movieC -> 1),
			vote("u5", movieA -> 3, movieB -> 2, movieC -> 1),
			vote("u6", movieA -> 3, movieB -> 2, movieC -> 1)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Copeland, votes), movieA)
	}

	test("kemenyWinner correctly aggregates multiple votes with different rankings") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u3", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u4", movieA -> 2, movieB -> 3, movieC -> 1),
			vote("u5", movieA -> 3, movieB -> 2, movieC -> 1),
			vote("u6", movieA -> 3, movieB -> 2, movieC -> 1)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Kemeny, votes), movieA)
	}

	test("bordaWinner correctly aggregates multiple votes with 1 as top rank") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieB -> 3, movieC -> 2)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Borda, votes), movieA)
	}

	test("copelandWinner correctly aggregates multiple votes with 1 as top rank") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieB -> 3, movieC -> 2)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Copeland, votes), movieA)
	}

	test("kemenyWinner correctly aggregates multiple votes with 1 as top rank") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieB -> 3, movieC -> 2)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Kemeny, votes), movieA)
	}

	test("bordaWinner can return either movie when there is a tie") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieB -> 1, movieA -> 2, movieC -> 3)
		)

		val winner = RankAggregator.aggregate(VoteMethod.Borda, votes)
		assert(Set(movieA, movieB).contains(winner))
	}

	test("copelandWinner can return either movie when there is a tie") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieB -> 1, movieA -> 2, movieC -> 3)
		)

		val winner = RankAggregator.aggregate(VoteMethod.Copeland, votes)
		assert(Set(movieA, movieB).contains(winner))
	}

	test("kemenyWinner can return either movie when there is a tie") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieB -> 1, movieA -> 2, movieC -> 3)
		)

		val winner = RankAggregator.aggregate(VoteMethod.Kemeny, votes)
		assert(Set(movieA, movieB).contains(winner))
	}

	test("copelandWinner handles condorcet cycle and breaks ties") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3), 
			vote("u2", movieB -> 1, movieC -> 2, movieA -> 3),
			vote("u3", movieC -> 1, movieA -> 2, movieB -> 3) 
		)

		val winner = RankAggregator.aggregate(VoteMethod.Copeland, votes)
		assert(Set(movieA, movieB, movieC).contains(winner))
	}

	test("kemenyWinner handles condorcet cycle and breaks ties") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieB -> 1, movieC -> 2, movieA -> 3),
			vote("u3", movieC -> 1, movieA -> 2, movieB -> 3)
		)

		val winner = RankAggregator.aggregate(VoteMethod.Kemeny, votes)
		assert(Set(movieA, movieB, movieC).contains(winner))
	}

	test("bordaWinner throws on empty vote list") {
		intercept[IllegalArgumentException] {
			RankAggregator.aggregate(VoteMethod.Borda, List.empty)
		}
	}

	test("copelandWinner throws on empty vote list") {
		intercept[IllegalArgumentException] {
			RankAggregator.aggregate(VoteMethod.Copeland, List.empty)
		}
	}

	test("kemenyWinner throws on empty vote list") {
		intercept[IllegalArgumentException] {
			RankAggregator.aggregate(VoteMethod.Kemeny, List.empty)
		}
	}

	test("bordaWinner throws on different candidate sets between votes") {
		val votes = List(
			vote("u1", movieA -> 2, movieB -> 1),
			vote("u2", movieA -> 2, movieC -> 1)
		)

		intercept[IllegalArgumentException] {
			RankAggregator.aggregate(VoteMethod.Borda, votes)
		}
	}

	test("copelandWinner throws on different candidate sets between votes") {
		val votes = List(
			vote("u1", movieA -> 2, movieB -> 1),
			vote("u2", movieA -> 2, movieC -> 1)
		)

		intercept[IllegalArgumentException] {
			RankAggregator.aggregate(VoteMethod.Copeland, votes)
		}
	}

	test("kemenyWinner throws on different candidate sets between votes") {
		val votes = List(
			vote("u1", movieA -> 2, movieB -> 1),
			vote("u2", movieA -> 2, movieC -> 1)
		)

		intercept[IllegalArgumentException] {
			RankAggregator.aggregate(VoteMethod.Kemeny, votes)
		}
	}

	test("Vote: constructor throws on empty ranking") {
		intercept[IllegalArgumentException] {
			Vote("u1", Map.empty, None)
		}
	}

	test("Vote: constructor throws when assigning duplicate ranks") {
		intercept[IllegalArgumentException] {
			vote(
				"u1",
				movieA -> 1,
				movieB -> 2,
				movieC -> 2
			)
		}
	}

	test("Vote: constructor throws when positions are not consecutive") {
		intercept[IllegalArgumentException] {
			vote(
				"u1",
				movieA -> 1,
				movieB -> 3,
				movieC -> 5
			)
		}
	}

	test("copelandWinner favors candidate winning the most pairwise duels") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieC -> 2, movieB -> 3),
			vote("u3", movieB -> 1, movieC -> 2, movieA -> 3),
			vote("u4", movieC -> 1, movieB -> 2, movieA -> 3)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Copeland, votes), movieA)
	}

	test("kemenyWinner favors ordering maximizes satisfied pairwise duels") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3),
			vote("u2", movieA -> 1, movieC -> 2, movieB -> 3),
			vote("u3", movieB -> 1, movieC -> 2, movieA -> 3),
			vote("u4", movieC -> 1, movieB -> 2, movieA -> 3)
		)

		assertEquals(RankAggregator.aggregate(VoteMethod.Kemeny, votes), movieA)
	}

	test("kemenyWinner and bordaWinner may yield different rankings") {
		val votes = List(
			vote("u1", movieA -> 1, movieB -> 2, movieC -> 3, movieD -> 4),
			vote("u2", movieA -> 1, movieB -> 2, movieC -> 3, movieD -> 4),
			vote("u3", movieB -> 1, movieC -> 2, movieD -> 3, movieA -> 4)
		)
		assertEquals(RankAggregator.aggregate(VoteMethod.Borda, votes), movieB)
		assertEquals(RankAggregator.aggregate(VoteMethod.Kemeny, votes), movieA)
	}

