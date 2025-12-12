package apps.ul2025app42

import cs214.webapp.UserId
import munit.FunSuite

class TypesTests extends FunSuite:

	private val userId1 = mkUserId("user1")
	private val userId2 = mkUserId("user2")
	private val userId3 = mkUserId("user3")

	private val movieA = Movie("a", "Movie A", "Director A", 2020, Seq("Actor A"), "Synopsis A", "http://poster.a", "http://video.a")
	private val movieB = Movie("b", "Movie B", "Director B", 2021, Seq("Actor B"), "Synopsis B", "http://poster.b", "http://video.b")
	private val movieC = Movie("c", "Movie C", "Director C", 2022, Seq("Actor C"), "Synopsis C", "http://poster.c", "http://video.c")
	private val movieD = Movie("d", "Movie D", "Director D", 2023, Seq("Actor D"), "Synopsis D", "http://poster.d", "http://video.d")
	private val movieE = Movie("e", "Movie E", "Director E", 2024, Seq("Actor E"), "Synopsis E", "http://poster.e", "http://video.e")

	// ============================================================
	// Movie Case Class Tests
	// ============================================================

	test("Movie: constructor creates valid movie with all fields") {
		val movie = Movie(
			id = "test-id",
			title = "Test Movie",
			director = "Test Director",
			year = 2024,
			actors = Seq("Actor 1", "Actor 2"),
			synopsis = "A test synopsis",
			posterUrl = "http://poster.url",
			videoUrl = "http://video.url"
		)

		assertEquals(movie.id, "test-id")
		assertEquals(movie.title, "Test Movie")
		assertEquals(movie.director, "Test Director")
		assertEquals(movie.year, 2024)
		assertEquals(movie.actors.size, 2)
	}

	test("Movie: constructor allows empty actors list") {
		val movie = movieA.copy(actors = Seq.empty)
		assertEquals(movie.actors, Seq.empty)
	}

	test("Movie: constructor throws on empty videoUrl") {
		intercept[IllegalArgumentException] {
			movieA.copy(videoUrl = "")
		}
	}

	test("Movie: equality works correctly") {
		val movie1 = Movie("id1", "Title", "Director", 2020, Seq.empty, "Synopsis", "poster", "video")
		val movie2 = Movie("id1", "Title", "Director", 2020, Seq.empty, "Synopsis", "poster", "video")
		val movie3 = Movie("id2", "Title", "Director", 2020, Seq.empty, "Synopsis", "poster", "video")

		assertEquals(movie1, movie2)
		assert(movie1 != movie3)
	}

	// ============================================================
	// Vote Case Class Tests
	// ============================================================

	test("Vote: constructor creates valid vote without comments") {
		val ranking = Map(movieA -> 1, movieB -> 2, movieC -> 3)
		val vote = Vote(userId1, ranking, None)

		assertEquals(vote.userId, userId1)
		assertEquals(vote.ranking.size, 3)
		assertEquals(vote.comments, None)
	}

	test("Vote: constructor creates valid vote with comments") {
		val ranking = Map(movieA -> 1, movieB -> 2)
		val comments = Some(Map(movieA -> "Great!", movieB -> "Good"))
		val vote = Vote(userId1, ranking, comments)

		assert(vote.comments.isDefined)
		assertEquals(vote.comments.get.size, 2)
	}

	test("Vote: constructor validates consecutive positions") {
		val validRanking = Map(movieA -> 1, movieB -> 2, movieC -> 3)
		val vote = Vote(userId1, validRanking, None)
		assertEquals(vote.ranking.values.toSet, Set(1, 2, 3))
	}

	test("Vote: constructor throws on non-consecutive positions") {
		intercept[IllegalArgumentException] {
			Vote(userId1, Map(movieA -> 1, movieB -> 3, movieC -> 5), None)
		}
	}

	test("Vote: constructor throws on positions not starting at 1") {
		intercept[IllegalArgumentException] {
			Vote(userId1, Map(movieA -> 2, movieB -> 3, movieC -> 4), None)
		}
	}

	test("Vote: constructor throws on zero or negative positions") {
		intercept[IllegalArgumentException] {
			Vote(userId1, Map(movieA -> 0, movieB -> 1, movieC -> 2), None)
		}
	}

	test("Vote: constructor throws when comments reference unranked movies") {
		val ranking = Map(movieA -> 1, movieB -> 2)
		val comments = Some(Map(movieA -> "Good", movieC -> "Not ranked"))

		intercept[IllegalArgumentException] {
			Vote(userId1, ranking, comments)
		}
	}

	test("Vote: constructor allows comments for subset of ranked movies") {
		val ranking = Map(movieA -> 1, movieB -> 2, movieC -> 3)
		val comments = Some(Map(movieA -> "Only commenting on this one"))
		val vote = Vote(userId1, ranking, comments)

		assertEquals(vote.comments.get.size, 1)
	}

	// ============================================================
	// GameConfiguration Case Class Tests
	// ============================================================

	test("GameConfiguration: constructor creates valid configuration") {
		val config = GameConfiguration(2, VoteMethod.Borda)

		assertEquals(config.numRounds, 2)
		assertEquals(config.voteMethod, VoteMethod.Borda)
	}

	test("GameConfiguration: constructor validates round count range") {
		GameConfiguration(1, VoteMethod.Borda)
		GameConfiguration(2, VoteMethod.Copeland)
		GameConfiguration(3, VoteMethod.Kemeny)

		intercept[IllegalArgumentException] {
			GameConfiguration(0, VoteMethod.Borda)
		}

		intercept[IllegalArgumentException] {
			GameConfiguration(4, VoteMethod.Borda)
		}

		intercept[IllegalArgumentException] {
			GameConfiguration(-1, VoteMethod.Borda)
		}
	}

	// ============================================================
	// State Case Class Tests
	// ============================================================

	test("State: initial creates valid lobby state") {
		val state = State.initial(userId1, Seq(userId1, userId2))

		assertEquals(state.currentPhase, GamePhase.Lobby)
		assertEquals(state.players.size, 2)
		assertEquals(state.creator, userId1)
		assertEquals(state.currentRoundNumber, 0)
		assert(!state.isConfigured)
	}

	test("State: initial throws on empty player list") {
		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq.empty)
		}
	}

	test("State: initial throws when creator not in player list") {
		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId2, userId3))
		}
	}

	test("State: constructor validates players is non-empty") {
		intercept[IllegalArgumentException] {
			State(
				currentPhase = GamePhase.Lobby,
				players = Seq.empty,
				creator = userId1,
				numRounds = None,
				voteMethod = None,
				currentRoundNumber = 0,
				currentMovies = Seq.empty,
				roundWinners = Seq.empty,
				votes = Map.empty,
				hasVoted = Map.empty
			)
		}
	}

	test("State: constructor validates creator is in players list") {
		intercept[IllegalArgumentException] {
			State(
				currentPhase = GamePhase.Lobby,
				players = Seq(userId2, userId3),
				creator = userId1,
				numRounds = None,
				voteMethod = None,
				currentRoundNumber = 0,
				currentMovies = Seq.empty,
				roundWinners = Seq.empty,
				votes = Map.empty,
				hasVoted = Map(userId2 -> false, userId3 -> false)
			)
		}
	}

	test("State: constructor validates round number bounds") {
		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId1)).copy(currentRoundNumber = -1)
		}

		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId1)).copy(
				numRounds = Some(2),
				currentRoundNumber = 5
			)
		}
	}

	test("State: constructor validates hasVoted contains all players") {
		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId1, userId2))
				.copy(hasVoted = Map(userId1 -> false))
		}
	}

	test("State: constructor validates votes are from players") {
		val vote = Vote(userId3, Map(movieA -> 1, movieB -> 2), None)

		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId1, userId2))
				.copy(votes = Map(userId3 -> vote))
		}
	}

	test("State: constructor validates numRounds range when defined") {
		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId1)).copy(numRounds = Some(0))
		}

		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId1)).copy(numRounds = Some(4))
		}
	}

	test("State: constructor validates roundHistory size matches winners size") {
		val roundSummary = RoundSummary(1, Seq(movieA, movieB), movieA)

		intercept[IllegalArgumentException] {
			State.initial(userId1, Seq(userId1))
				.copy(
					roundWinners = Seq(movieA, movieB),
					roundHistory = Seq(roundSummary)
				)
		}
	}

	test("State: isConfigured returns true when both numRounds and voteMethod set") {
		val state = State.initial(userId1, Seq(userId1))
			.copy(numRounds = Some(2), voteMethod = Some(VoteMethod.Borda))

		assert(state.isConfigured)
	}

	test("State: isConfigured returns false when only numRounds set") {
		val state = State.initial(userId1, Seq(userId1))
			.copy(numRounds = Some(2))

		assert(!state.isConfigured)
	}

	test("State: isConfigured returns false when only voteMethod set") {
		val state = State.initial(userId1, Seq(userId1))
			.copy(voteMethod = Some(VoteMethod.Borda))

		assert(!state.isConfigured)
	}

	test("State: allPlayersVoted returns true when all have voted") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(hasVoted = Map(userId1 -> true, userId2 -> true))

		assert(state.allPlayersVoted)
	}

	test("State: allPlayersVoted returns false when some haven't voted") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(hasVoted = Map(userId1 -> true, userId2 -> false))

		assert(!state.allPlayersVoted)
	}

	test("State: isCreator returns true for creator") {
		val state = State.initial(userId1, Seq(userId1, userId2))

		assert(state.isCreator(userId1))
	}

	test("State: isCreator returns false for non-creator") {
		val state = State.initial(userId1, Seq(userId1, userId2))

		assert(!state.isCreator(userId2))
	}

	test("State: votedCount returns correct count") {
		val state = State.initial(userId1, Seq(userId1, userId2, userId3))
			.copy(hasVoted = Map(userId1 -> true, userId2 -> true, userId3 -> false))

		assertEquals(state.votedCount, 2)
	}

	test("State: votedCount returns zero when no votes") {
		val state = State.initial(userId1, Seq(userId1, userId2))

		assertEquals(state.votedCount, 0)
	}

	// ============================================================
	// View Case Class Tests
	// ============================================================

	test("LobbyView: constructor creates valid view") {
		val view = LobbyView(
			isCreator = true,
			configuration = Some(GameConfiguration(2, VoteMethod.Borda)),
			waitingForCreator = false,
			players = Seq(userId1, userId2)
		)

		assertEquals(view.isCreator, true)
		assert(view.configuration.isDefined)
		assertEquals(view.waitingForCreator, false)
	}

	test("LobbyView: constructor throws on empty players list") {
		intercept[IllegalArgumentException] {
			LobbyView(
				isCreator = true,
				configuration = None,
				waitingForCreator = true,
				players = Seq.empty
			)
		}
	}

	test("LobbyView: constructor throws when configured but still waiting") {
		intercept[IllegalArgumentException] {
			LobbyView(
				isCreator = true,
				configuration = Some(GameConfiguration(2, VoteMethod.Borda)),
				waitingForCreator = true,
				players = Seq(userId1)
			)
		}
	}

	test("RankingView: constructor creates valid view") {
		val view = RankingView(
			movies = Seq(movieA, movieB, movieC),
			roundNumber = 1,
			isFinalRound = false,
			hasSubmitted = false,
			playersReady = Map(userId1 -> false, userId2 -> false)
		)

		assertEquals(view.movies.size, 3)
		assertEquals(view.roundNumber, 1)
		assertEquals(view.isFinalRound, false)
	}

	test("RankingView: constructor throws on empty movies list") {
		intercept[IllegalArgumentException] {
			RankingView(
				movies = Seq.empty,
				roundNumber = 1,
				isFinalRound = false,
				hasSubmitted = false,
				playersReady = Map(userId1 -> false)
			)
		}
	}

	test("RankingView: constructor throws on non-positive round number") {
		intercept[IllegalArgumentException] {
			RankingView(
				movies = Seq(movieA),
				roundNumber = 0,
				isFinalRound = false,
				hasSubmitted = false,
				playersReady = Map(userId1 -> false)
			)
		}
	}

	test("RankingView: constructor throws on empty playersReady") {
		intercept[IllegalArgumentException] {
			RankingView(
				movies = Seq(movieA),
				roundNumber = 1,
				isFinalRound = false,
				hasSubmitted = false,
				playersReady = Map.empty
			)
		}
	}

	test("RoundResultsView: constructor creates valid view") {
		val vote = Vote(userId1, Map(movieA -> 1, movieB -> 2), None)
		val view = RoundResultsView(
			roundNumber = 1,
			winner = movieA,
			allVotes = Map(userId1 -> vote),
			voteMethod = VoteMethod.Borda,
			totalRounds = 3
		)

		assertEquals(view.roundNumber, 1)
		assertEquals(view.winner, movieA)
		assertEquals(view.allVotes.size, 1)
		assertEquals(view.totalRounds, 3)
	}

	test("RoundResultsView: constructor throws on non-positive round number") {
		val vote = Vote(userId1, Map(movieA -> 1), None)

		intercept[IllegalArgumentException] {
			RoundResultsView(0, movieA, Map(userId1 -> vote), VoteMethod.Borda, 2)
		}
	}

	test("RoundResultsView: constructor throws on empty votes") {
		intercept[IllegalArgumentException] {
			RoundResultsView(1, movieA, Map.empty, VoteMethod.Borda, 2)
		}
	}

	test("RoundResultsView: constructor throws on invalid totalRounds") {
		val vote = Vote(userId1, Map(movieA -> 1), None)

		intercept[IllegalArgumentException] {
			RoundResultsView(1, movieA, Map(userId1 -> vote), VoteMethod.Borda, 0)
		}

		intercept[IllegalArgumentException] {
			RoundResultsView(1, movieA, Map(userId1 -> vote), VoteMethod.Borda, 4)
		}
	}

	test("RoundResultsView: constructor throws when roundNumber exceeds totalRounds") {
		val vote = Vote(userId1, Map(movieA -> 1), None)

		intercept[IllegalArgumentException] {
			RoundResultsView(4, movieA, Map(userId1 -> vote), VoteMethod.Borda, 3)
		}
	}

	test("FinalResultsView: constructor creates valid view") {
		val vote = Vote(userId1, Map(movieA -> 1, movieB -> 2), None)
		val roundSummary = RoundSummary(1, Seq(movieA, movieB, movieC), movieA)
		val view = FinalResultsView(
			ultimateWinner = movieA,
			roundHistory = Seq(roundSummary),
			finalRoundVotes = Map(userId1 -> vote),
			voteMethod = VoteMethod.Copeland
		)

		assertEquals(view.ultimateWinner, movieA)
		assertEquals(view.roundHistory.size, 1)
		assertEquals(view.finalRoundVotes.size, 1)
		assertEquals(view.voteMethod, VoteMethod.Copeland)
	}

	test("FinalResultsView: constructor throws on empty roundHistory") {
		val vote = Vote(userId1, Map(movieA -> 1), None)

		intercept[IllegalArgumentException] {
			FinalResultsView(movieA, Seq.empty, Map(userId1 -> vote), VoteMethod.Borda)
		}
	}

	test("FinalResultsView: constructor throws on empty finalRoundVotes") {
		val roundSummary = RoundSummary(1, Seq(movieA, movieB), movieA)

		intercept[IllegalArgumentException] {
			FinalResultsView(movieA, Seq(roundSummary), Map.empty, VoteMethod.Borda)
		}
	}

	test("RoundSummary: constructor creates valid summary") {
		val summary = RoundSummary(
			roundNumber = 2,
			movies = Seq(movieA, movieB, movieC),
			winner = movieB
		)

		assertEquals(summary.roundNumber, 2)
		assertEquals(summary.movies.size, 3)
		assertEquals(summary.winner, movieB)
	}

	test("RoundSummary: constructor throws on non-positive round number") {
		intercept[IllegalArgumentException] {
			RoundSummary(0, Seq(movieA, movieB), movieA)
		}
	}

	test("RoundSummary: constructor throws on empty movies list") {
		intercept[IllegalArgumentException] {
			RoundSummary(1, Seq.empty, movieA)
		}
	}

	test("RoundSummary: constructor throws when winner not in movies") {
		intercept[IllegalArgumentException] {
			RoundSummary(1, Seq(movieA, movieB), movieC)
		}
	}

	// ============================================================
	// VoteMethod Enum Tests
	// ============================================================

	test("VoteMethod: all enum values exist") {
		val borda = VoteMethod.Borda
		val copeland = VoteMethod.Copeland
		val kemeny = VoteMethod.Kemeny

		assertEquals(borda.toString, "Borda")
		assertEquals(copeland.toString, "Copeland")
		assertEquals(kemeny.toString, "Kemeny")
	}

	// ============================================================
	// GamePhase Enum Tests
	// ============================================================

	test("GamePhase: all enum values exist") {
		val lobby = GamePhase.Lobby
		val roundActive = GamePhase.RoundActive
		val roundResults = GamePhase.RoundResults
		val finalRound = GamePhase.FinalRound
		val finalResults = GamePhase.FinalResults

		assertEquals(lobby.toString, "Lobby")
		assertEquals(roundActive.toString, "RoundActive")
		assertEquals(roundResults.toString, "RoundResults")
		assertEquals(finalRound.toString, "FinalRound")
		assertEquals(finalResults.toString, "FinalResults")
	}

end TypesTests
