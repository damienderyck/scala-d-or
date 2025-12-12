package apps.ul2025app42

import cs214.webapp.{UserId, IllegalMoveException, Action}
import munit.FunSuite
import scala.util.{Success, Failure}

class LogicTests extends FunSuite:

	private val userId1 = mkUserId("player1")
	private val userId2 = mkUserId("player2")
	private val userId3 = mkUserId("player3")

	private val movieA = Movie("a", "Movie A", "Director A", 2020, Seq("Actor A"), "Synopsis A", "http://poster.a", "http://video.a")
	private val movieB = Movie("b", "Movie B", "Director B", 2021, Seq("Actor B"), "Synopsis B", "http://poster.b", "http://video.b")
	private val movieC = Movie("c", "Movie C", "Director C", 2022, Seq("Actor C"), "Synopsis C", "http://poster.c", "http://video.c")
	private val movieD = Movie("d", "Movie D", "Director D", 2023, Seq("Actor D"), "Synopsis D", "http://poster.d", "http://video.d")
	private val movieE = Movie("e", "Movie E", "Director E", 2024, Seq("Actor E"), "Synopsis E", "http://poster.e", "http://video.e")

	private val testMovies = List(movieA, movieB, movieC, movieD, movieE,
		Movie("f", "Movie F", "Director F", 2025, Seq("Actor F"), "Synopsis F", "http://poster.f", "http://video.f"),
		Movie("g", "Movie G", "Director G", 2026, Seq("Actor G"), "Synopsis G", "http://poster.g", "http://video.g"),
		Movie("h", "Movie H", "Director H", 2027, Seq("Actor H"), "Synopsis H", "http://poster.h", "http://video.h")
	)

	private val logic = Logic()

	// ============================================================
	// init() Tests
	// ============================================================

	test("Logic: init creates initial state with one player") {
		val state = logic.init(Seq(userId1))

		assertEquals(state.currentPhase, GamePhase.Lobby)
		assertEquals(state.players, Seq(userId1))
		assertEquals(state.creator, userId1)
		assertEquals(state.currentRoundNumber, 0)
		assertEquals(state.numRounds, None)
		assertEquals(state.voteMethod, None)
		assert(!state.isConfigured)
	}

	test("Logic: init creates initial state with multiple players") {
		val state = logic.init(Seq(userId1, userId2, userId3))

		assertEquals(state.currentPhase, GamePhase.Lobby)
		assertEquals(state.players.size, 3)
		assertEquals(state.creator, userId1)
		assertEquals(state.hasVoted.size, 3)
		assert(state.hasVoted.values.forall(_ == false))
	}

	test("Logic: init throws on empty player list") {
		intercept[IllegalArgumentException] {
			logic.init(Seq.empty)
		}
	}

	// ============================================================
	// project() Tests - LobbyView
	// ============================================================

	test("Logic: project returns LobbyView for creator in unconfigured lobby") {
		val state = State.initial(userId1, Seq(userId1, userId2))
		val view = logic.project(state)(userId1)

		view match
			case LobbyView(isCreator, configuration, waitingForCreator, players) =>
				assertEquals(isCreator, true)
				assertEquals(configuration, None)
				assertEquals(waitingForCreator, true)
				assertEquals(players.size, 2)
			case _ => fail("Expected LobbyView")
	}

	test("Logic: project returns LobbyView for non-creator in unconfigured lobby") {
		val state = State.initial(userId1, Seq(userId1, userId2))
		val view = logic.project(state)(userId2)

		view match
			case LobbyView(isCreator, configuration, waitingForCreator, players) =>
				assertEquals(isCreator, false)
				assertEquals(waitingForCreator, true)
			case _ => fail("Expected LobbyView")
	}

	test("Logic: project returns LobbyView with configuration after setup") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(numRounds = Some(2), voteMethod = Some(VoteMethod.Borda))
		val view = logic.project(state)(userId1)

		view match
			case LobbyView(isCreator, configuration, waitingForCreator, players) =>
				assert(configuration.isDefined)
				assertEquals(configuration.get.numRounds, 2)
				assertEquals(configuration.get.voteMethod, VoteMethod.Borda)
				assertEquals(waitingForCreator, false)
			case _ => fail("Expected LobbyView")
	}

	// ============================================================
	// project() Tests - RankingView
	// ============================================================

	test("Logic: project returns RankingView for active round") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC, movieD, movieE),
				voteMethod = Some(VoteMethod.Borda)
			)
		val view = logic.project(state)(userId1)

		view match
			case RankingView(movies, roundNumber, isFinalRound, hasSubmitted, playersReady) =>
				assertEquals(movies.size, 5)
				assertEquals(roundNumber, 1)
				assertEquals(isFinalRound, false)
				assertEquals(hasSubmitted, false)
			case _ => fail("Expected RankingView")
	}

	test("Logic: project returns RankingView for final round") {
		val roundSummary1 = RoundSummary(1, Seq(movieA, movieB, movieC, movieD, movieE), movieA)
		val roundSummary2 = RoundSummary(2, Seq(movieA, movieB, movieC, movieD, movieE), movieB)
		val roundSummary3 = RoundSummary(3, Seq(movieA, movieB, movieC, movieD, movieE), movieC)
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.FinalRound,
				currentRoundNumber = 4,
				currentMovies = Seq(movieA, movieB, movieC),
				roundWinners = Seq(movieA, movieB, movieC),
				roundHistory = Seq(roundSummary1, roundSummary2, roundSummary3),
				numRounds = Some(3),
				voteMethod = Some(VoteMethod.Copeland)
			)
		val view = logic.project(state)(userId1)

		view match
			case RankingView(movies, roundNumber, isFinalRound, hasSubmitted, playersReady) =>
				assertEquals(isFinalRound, true)
				assertEquals(roundNumber, 4)
			case _ => fail("Expected RankingView")
	}

	test("Logic: project shows hasSubmitted true after user votes") {
		val vote = Vote(userId1, Map(movieA -> 1, movieB -> 2, movieC -> 3), None)
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC),
				voteMethod = Some(VoteMethod.Borda),
				votes = Map(userId1 -> vote),
				hasVoted = Map(userId1 -> true, userId2 -> false)
			)
		val view = logic.project(state)(userId1)

		view match
			case RankingView(_, _, _, hasSubmitted, _) =>
				assertEquals(hasSubmitted, true)
			case _ => fail("Expected RankingView")
	}

	// ============================================================
	// project() Tests - RoundResultsView
	// ============================================================

	test("Logic: project returns RoundResultsView after round completes") {
		val vote1 = Vote(userId1, Map(movieA -> 1, movieB -> 2), None)
		val vote2 = Vote(userId2, Map(movieA -> 1, movieB -> 2), None)
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundResults,
				currentRoundNumber = 1,
				roundWinners = Seq(movieA),
				votes = Map(userId1 -> vote1, userId2 -> vote2),
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda),
				roundHistory = Seq(RoundSummary(1, Seq(movieA, movieB), movieA))
			)
		val view = logic.project(state)(userId1)

		view match
			case RoundResultsView(roundNumber, winner, allVotes, voteMethod, totalRounds) =>
				assertEquals(roundNumber, 1)
				assertEquals(winner, movieA)
				assertEquals(allVotes.size, 2)
				assertEquals(voteMethod, VoteMethod.Borda)
				assertEquals(totalRounds, 2)
			case _ => fail("Expected RoundResultsView")
	}

	// ============================================================
	// project() Tests - FinalResultsView
	// ============================================================

	test("Logic: project returns FinalResultsView at game end") {
		val vote1 = Vote(userId1, Map(movieA -> 1, movieB -> 2), None)
		val vote2 = Vote(userId2, Map(movieA -> 1, movieB -> 2), None)
		val roundHistory = Seq(
			RoundSummary(1, Seq(movieA, movieB, movieC), movieA),
			RoundSummary(2, Seq(movieD, movieE, movieB), movieB),
			RoundSummary(3, Seq(movieA, movieB), movieA)
		)
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.FinalResults,
				currentRoundNumber = 3,
				roundWinners = Seq(movieA, movieB, movieA),
				votes = Map(userId1 -> vote1, userId2 -> vote2),
				voteMethod = Some(VoteMethod.Kemeny),
				roundHistory = roundHistory,
				numRounds = Some(2)
			)
		val view = logic.project(state)(userId1)

		view match
			case FinalResultsView(ultimateWinner, history, finalRoundVotes, voteMethod) =>
				assertEquals(ultimateWinner, movieA)
				assertEquals(history.size, 3)
				assertEquals(finalRoundVotes.size, 2)
				assertEquals(voteMethod, VoteMethod.Kemeny)
			case _ => fail("Expected FinalResultsView")
	}

	test("Logic: project throws when userId is not a player") {
		val state = State.initial(userId1, Seq(userId1, userId2))

		intercept[IllegalArgumentException] {
			logic.project(state)(userId3)
		}
	}

	// ============================================================
	// transition() - ConfigureGame Tests
	// ============================================================

	test("Logic: transition handles ConfigureGame from creator") {
		val state = State.initial(userId1, Seq(userId1, userId2))
		val result = logic.transition(state)(userId1, Event.ConfigureGame(2, VoteMethod.Borda))

		result match
			case Success(actions) =>
				assertEquals(actions.size, 1)
				actions.head match
					case Action.Render(newState: State) =>
						assertEquals(newState.numRounds, Some(2))
						assertEquals(newState.voteMethod, Some(VoteMethod.Borda))
						assert(newState.isConfigured)
					case _ => fail("Expected Render action")
			case Failure(ex) => fail(s"Expected Success, got Failure: ${ex.getMessage}")
	}

	test("Logic: transition rejects ConfigureGame from non-creator") {
		val state = State.initial(userId1, Seq(userId1, userId2))
		val result = logic.transition(state)(userId2, Event.ConfigureGame(2, VoteMethod.Borda))

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("creator"))
			case _ => fail("Expected Failure with IllegalMoveException")
	}

	test("Logic: transition rejects ConfigureGame with invalid round count") {
		val state = State.initial(userId1, Seq(userId1, userId2))

		val result1 = logic.transition(state)(userId1, Event.ConfigureGame(0, VoteMethod.Borda))
		assert(result1.isFailure)

		val result2 = logic.transition(state)(userId1, Event.ConfigureGame(4, VoteMethod.Borda))
		assert(result2.isFailure)

		val result3 = logic.transition(state)(userId1, Event.ConfigureGame(-1, VoteMethod.Borda))
		assert(result3.isFailure)
	}

	test("Logic: transition rejects ConfigureGame after game started") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda)
			)
		val result = logic.transition(state)(userId1, Event.ConfigureGame(3, VoteMethod.Copeland))

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("lobby"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition allows reconfiguring in lobby") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(numRounds = Some(2), voteMethod = Some(VoteMethod.Borda))

		val result = logic.transition(state)(userId1, Event.ConfigureGame(3, VoteMethod.Kemeny))

		result match
			case Success(actions) =>
				actions.head match
					case Action.Render(newState: State) =>
						assertEquals(newState.numRounds, Some(3))
						assertEquals(newState.voteMethod, Some(VoteMethod.Kemeny))
					case _ => fail("Expected Render")
			case _ => fail("Expected Success")
	}

	// ============================================================
	// transition() - StartGame Tests
	// ============================================================

	test("Logic: transition handles StartGame from creator") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(numRounds = Some(2), voteMethod = Some(VoteMethod.Borda))
		val result = logic.transition(state)(userId1, Event.StartGame)

		result match
			case Success(actions) =>
				assertEquals(actions.size, 1)
				actions.head match
					case Action.Render(newState: State) =>
						assertEquals(newState.currentPhase, GamePhase.RoundActive)
						assertEquals(newState.currentRoundNumber, 1)
						assertEquals(newState.currentMovies.size, 5)
						assert(newState.votes.isEmpty)
						assert(newState.hasVoted.values.forall(_ == false))
					case _ => fail("Expected Render action")
			case Failure(ex) => fail(s"Expected Success, got Failure: ${ex.getMessage}")
	}

	test("Logic: transition rejects StartGame from non-creator") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(numRounds = Some(2), voteMethod = Some(VoteMethod.Borda))
		val result = logic.transition(state)(userId2, Event.StartGame)

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("creator"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition rejects StartGame without configuration") {
		val state = State.initial(userId1, Seq(userId1, userId2))
		val result = logic.transition(state)(userId1, Event.StartGame)

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("configured"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition rejects StartGame after game already started") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda)
			)
		val result = logic.transition(state)(userId1, Event.StartGame)

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("already started"))
			case _ => fail("Expected Failure")
	}

	// ============================================================
	// transition() - SubmitRanking Tests
	// ============================================================

	test("Logic: transition handles SubmitRanking during RoundActive") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC, movieD, movieE),
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda)
			)
		val ranking = Map(movieA -> 1, movieB -> 2, movieC -> 3, movieD -> 4, movieE -> 5)
		val result = logic.transition(state)(userId1, Event.SubmitRanking(ranking, None))

		result match
			case Success(actions) =>
				actions.head match
					case Action.Render(newState: State) =>
						assert(newState.votes.contains(userId1))
						assertEquals(newState.hasVoted(userId1), true)
						assertEquals(newState.hasVoted(userId2), false)
					case _ => fail("Expected Render action")
			case Failure(ex) => fail(s"Expected Success, got Failure: ${ex.getMessage}")
	}

	test("Logic: transition handles SubmitRanking with comments") {
		val state = State.initial(userId1, Seq(userId1))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC),
				numRounds = Some(1),
				voteMethod = Some(VoteMethod.Borda)
			)
		val ranking = Map(movieA -> 1, movieB -> 2, movieC -> 3)
		val comments = Some(Map(movieA -> "Great!", movieB -> "Good"))
		val result = logic.transition(state)(userId1, Event.SubmitRanking(ranking, comments))

		result match
			case Success(actions) =>
				// Should transition to results when all players voted
				val lastAction = actions.last
				lastAction match
					case Action.Render(newState: State) =>
						assert(newState.currentPhase == GamePhase.RoundResults || newState.currentPhase == GamePhase.FinalResults)
						assert(newState.votes.contains(userId1))
						assert(newState.votes(userId1).comments.isDefined)
					case _ => fail("Expected Render action")
			case Failure(ex) => fail(s"Expected Success, got Failure: ${ex.getMessage}")
	}

	test("Logic: transition advances to RoundResults when all players vote") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC),
				numRounds = Some(1),
				voteMethod = Some(VoteMethod.Borda),
				votes = Map(userId1 -> Vote(userId1, Map(movieA -> 1, movieB -> 2, movieC -> 3), None)),
				hasVoted = Map(userId1 -> true, userId2 -> false)
			)
		val ranking = Map(movieA -> 1, movieB -> 2, movieC -> 3)
		val result = logic.transition(state)(userId2, Event.SubmitRanking(ranking, None))

		result match
			case Success(actions) =>
				// Should have single round game go straight to final results
				val lastAction = actions.last
				lastAction match
					case Action.Render(newState: State) =>
						assertEquals(newState.currentPhase, GamePhase.FinalResults)
						assertEquals(newState.roundWinners.size, 1)
					case _ => fail("Expected Render action")
			case Failure(ex) => fail(s"Expected Success, got Failure: ${ex.getMessage}")
	}

	test("Logic: transition rejects SubmitRanking when already voted") {
		val vote = Vote(userId1, Map(movieA -> 1, movieB -> 2, movieC -> 3), None)
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC),
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda),
				votes = Map(userId1 -> vote),
				hasVoted = Map(userId1 -> true, userId2 -> false)
			)
		val ranking = Map(movieA -> 1, movieB -> 2, movieC -> 3)
		val result = logic.transition(state)(userId1, Event.SubmitRanking(ranking, None))

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("already submitted"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition rejects SubmitRanking in wrong phase") {
		val state = State.initial(userId1, Seq(userId1, userId2))
		val ranking = Map(movieA -> 1, movieB -> 2, movieC -> 3)
		val result = logic.transition(state)(userId1, Event.SubmitRanking(ranking, None))

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("phase"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition rejects SubmitRanking with wrong movie set") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC),
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda)
			)
		val wrongRanking = Map(movieD -> 1, movieE -> 2, movieA -> 3)
		val result = logic.transition(state)(userId1, Event.SubmitRanking(wrongRanking, None))

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("exactly the movies"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition rejects SubmitRanking with duplicate positions") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC),
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda)
			)
		val badRanking = Map(movieA -> 1, movieB -> 1, movieC -> 3)
		val result = logic.transition(state)(userId1, Event.SubmitRanking(badRanking, None))

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("unique"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition rejects SubmitRanking with invalid position range") {
		val state = State.initial(userId1, Seq(userId1, userId2))
			.copy(
				currentPhase = GamePhase.RoundActive,
				currentRoundNumber = 1,
				currentMovies = Seq(movieA, movieB, movieC),
				numRounds = Some(2),
				voteMethod = Some(VoteMethod.Borda)
			)
		val badRanking = Map(movieA -> 1, movieB -> 2, movieC -> 5)
		val result = logic.transition(state)(userId1, Event.SubmitRanking(badRanking, None))

		result match
			case Failure(ex: IllegalMoveException) =>
				assert(ex.getMessage.contains("range from 1 to"))
			case _ => fail("Expected Failure")
	}

	test("Logic: transition throws when non-player attempts action") {
		val state = State.initial(userId1, Seq(userId1, userId2))

		intercept[IllegalArgumentException] {
			logic.transition(state)(userId3, Event.StartGame)
		}
	}

	// ============================================================
	// Multi-round game flow Tests
	// ============================================================

	test("Logic: full game flow for single round game") {
		// Initial state
		var state = logic.init(Seq(userId1, userId2))

		// Configure
		val configResult = logic.transition(state)(userId1, Event.ConfigureGame(1, VoteMethod.Borda))
		state = configResult.get.head.asInstanceOf[Action.Render[State]].st

		// Start game
		val startResult = logic.transition(state)(userId1, Event.StartGame)
		state = startResult.get.head.asInstanceOf[Action.Render[State]].st
		assertEquals(state.currentPhase, GamePhase.RoundActive)
		assertEquals(state.currentRoundNumber, 1)

		// Both players vote
		val movies = state.currentMovies.take(5).toList
		val ranking1 = movies.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
		val voteResult1 = logic.transition(state)(userId1, Event.SubmitRanking(ranking1, None))
		state = voteResult1.get.head.asInstanceOf[Action.Render[State]].st

		val ranking2 = movies.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
		val voteResult2 = logic.transition(state)(userId2, Event.SubmitRanking(ranking2, None))
		val finalActions = voteResult2.get
		state = finalActions.last.asInstanceOf[Action.Render[State]].st

		// Should be in FinalResults
		assertEquals(state.currentPhase, GamePhase.FinalResults)
		assertEquals(state.roundWinners.size, 1)
	}

	test("Logic: full game flow for two round game") {
		var state = logic.init(Seq(userId1))

		// Configure 2 rounds
		val configResult = logic.transition(state)(userId1, Event.ConfigureGame(2, VoteMethod.Borda))
		state = configResult.get.head.asInstanceOf[Action.Render[State]].st

		// Start game
		val startResult = logic.transition(state)(userId1, Event.StartGame)
		state = startResult.get.head.asInstanceOf[Action.Render[State]].st
		assertEquals(state.currentRoundNumber, 1)

		// Round 1 vote
		val movies1 = state.currentMovies.take(5).toList
		val ranking1 = movies1.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
		val voteResult1 = logic.transition(state)(userId1, Event.SubmitRanking(ranking1, None))

		// Should go through: RoundResults -> Pause -> RoundActive (round 2)
		val actions1 = voteResult1.get
		assert(actions1.size >= 2) // At least results and next round

		val resultState = actions1.head.asInstanceOf[Action.Render[State]].st
		assertEquals(resultState.currentPhase, GamePhase.RoundResults)

		val nextState = actions1.last.asInstanceOf[Action.Render[State]].st
		assertEquals(nextState.currentPhase, GamePhase.RoundActive)
		assertEquals(nextState.currentRoundNumber, 2)
		state = nextState

		// Round 2 vote
		val movies2 = state.currentMovies.take(5).toList
		val ranking2 = movies2.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
		val voteResult2 = logic.transition(state)(userId1, Event.SubmitRanking(ranking2, None))

		// Should go to FinalRound
		val actions2 = voteResult2.get
		val finalRoundState = actions2.last.asInstanceOf[Action.Render[State]].st
		assertEquals(finalRoundState.currentPhase, GamePhase.FinalRound)
		assertEquals(finalRoundState.currentRoundNumber, 3)
		assertEquals(finalRoundState.currentMovies.size, 2) // Winners from 2 rounds
		state = finalRoundState

		// Final round vote
		val finalMovies = state.currentMovies.toList
		val finalRanking = finalMovies.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
		val finalVoteResult = logic.transition(state)(userId1, Event.SubmitRanking(finalRanking, None))

		val finalActions = finalVoteResult.get
		val endState = finalActions.last.asInstanceOf[Action.Render[State]].st
		assertEquals(endState.currentPhase, GamePhase.FinalResults)
	}

	// ============================================================
	// selectRandomMovies Tests (additional edge cases)
	// ============================================================

	test("Logic: selectRandomMovies selects correct number") {
		val selected = logic.selectRandomMovies(testMovies, 3)
		assertEquals(selected.size, 3)
	}

	test("Logic: selectRandomMovies excludes specified movies") {
		val exclude = Set(movieA, movieB)
		val selected = logic.selectRandomMovies(testMovies, 5, exclude)

		assertEquals(selected.size, 5)
		assert(!selected.contains(movieA))
		assert(!selected.contains(movieB))
	}

	test("Logic: selectRandomMovies with exclusions reduces available pool") {
		val exclude = testMovies.take(5).toSet
		val selected = logic.selectRandomMovies(testMovies, 3, exclude)

		assertEquals(selected.size, 3)
		assert(selected.forall(!exclude.contains(_)))
	}

	test("Logic: selectRandomMovies throws when requesting more than available") {
		val exclude = testMovies.take(6).toSet

		intercept[IllegalArgumentException] {
			logic.selectRandomMovies(testMovies, 5, exclude)
		}
	}

end LogicTests
