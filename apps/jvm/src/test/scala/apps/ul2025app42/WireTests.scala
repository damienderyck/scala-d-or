package apps.ul2025app42

import cs214.webapp.UserId
import munit.FunSuite
import scala.util.{Success, Failure}

class WireTests extends FunSuite:

	private val userId1 = mkUserId("user1")
	private val userId2 = mkUserId("user2")
	private val userId3 = mkUserId("user3")

	private val movieA = Movie("a", "A bout de souffle", "Godard", 2020, Seq("Actor A"), "Synopsis A", "http://poster.a", "http://video.a")
	private val movieB = Movie("b", "B bout de souffle", "Godard", 2021, Seq("Actor B"), "Synopsis B", "http://poster.b", "http://video.b")
	private val movieC = Movie("c", "C bout de souffle", "Godard", 2022, Seq("Actor C"), "Synopsis C", "http://poster.c", "http://video.c")
	private val movieD = Movie("d", "D bout de souffle", "Godard", 2023, Seq("Actor D"), "Synopsis D", "http://poster.d", "http://video.d")
	private val movieE = Movie("e", "E bout de souffle", "Godard", 2024, Seq("Actor E"), "Synopsis E", "http://poster.e", "http://video.e")

	// ============================================================
	// Event Encoding/Decoding Tests
	// ============================================================

	test("Wire: eventFormat encodes and decodes ConfigureGame with Borda") {
		val event = Event.ConfigureGame(3, VoteMethod.Borda)
		val encoded = Wire.eventFormat.encode(event)
		val decoded = Wire.eventFormat.decode(encoded)

		assertEquals(decoded, Success(event))
	}

	test("Wire: eventFormat encodes and decodes ConfigureGame with Copeland") {
		val event = Event.ConfigureGame(2, VoteMethod.Copeland)
		val encoded = Wire.eventFormat.encode(event)
		val decoded = Wire.eventFormat.decode(encoded)

		assertEquals(decoded, Success(event))
	}

	test("Wire: eventFormat encodes and decodes ConfigureGame with Kemeny") {
		val event = Event.ConfigureGame(1, VoteMethod.Kemeny)
		val encoded = Wire.eventFormat.encode(event)
		val decoded = Wire.eventFormat.decode(encoded)

		assertEquals(decoded, Success(event))
	}

	test("Wire: eventFormat encodes and decodes StartGame") {
		val event = Event.StartGame
		val encoded = Wire.eventFormat.encode(event)
		val decoded = Wire.eventFormat.decode(encoded)

		assertEquals(decoded, Success(event))
	}

	test("Wire: eventFormat encodes and decodes SubmitRanking without comments") {
		val ranking = Map(
			movieA -> 1,
			movieB -> 2,
			movieC -> 3,
			movieD -> 4,
			movieE -> 5
		)
		val event = Event.SubmitRanking(ranking, None)
		val encoded = Wire.eventFormat.encode(event)
		val decoded = Wire.eventFormat.decode(encoded)

		decoded match
			case Success(Event.SubmitRanking(decodedRanking, decodedComments)) =>
				assertEquals(decodedRanking.keySet.map(_.id), ranking.keySet.map(_.id))
				assertEquals(decodedRanking.values.toSet, ranking.values.toSet)
				assertEquals(decodedComments, None)
			case other =>
				fail(s"Expected Success(SubmitRanking), got $other")
	}

	test("Wire: eventFormat encodes and decodes SubmitRanking with comments") {
		val ranking = Map(
			movieA -> 1,
			movieB -> 2,
			movieC -> 3
		)
		val comments = Some(Map(
			movieA -> "Great movie!",
			movieB -> "Not bad",
			movieC -> "Could be better"
		))
		val event = Event.SubmitRanking(ranking, comments)
		val encoded = Wire.eventFormat.encode(event)
		val decoded = Wire.eventFormat.decode(encoded)

		decoded match
			case Success(Event.SubmitRanking(decodedRanking, decodedComments)) =>
				assertEquals(decodedRanking.keySet.map(_.id), ranking.keySet.map(_.id))
				assertEquals(decodedComments.map(_.keySet.map(_.id)), comments.map(_.keySet.map(_.id)))
				assertEquals(decodedComments.map(_.values.toSet), comments.map(_.values.toSet))
			case other =>
				fail(s"Expected Success(SubmitRanking), got $other")
	}

	test("Wire: eventFormat decode fails on unknown event type") {
		val malformedJson = ujson.Obj("type" -> ujson.Str("UnknownEvent"))
		val decoded = Wire.eventFormat.decode(malformedJson)

		assert(decoded.isFailure)
	}

	test("Wire: eventFormat decode fails on invalid vote method") {
		val malformedJson = ujson.Obj(
			"type" -> ujson.Str("ConfigureGame"),
			"numRounds" -> ujson.Num(2),
			"voteMethod" -> ujson.Str("InvalidMethod")
		)
		val decoded = Wire.eventFormat.decode(malformedJson)

		assert(decoded.isFailure)
	}

	// ============================================================
	// View Encoding/Decoding Tests
	// ============================================================

	test("Wire: viewFormat encodes and decodes LobbyView without configuration") {
		val view = LobbyView(
			isCreator = true,
			configuration = None,
			waitingForCreator = true,
			players = Seq(userId1, userId2)
		)
		val encoded = Wire.viewFormat.encode(view)
		val decoded = Wire.viewFormat.decode(encoded)

		assertEquals(decoded, Success(view))
	}

	test("Wire: viewFormat encodes and decodes LobbyView with configuration") {
		val view = LobbyView(
			isCreator = false,
			configuration = Some(GameConfiguration(3, VoteMethod.Kemeny)),
			waitingForCreator = false,
			players = Seq(userId1, userId2, userId3)
		)
		val encoded = Wire.viewFormat.encode(view)
		val decoded = Wire.viewFormat.decode(encoded)

		assertEquals(decoded, Success(view))
	}

	test("Wire: viewFormat encodes and decodes RankingView") {
		val view = RankingView(
			movies = Seq(movieA, movieB, movieC, movieD, movieE),
			roundNumber = 2,
			isFinalRound = false,
			hasSubmitted = true,
			playersReady = Map(userId1 -> true, userId2 -> false)
		)
		val encoded = Wire.viewFormat.encode(view)
		val decoded = Wire.viewFormat.decode(encoded)

		decoded match
			case Success(RankingView(movies, roundNumber, isFinalRound, hasSubmitted, playersReady)) =>
				assertEquals(movies.map(_.id), view.movies.map(_.id))
				assertEquals(roundNumber, view.roundNumber)
				assertEquals(isFinalRound, view.isFinalRound)
				assertEquals(hasSubmitted, view.hasSubmitted)
				assertEquals(playersReady, view.playersReady)
			case other =>
				fail(s"Expected Success(RankingView), got $other")
	}

	test("Wire: viewFormat encodes and decodes RankingView for final round") {
		val view = RankingView(
			movies = Seq(movieA, movieB, movieC),
			roundNumber = 4,
			isFinalRound = true,
			hasSubmitted = false,
			playersReady = Map(userId1 -> false, userId2 -> false, userId3 -> false)
		)
		val encoded = Wire.viewFormat.encode(view)
		val decoded = Wire.viewFormat.decode(encoded)

		decoded match
			case Success(RankingView(movies, roundNumber, isFinalRound, hasSubmitted, playersReady)) =>
				assertEquals(movies.map(_.id), view.movies.map(_.id))
				assertEquals(isFinalRound, true)
				assertEquals(roundNumber, 4)
			case other =>
				fail(s"Expected Success(RankingView), got $other")
	}

	test("Wire: viewFormat encodes and decodes RoundResultsView") {
		val vote1 = Vote(userId1, Map(movieA -> 1, movieB -> 2, movieC -> 3), None)
		val vote2 = Vote(userId2, Map(movieB -> 1, movieA -> 2, movieC -> 3), Some(Map(movieB -> "Best!")))
		val view = RoundResultsView(
			roundNumber = 1,
			winner = movieA,
			allVotes = Map(userId1 -> vote1, userId2 -> vote2),
			voteMethod = VoteMethod.Borda,
			totalRounds = 3
		)
		val encoded = Wire.viewFormat.encode(view)
		val decoded = Wire.viewFormat.decode(encoded)

		decoded match
			case Success(RoundResultsView(roundNumber, winner, allVotes, voteMethod, totalRounds)) =>
				assertEquals(roundNumber, 1)
				assertEquals(winner.id, movieA.id)
				assertEquals(allVotes.size, 2)
				assertEquals(voteMethod, VoteMethod.Borda)
				assertEquals(totalRounds, 3)
			case other =>
				fail(s"Expected Success(RoundResultsView), got $other")
	}

	test("Wire: viewFormat encodes and decodes FinalResultsView") {
		val vote1 = Vote(userId1, Map(movieA -> 1, movieB -> 2), None)
		val vote2 = Vote(userId2, Map(movieB -> 1, movieA -> 2), Some(Map(movieB -> "Winner!")))
		val roundSummary1 = RoundSummary(1, Seq(movieA, movieB, movieC), movieA)
		val roundSummary2 = RoundSummary(2, Seq(movieD, movieE, movieB), movieB)

		val view = FinalResultsView(
			ultimateWinner = movieA,
			roundHistory = Seq(roundSummary1, roundSummary2),
			finalRoundVotes = Map(userId1 -> vote1, userId2 -> vote2),
			voteMethod = VoteMethod.Copeland
		)
		val encoded = Wire.viewFormat.encode(view)
		val decoded = Wire.viewFormat.decode(encoded)

		decoded match
			case Success(FinalResultsView(ultimateWinner, roundHistory, finalRoundVotes, voteMethod)) =>
				assertEquals(ultimateWinner.id, movieA.id)
				assertEquals(roundHistory.size, 2)
				assertEquals(roundHistory.head.roundNumber, 1)
				assertEquals(roundHistory.last.roundNumber, 2)
				assertEquals(finalRoundVotes.size, 2)
				assertEquals(voteMethod, VoteMethod.Copeland)
			case other =>
				fail(s"Expected Success(FinalResultsView), got $other")
	}

	test("Wire: viewFormat decode fails on unknown view type") {
		val malformedJson = ujson.Obj("viewType" -> ujson.Str("UnknownView"))
		val decoded = Wire.viewFormat.decode(malformedJson)

		assert(decoded.isFailure)
	}

	// ============================================================
	// Vote Encoding/Decoding Tests
	// ============================================================

	test("Wire: encodeVote and decodeVote handle votes without comments") {
		val vote = Vote(userId1, Map(movieA -> 1, movieB -> 2, movieC -> 3), None)
		val encoded = Wire.viewFormat.encode(
			RoundResultsView(1, movieA, Map(userId1 -> vote), VoteMethod.Borda, 1)
		)
		val decoded = Wire.viewFormat.decode(encoded)

		decoded match
			case Success(RoundResultsView(_, _, allVotes, _, _)) =>
				assert(allVotes.contains(userId1))
				assertEquals(allVotes(userId1).userId, userId1)
				assertEquals(allVotes(userId1).comments, None)
			case other =>
				fail(s"Expected Success, got $other")
	}

	test("Wire: encodeVote and decodeVote handle votes with comments") {
		val vote = Vote(
			userId1,
			Map(movieA -> 1, movieB -> 2),
			Some(Map(movieA -> "Loved it!", movieB -> "Good"))
		)
		val encoded = Wire.viewFormat.encode(
			RoundResultsView(1, movieA, Map(userId1 -> vote), VoteMethod.Borda, 1)
		)
		val decoded = Wire.viewFormat.decode(encoded)

		decoded match
			case Success(RoundResultsView(_, _, allVotes, _, _)) =>
				assert(allVotes.contains(userId1))
				val decodedVote = allVotes(userId1)
				assert(decodedVote.comments.isDefined)
				assertEquals(decodedVote.comments.get.values.toSet, Set("Loved it!", "Good"))
			case other =>
				fail(s"Expected Success, got $other")
	}

	// ============================================================
	// Movie Serialization Edge Cases
	// ============================================================

	test("Wire: serializeMovies throws on empty list") {
		intercept[IllegalArgumentException] {
			Wire.serializeMovies(List.empty)
		}
	}

	test("Wire: deserializeMovies throws on empty string") {
		intercept[IllegalArgumentException] {
			Wire.deserializeMovies("")
		}
	}

	test("Wire: serializeMovies and deserializeMovies handle movies with empty actors") {
		val movieNoActors = Movie("x", "Title", "Director", 2020, Seq.empty, "Synopsis", "http://poster", "http://video")
		val serialized = Wire.serializeMovies(List(movieNoActors))
		val deserialized = Wire.deserializeMovies(serialized)

		assertEquals(deserialized.head.actors, Seq.empty)
	}

	test("Wire: serializeMovies and deserializeMovies handle movies with multiple actors") {
		val movieManyActors = Movie(
			"y",
			"Title",
			"Director",
			2020,
			Seq("Actor 1", "Actor 2", "Actor 3", "Actor 4"),
			"Synopsis",
			"http://poster",
			"http://video"
		)
		val serialized = Wire.serializeMovies(List(movieManyActors))
		val deserialized = Wire.deserializeMovies(serialized)

		assertEquals(deserialized.head.actors.size, 4)
		assertEquals(deserialized.head.actors.toSet, Set("Actor 1", "Actor 2", "Actor 3", "Actor 4"))
	}

	test("Wire: Round-trip encoding preserves all Vote Method types") {
		val methods = List(VoteMethod.Borda, VoteMethod.Copeland, VoteMethod.Kemeny)

		methods.foreach { method =>
			val event = Event.ConfigureGame(2, method)
			val encoded = Wire.eventFormat.encode(event)
			val decoded = Wire.eventFormat.decode(encoded)

			decoded match
				case Success(Event.ConfigureGame(_, decodedMethod)) =>
					assertEquals(decodedMethod, method)
				case other =>
					fail(s"Failed to decode $method: got $other")
		}
	}

end WireTests
