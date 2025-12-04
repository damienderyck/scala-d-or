package apps.ul2025app42

import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import scalatags.JsDom.all.*
import org.scalajs.dom
import scala.scalajs.js.annotation.JSExportTopLevel

@JSExportTopLevel("ul2025app42_html")
object UI extends WSClientApp:
  def appId: String = "ul2025app42"
  def uiId: String = "html"
  def init(userId: UserId, sendMessage: ujson.Value => Unit, target: Target): ClientAppInstance =
    new UIInstance(userId, sendMessage, target)

class UIInstance(userId: UserId, sendMessage: ujson.Value => Unit, target: Target)
    extends WebClientAppInstance[Event, View](userId, sendMessage, target):

  override val wire = apps.ul2025app42.Wire
  private var currentRanking: List[Movie] = List.empty
  private var currentComments: Map[String, String] = Map.empty
  private var lastRoundSeen: Int = -1

  override def render(userId: UserId, view: View): Frag =
    view match
      case v: LobbyView => renderLobby(v)
      case v: RankingView      => renderRanking(v)
      case v: RoundResultsView => renderRoundResults(v)
      case v: FinalResultsView => renderFinalResults(v)

  def renderLobby(v: LobbyView): Frag =
    div(cls := "container")(
      h1("Movie Night Lobby"),
      div(
        border := "1px solid #ddd", padding := "10px", borderRadius := "5px",
        h3("Players connected:"),
        if v.players.isEmpty then p(i("Waiting for players..."))
        else ul(for p <- v.players yield li(p.toString))
      ),
      hr(),
      if v.isCreator then renderCreatorControls(v) else renderWaitingScreen(v)
    )

  def renderCreatorControls(v: LobbyView): Frag =
    val currentRounds = v.configuration.map(_.numRounds).getOrElse(1)
    val currentMethod = v.configuration.map(_.voteMethod).getOrElse(VoteMethod.Borda)
    div(padding := "15px", backgroundColor := "#f8f9fa", borderRadius := "8px")(
      h3("Configuration"),
      div(marginBottom := "10px")(
        label(fontWeight := "bold", "Method: "),
        select(
          onchange := { (e: dom.Event) =>
            val mStr = e.target.asInstanceOf[dom.html.Select].value
            val m = mStr match
              case "Borda" => VoteMethod.Borda
              case "Copeland" => VoteMethod.Copeland
              case "Kemeny" => VoteMethod.Kemeny
            sendEvent(Event.ConfigureGame(currentRounds, m))
          }
        )(
          option(value := "Borda", if currentMethod == VoteMethod.Borda then selected := true else (), "Borda Count"),
          option(value := "Copeland", if currentMethod == VoteMethod.Copeland then selected := true else (), "Copeland Method"),
          option(value := "Kemeny", if currentMethod == VoteMethod.Kemeny then selected := true else (), "Kemeny-Young")
        )
      ),
      div(marginBottom := "10px")(
        label(fontWeight := "bold", "Rounds: "),
        select(
          onchange := { (e: dom.Event) =>
            val r = e.target.asInstanceOf[dom.html.Select].value.toInt
            sendEvent(Event.ConfigureGame(r, currentMethod))
          }
        )(
          option(value := "1", if currentRounds == 1 then selected := true else (), "1 Round"),
          option(value := "2", if currentRounds == 2 then selected := true else (), "2 Rounds"),
          option(value := "3", if currentRounds == 3 then selected := true else (), "3 Rounds")
        )
      ),
      br(),
      button(
        padding := "10px", backgroundColor := "green", color := "white", border := "none", cursor := "pointer",
        onclick := { () => sendEvent(Event.StartGame) }, "START GAME"
      )
    )

  def renderWaitingScreen(v: LobbyView): Frag =
    div(
      if v.waitingForCreator then p(i("Waiting for host..."))
      else div(
        p(b("Configured!")),
        ul(li(s"Rounds: ${v.configuration.map(_.numRounds).getOrElse("?")}"), li(s"Method: ${v.configuration.map(_.voteMethod).getOrElse("?")}")),
        p(color := "blue", "Ready to start")
      )
    )

  def renderRanking(v: RankingView): Frag =
    if v.roundNumber != lastRoundSeen then
      currentRanking = List.empty
      currentComments = Map.empty
      lastRoundSeen = v.roundNumber

    div(cls := "container")(
      h2(s"Round ${v.roundNumber}"),
      if v.hasSubmitted then div(textAlign := "center", color := "green")(h1("✅"), p("Vote Submitted! Waiting..."))
      else renderInteractiveVoting(v)
    )

  def renderInteractiveVoting(v: RankingView): Frag =
    div(id := "voting-interface")(
      p("Click movies to rank them (1 to 5)."),
      div(display := "flex", justifyContent := "space-between", style := "gap: 20px")(
        div(width := "48%", border := "1px solid #ccc", padding := "10px")(
          h3("Available"),
          for movie <- v.movies.filterNot(m => currentRanking.exists(_.id == m.id)) yield
            renderMovieCard(movie, onClick = () => { 
              currentRanking = currentRanking :+ movie
              refreshUI(v) 
            }, isRanked = false)
        ),
        div(width := "48%", border := "2px solid #007bff", padding := "10px", backgroundColor := "#f0f8ff")(
          h3("My Ranking"),
          if currentRanking.isEmpty then p(i("Empty...")) else (),
          for (movie, index) <- currentRanking.zipWithIndex yield
            div(marginBottom := "10px")(
              b(s"#${index + 1} "),
              renderMovieCard(movie, onClick = () => { 
                currentRanking = currentRanking.filterNot(_.id == movie.id)
                refreshUI(v)
              }, isRanked = true),
              input(`type` := "text", placeholder := "Comment...", width := "90%", value := currentComments.getOrElse(movie.id, ""), oninput := { (e: dom.Event) =>
                val txt = e.target.asInstanceOf[dom.html.Input].value
                currentComments = currentComments + (movie.id -> txt)
              })
            )
        )
      ),
      div(marginTop := "20px", textAlign := "center")(
        button(
          padding := "10px 20px", disabled := currentRanking.size < 5,
          backgroundColor := (if currentRanking.size == 5 then "#007bff" else "#ccc"), color := "white", border := "none",
          onclick := { () => if currentRanking.size == 5 then submitVote() },
          if currentRanking.size < 5 then s"Pick ${5 - currentRanking.size} more" else "SUBMIT"
        )
      )
    )

  def refreshUI(v: RankingView): Unit =
    val el = dom.document.getElementById("voting-interface")
    if el != null then 
      val newContent = renderInteractiveVoting(v).render
      el.replaceWith(newContent)

  def submitVote(): Unit =
    val rankingMap = currentRanking.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
    val commentsMap = currentComments.flatMap { case (mid, txt) => currentRanking.find(_.id == mid).map(m => m -> txt) }
    sendEvent(Event.SubmitRanking(rankingMap, if commentsMap.isEmpty then None else Some(commentsMap)))

  def renderMovieCard(movie: Movie, onClick: () => Unit, isRanked: Boolean): Frag =
    div(
      border := "1px solid #ddd", margin := "5px 0", padding := "5px", cursor := "pointer", backgroundColor := "white",
      onclick := onClick,
      display := "flex", alignItems := "center", style := "gap: 10px"
    )(
      img(src := movie.posterUrl, height := "50px", width := "35px", style := "object-fit: cover"),
      div(div(fontWeight := "bold", movie.title), div(fontSize := "0.8em", s"${movie.director}"))
    )

  def renderRoundResults(v: RoundResultsView): Frag =
    div(textAlign := "center")(h2(s"Winner: ${v.winner.title}"), img(src := v.winner.posterUrl, height := "200px"), p("Next round soon..."))

  def renderFinalResults(v: FinalResultsView): Frag =
    div(textAlign := "center")(h1("WINNER"), h2(v.ultimateWinner.title), img(src := v.ultimateWinner.posterUrl, height := "300px"), h3("Game Over"))