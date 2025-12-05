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
      case v: LobbyView        => renderLobby(v)
      case v: RankingView      => renderRanking(v)
      case v: RoundResultsView => renderRoundResults(v)
      case v: FinalResultsView => renderFinalResults(v)

  def renderLobby(v: LobbyView): Frag =
    div(cls := "container", display := "flex", flexDirection := "column", alignItems := "center")(
      div(
        backgroundColor := "red", color := "white", width := "100%",
        padding := "10px", textAlign := "center", fontWeight := "bold", fontSize := "1.5em",
        "Cherry-pick 🍒"
      ),
      br(),
      if v.isCreator then renderCreatorControls(v) else renderWaitingScreen(v),
      div(marginTop := "20px", color := "#666", fontSize := "0.9em")(
        p(i(s"Players connected: ${v.players.mkString(", ")}"))
      )
    )

  def renderCreatorControls(v: LobbyView): Frag =
    val currentRounds = v.configuration.map(_.numRounds).getOrElse(1)
    val currentMethod = v.configuration.map(_.voteMethod).getOrElse(VoteMethod.Borda)
    
    def radioBtn(labelTxt: String, method: VoteMethod) =
      div(marginBottom := "5px")(
        input(
          `type` := "radio", name := "voteMethod", cursor := "pointer",
          if currentMethod == method then checked := true else (),
          onchange := { () => sendEvent(Event.ConfigureGame(currentRounds, method)) }
        ),
        label(marginLeft := "8px", cursor := "pointer", labelTxt)
      )

    div(
      border := "3px solid #3b82f6", padding := "20px", borderRadius := "5px",
      width := "500px", maxWidth := "90%", backgroundColor := "white"
    )(
      h2(color := "#0ea5e9", margin := "0 0 15px 0", "Choose your suffrage method :"),
      div(id := "suffrage-selector")(
        p(fontWeight := "bold", "Select Voting Method:"),
        radioBtn("Borda Count", VoteMethod.Borda),
        radioBtn("Copeland method", VoteMethod.Copeland),
        radioBtn("Kemeny-Young Rule", VoteMethod.Kemeny)
      ),
      hr(borderTop := "1px dashed #ccc", margin := "15px 0"),
      div(display := "flex", justifyContent := "space-between", alignItems := "center")(
        div(
          label(fontWeight := "bold", marginRight := "10px", "Rounds:"),
          select(
            padding := "5px",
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
        button(
          padding := "8px 20px", backgroundColor := "#ddd", border := "1px solid #999",
          borderRadius := "3px", cursor := "pointer", fontWeight := "bold",
          onclick := { () => sendEvent(Event.StartGame) }, "Vote!"
        )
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