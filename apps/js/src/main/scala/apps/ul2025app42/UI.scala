package apps.ul2025app42

import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import scalatags.JsDom.all.*
import scalatags.JsDom.tags2
import org.scalajs.dom
import scala.scalajs.js.annotation.JSExportTopLevel

@JSExportTopLevel("ul2025app42_html")
object UI extends WSClientApp:
  def appId: String = "ul2025app42"
  def uiId: String = "html"
  def init(userId: UserId, sendMessage: ujson.Value => Unit, mountTarget: Target): ClientAppInstance =
    new UIInstance(userId, sendMessage, mountTarget)

class UIInstance(userId: UserId, sendMessage: ujson.Value => Unit, mountTarget: Target)
  extends WebClientAppInstance[Event, View](userId, sendMessage, mountTarget):

  override val wire = apps.ul2025app42.Wire
  private var currentRanking: List[Movie] = List.empty
  private var currentComments: Map[String, String] = Map.empty
  private var lastRoundSeen: Int = -1
  private var errorMessage: Option[String] = None
  private var defaultConfigSent: Boolean = false
  private val posterStyles: Frag =
    tags2.style(raw(
      """
      .poster-card {
        position: relative;
        width: 130px;
        height: 200px;
        border-radius: 8px;
        transition: transform 0.2s ease;
      }
      .poster-visual {
        width: 100%;
        height: 100%;
        position: relative;
        border-radius: 4px;
        overflow: hidden;
        box-shadow: 0 4px 8px rgba(0,0,0,0.2);
      }
      .poster-img {
        width: 100%;
        height: 100%;
        object-fit: cover;
        transition: filter 0.2s ease;
      }
      .poster-card:hover .poster-img {
        filter: blur(2px) brightness(0.35);
      }
      .poster-overlay {
        position: absolute;
        inset: 0;
        background: rgba(0,0,0,0.7);
        color: #fff;
        display: flex;
        flex-direction: column;
        justify-content: center;
        align-items: center;
        opacity: 0;
        transition: opacity 0.2s ease;
        padding: 10px;
        text-align: center;
      }
      .poster-card:hover .poster-overlay {
        opacity: 1;
      }
      .poster-overlay h4 {
        margin: 0 0 6px 0;
        font-size: 1em;
      }
      .poster-overlay p {
        margin: 2px 0;
        font-size: 0.85em;
      }
      .comment-box {
        width: 100%;
        margin-top: 8px;
        padding: 6px;
        border: 1px solid #ccc;
        border-radius: 4px;
        font-size: 0.8em;
        resize: none;
        box-sizing: border-box;
      }
      .comment-box:focus {
        outline: none;
        border-color: #b69b58;
      }
      .movie-container {
        display: flex;
        flex-direction: column;
        align-items: center;
        width: 130px;
      }
      """
    ))

  private def brandHeader: Frag =
    div(
      backgroundColor := "#b69b58",
      color := "white",
      width := "100%",
      padding := "15px 10px",
      textAlign := "center",
      fontWeight := "bold",
      fontSize := "1.5em",
      borderRadius := "8px"
    )("Scala d'or")

  override def render(userId: UserId, view: View): Frag =
    view match
      case v: LobbyView        => renderLobby(v)
      case v: RankingView      => renderRanking(v)
      case v: RoundResultsView => renderRoundResults(v)
      case v: FinalResultsView => renderFinalResults(v)

  def renderLobby(v: LobbyView): Frag =
    div(cls := "container", display := "flex", flexDirection := "column", alignItems := "center")(
      div(brandHeader, marginBottom := "20px", width := "100%"),
      if v.isCreator then renderCreatorControls(v) else renderWaitingScreen(v),
      div(marginTop := "20px", color := "#666", fontSize := "0.9em")(
        p(i(s"Players connected: ${v.players.mkString(", ")}"))
      )
    )

  def renderCreatorControls(v: LobbyView): Frag =
    val defaultRounds = 2
    val defaultMethod = VoteMethod.Borda
    val currentRounds = v.configuration.map(_.numRounds).getOrElse(defaultRounds)
    val currentMethod = v.configuration.map(_.voteMethod).getOrElse(defaultMethod)

    if v.configuration.isEmpty && !defaultConfigSent then
      sendEvent(Event.ConfigureGame(defaultRounds, defaultMethod))
      defaultConfigSent = true

    val infoLinks: Map[VoteMethod, String] = Map(
      VoteMethod.Borda -> "https://en.wikipedia.org/wiki/Borda_count",
      VoteMethod.Copeland -> "https://en.wikipedia.org/wiki/Copeland%27s_method",
      VoteMethod.Kemeny -> "https://en.wikipedia.org/wiki/Kemeny_method"
    )
    
    def radioBtn(labelTxt: String, method: VoteMethod) =
      val infoUrl = infoLinks.getOrElse(method, "#")
      div(marginBottom := "5px")(
        input(
          `type` := "radio", name := "voteMethod", cursor := "pointer",
          if currentMethod == method then checked := true else (),
          onchange := { () => sendEvent(Event.ConfigureGame(currentRounds, method)) }
        ),
        label(marginLeft := "8px", cursor := "pointer", labelTxt),
        a(
          href := infoUrl,
          target := "_blank",
          rel := "noopener noreferrer",
          title := s"Learn more about $labelTxt",
          marginLeft := "6px",
          color := "#0ea5e9",
          fontWeight := "bold",
          textDecoration := "none",
          "(i)"
        )
      )

    div(
      border := "1px solid #ddd", padding := "20px", borderRadius := "5px",
      width := "500px", maxWidth := "90%", backgroundColor := "white"
    )(
      h2(margin := "0 0 15px 0", color := "black", "Choose your suffrage method :"),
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
      posterStyles,
      if v.hasSubmitted then 
        div(textAlign := "center", color := "green", marginTop := "50px")(h1("✅"), p("Vote Submitted! Waiting for others..."))
      else 
        renderInteractiveVoting(v)
    )

  def renderInteractiveVoting(v: RankingView): Frag =
    lastMovies = v.movies
    val maxSelectable = Math.min(5, v.movies.size)

    def onMovieClick(movie: Movie): Unit =
      if currentRanking.exists(_.id == movie.id) then
        errorMessage = None
        currentRanking = currentRanking.filterNot(_.id == movie.id)
        refreshUI(v)
      else if currentRanking.size < maxSelectable then
        errorMessage = None 
        currentRanking = currentRanking :+ movie
        refreshUI(v)

    def onReset(): Unit =
      currentRanking = List.empty
      currentComments = Map.empty
      errorMessage = None
      refreshUI(v)

    def checkAndSubmit(): Unit =
      if currentRanking.size == maxSelectable then
        errorMessage = None
        refreshUI(v)
        submitVote()
      else
        errorMessage = Some(s"You must select ${maxSelectable} movies! (Currently: ${currentRanking.size})")
        refreshUI(v)

    div(id := "voting-interface", textAlign := "center")(
      div(marginBottom := "20px")(brandHeader),
      h3(marginBottom := "5px", "Click Posters to Rank Your Top 5"),

      h4(color := "#555", marginTop := "0px", fontWeight := "normal")(
        span(fontWeight := "bold", s"Round ${v.roundNumber}"), 
        span(id := "selection-count", s" — Selected: ${currentRanking.size}/$maxSelectable") 
      ),

      div(
        style := "width: 100%; display: flex; flex-direction: row; flex-wrap: wrap; justify-content: center; gap: 16px; margin-top: 20px;"
      )(
        for movie <- v.movies yield
          val rankIndex = currentRanking.indexWhere(_.id == movie.id)
          val isRanked = rankIndex >= 0
          div(cls := "movie-container", margin := "8px")(
            div(
              id := s"poster-card-${movie.id}",
              cls := "poster-card",
              cursor := "pointer",
              onclick := { () => onMovieClick(movie) },
              opacity := (if isRanked || currentRanking.size < maxSelectable then "1" else "0.5")
            )(
              div(
                id := s"rank-badge-${movie.id}",
                style := s"position: absolute; top: -10px; right: -10px; width: 30px; height: 30px; background-color: #b69b58; color: white; border-radius: 50%; display: ${if isRanked then "flex" else "none"}; justify-content: center; align-items: center; font-weight: bold; z-index: 10;",
                if isRanked then (rankIndex + 1).toString else ""
              ),
              div(cls := "poster-visual")(
                img(cls := "poster-img", src := movie.posterUrl),
                div(cls := "poster-overlay")(
                  h4(movie.title),
                  p(b("Director: "), movie.director),
                  p(b("Year: "), movie.year.toString)
                )
              )
            ),
            textarea(
              cls := "comment-box",
              placeholder := "Add a comment...",
              rows := 2,
              currentComments.getOrElse(movie.id, ""),
              onclick := { (e: dom.Event) => e.stopPropagation() },
              oninput := { (e: dom.Event) =>
                val txt = e.target.asInstanceOf[dom.html.TextArea].value
                currentComments = currentComments.updated(movie.id, txt)
              }
            )
          )
      ),

      br(),
      div(height := "20px", marginBottom := "10px")( 
        p(
          id := "error-message",
          color := "#b69b58", 
          fontWeight := "bold", 
          margin := "0",
          display := (if errorMessage.isDefined then "block" else "none"),
          errorMessage.getOrElse("")
        )
      ),

      div(style := "margin-top: 10px; text-align: center;")( 
        button(
          style := "padding: 10px 20px; background-color: white; border: 1px solid #ccc; cursor: pointer; margin-right: 10px; border-radius: 5px;",
          onclick := { () => onReset() }, "Reset Ranks"
        ),
        button(
          id := "submit-btn",
          style := s"padding: 10px 20px; background-color: ${if currentRanking.size == maxSelectable then "#b69b58" else "#ccc"}; color: white; border: none; border-radius: 5px; font-weight: bold; cursor: pointer;",
          onclick := { () => checkAndSubmit() },
          "Submit Ranking"
        )
      )
    )

  def refreshUI(v: RankingView): Unit =
    val max = Math.min(5, v.movies.size)
    def $(id: String) = Option(dom.document.getElementById(id)).map(_.asInstanceOf[dom.html.Element])
    
    $("selection-count").foreach(_.textContent = s" — Selected: ${currentRanking.size}/$max")
    $("submit-btn").foreach(_.style.backgroundColor = if currentRanking.size == max then "#b69b58" else "#ccc")
    $("error-message").foreach { el =>
      el.style.display = if errorMessage.isDefined then "block" else "none"
      el.textContent = errorMessage.getOrElse("")
    }
    
    for movie <- v.movies do
      val rank = currentRanking.indexWhere(_.id == movie.id)
      $(s"rank-badge-${movie.id}").foreach { el =>
        el.style.display = if rank >= 0 then "flex" else "none"
        el.textContent = if rank >= 0 then (rank + 1).toString else ""
      }
      $(s"poster-card-${movie.id}").foreach(_.style.opacity = if rank >= 0 || currentRanking.size < max then "1" else "0.5")

  private var lastMovies: Seq[Movie] = Seq.empty

  def submitVote(): Unit =
    dom.console.log("Sending vote")
    try
      val rankingMap: Map[Movie, Int] = currentRanking.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
      val commentsMap: Map[Movie, String] = currentComments.flatMap { case (movieId, txt) =>
        if txt.trim.nonEmpty then lastMovies.find(_.id == movieId).map(m => m -> txt)
        else None
      }.toMap
      val commentsPayload = if commentsMap.isEmpty then None else Some(commentsMap)

      sendEvent(Event.SubmitRanking(rankingMap, commentsPayload))

    catch
      case e: Throwable =>
        dom.console.error("CRITICAL ERROR: " + e.getMessage)
        e.printStackTrace()

  def renderRoundResults(v: RoundResultsView): Frag =
    val winnerComments: Seq[(UserId, String)] = v.allVotes.toSeq.flatMap { case (uId, vote) =>
      vote.comments.flatMap { commentsMap =>
        commentsMap.find(_._1.id == v.winner.id).map(_._2)
      }.filter(_.nonEmpty).map(c => (uId, c))
    }
    div(textAlign := "center")(
      div(marginBottom := "20px")(brandHeader),
      h2(color := "black", s"Round ${v.roundNumber} Winner: ${v.winner.title}"),
      img(src := v.winner.posterUrl, width := "70%", borderRadius := "8px", boxShadow := "0 4px 8px rgba(0, 0, 0, 0.2)"),
      if winnerComments.nonEmpty then
        div(
          marginTop := "20px",
          padding := "15px",
          backgroundColor := "#f9f9f9",
          borderRadius := "8px",
          maxWidth := "600px",
          marginLeft := "auto",
          marginRight := "auto"
        )(
          h3(color := "#555", marginBottom := "10px", "Comments about this movie:"),
          for (uId, comment) <- winnerComments yield
            div(
              textAlign := "left",
              padding := "8px 12px",
              marginBottom := "8px",
              backgroundColor := "white",
              borderRadius := "5px",
              border := "1px solid #ddd"
            )(
              span(fontWeight := "bold", color := "#b69b58", s"$uId: "),
              span(comment)
            )
        )
      else
        span(),
      p(marginTop := "20px", "Next round coming...")
    )

  def renderFinalResults(v: FinalResultsView): Frag =
    val winnerComments: Seq[(UserId, String)] = v.finalRoundVotes.toSeq.flatMap { case (uId, vote) =>
      vote.comments.flatMap { commentsMap =>
        commentsMap.find(_._1.id == v.ultimateWinner.id).map(_._2)
      }.filter(_.nonEmpty).map(c => (uId, c))
    }
    div(textAlign := "center", style := "display: flex; flex-direction: column; align-items: center;")(
      brandHeader,
      h1("FINAL WINNER"),
      iframe(
        borderRadius := "8px",
        width := "100%",
        height := "324px",
        src := v.ultimateWinner.videoUrl,
        border := "none",
        title := "YouTube video player",
        attr("allow") := "accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share",
        attr("referrerpolicy") := "strict-origin-when-cross-origin",
        attr("allowfullscreen") := ""
      ),
      div(
        textAlign := "left",
        maxWidth := "100%",
        margin := "20px auto",
        padding := "20px",
        border := "1px solid #ddd",
        borderRadius := "8px",
        backgroundColor := "#f9f9f9",
        display := "flex",
        alignItems := "center"
      )(
        img(src := v.ultimateWinner.posterUrl, height := "300px", flexShrink := "0", borderRadius := "8px", boxShadow := "0 4px 8px rgba(0, 0, 0, 0.2)"),
        div(marginLeft := "20px")(
          h2(color := "black", v.ultimateWinner.title),
          p(b("Director: "), v.ultimateWinner.director),
          p(b("Year: "), v.ultimateWinner.year.toString),
          if v.ultimateWinner.actors.nonEmpty then p(b("Actors: "), v.ultimateWinner.actors.mkString(", "), ", ...") else "",
          p(b("Synopsis: "), v.ultimateWinner.synopsis)
        )
      ),
      if winnerComments.nonEmpty then
        div(
          marginTop := "20px",
          padding := "15px",
          backgroundColor := "#f9f9f9",
          borderRadius := "8px",
          maxWidth := "600px",
          width := "100%"
        )(
          h3(color := "#555", marginBottom := "10px", "Comments about the winner:"),
          for (uId, comment) <- winnerComments yield
            div(
              textAlign := "left",
              padding := "8px 12px",
              marginBottom := "8px",
              backgroundColor := "white",
              borderRadius := "5px",
              border := "1px solid #ddd"
            )(
              span(fontWeight := "bold", color := "#b69b58", s"$uId: "),
              span(comment)
            )
        )
      else
        span()
    )