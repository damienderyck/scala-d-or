package apps.ul2025app42

import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import scalatags.JsDom.all.*
import scalatags.JsDom.tags2
import org.scalajs.dom
import scala.scalajs.js.annotation.JSExportTopLevel

/**
 * Entry point for the client-side UI application.
 * Exports the main initialization logic to JavaScript.
 */
@JSExportTopLevel("ul2025app42_html")
object UI extends WSClientApp:
  def appId: String = "ul2025app42"
  def uiId: String = "html"

  def init(userId: UserId, sendMessage: ujson.Value => Unit, mountTarget: Target): ClientAppInstance =
    new UIInstance(userId, sendMessage, mountTarget)

/**
 * Manages client-side state and renders the Scalatags UI.
 * Handles the logic for Lobby, Ranking, and Result views.
 */
class UIInstance(userId: UserId, sendMessage: ujson.Value => Unit, mountTarget: Target)
  extends WebClientAppInstance[Event, View](userId, sendMessage, mountTarget):

  override val wire = apps.ul2025app42.Wire

  //Local client state for interactive ranking
  private var currentRanking: List[Movie] = List.empty
  private var currentComments: Map[String, String] = Map.empty
  private var lastRoundSeen: Int = -1
  private var errorMessage: Option[String] = None
  private var defaultConfigSent: Boolean = false

  // Inline CSS styles for movie poster cards and interaction.
  private val posterStyles: Frag =
    tags2.style(raw(
      """
      .poster-card {
        position: relative;
        width: 182px;
        height: 273px;
        border-radius: 8px;
        transition: transform 0.2s ease;
      }
      .poster-visual {
        width: 100%;
        height: 100%;
        position: relative;
        border-radius: 8px;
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
        width: 182px;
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
    
  /**
   * Main render dispatch.
   * Directs the view to the appropriate rendering method based on the server state.
   */
  override def render(userId: UserId, view: View): Frag =
    view match
      case v: LobbyView        => renderLobby(v)
      case v: RankingView      => renderRanking(v)
      case v: RoundResultsView => renderRoundResults(v)
      case v: FinalResultsView => renderFinalResults(v)

  /**
   * Renders the Lobby view.
   * Displays the list of connected players and allows the creator to configure the game.
   */
  def renderLobby(v: LobbyView): Frag =
    div(cls := "container", display := "flex", flexDirection := "column", alignItems := "center")(
      div(brandHeader, marginBottom := "20px", width := "100%"),
      if v.isCreator then renderCreatorControls(v) else renderWaitingScreen(v),
      div(marginTop := "20px", color := "#666", fontSize := "0.9em")(
        p(i(s"Players connected: ${v.players.mkString(", ")}"))
      )
    )

  /**
   * Renders the configuration controls for the game creator.
   * Handles sending the configuration events (Rounds, Method, Start).
   */
  def renderCreatorControls(v: LobbyView): Frag =
    val defaultRounds = 2
    val defaultMethod = VoteMethod.Borda
    val currentRounds = v.configuration.map(_.numRounds).getOrElse(defaultRounds)
    val currentMethod = v.configuration.map(_.voteMethod).getOrElse(defaultMethod)

    // Send default config if none is set yet (optimistic configuration).
    if v.configuration.isEmpty && !defaultConfigSent then
      sendEvent(Event.ConfigureGame(defaultRounds, defaultMethod))
      defaultConfigSent = true

    val infoLinks: Map[VoteMethod, String] = Map(
      VoteMethod.Borda -> "https://en.wikipedia.org/wiki/Borda_count",
      VoteMethod.Copeland -> "https://en.wikipedia.org/wiki/Copeland%27s_method",
      VoteMethod.Kemeny -> "https://en.wikipedia.org/wiki/Kemeny%E2%80%93Young_method"
    )

    def btnStyle(isSelected: Boolean) = Seq(
      padding := "10px",
      width := "100%",
      backgroundColor := (if isSelected then "#b69b58" else "white"),
      color := (if isSelected then "white" else "#333"),
      border := (if isSelected then "2px solid #b69b58" else "1px solid #ccc"),
      borderRadius := "5px",
      cursor := "pointer",
      fontWeight := "bold",
      transition := "all 0.2s ease"
    )

    def methodControl(labelTxt: String, method: VoteMethod) =
      val isSelected = currentMethod == method
      div(
        display := "flex", flexDirection := "column", alignItems := "center",
        flexGrow := "1", margin := "0 5px"
      )(
        button(
          btnStyle(isSelected),
          onclick := { () => sendEvent(Event.ConfigureGame(currentRounds, method)) },
          labelTxt
        ),
        a(
          href := infoLinks.getOrElse(method, "#"),
          target := "_blank", rel := "noopener noreferrer",
          marginTop := "5px", fontSize := "0.75em", color := "#888", textDecoration := "underline",
          "Wiki Info ↗"
        )
      )

    def roundControl(count: Int) =
      val isSelected = currentRounds == count
      val labelTxt = if count == 1 then "1 Round" else s"$count Rounds"
      div(
        flexGrow := "1", margin := "0 5px"
      )(
        button(
          btnStyle(isSelected),
          onclick := { () => sendEvent(Event.ConfigureGame(count, currentMethod)) },
          labelTxt
        )
      )

    div(
      border := "1px solid #ddd", padding := "25px", borderRadius := "8px",
      width := "100%", backgroundColor := "white",
      boxShadow := "0 4px 12px rgba(0,0,0,0.1)"
    )(
      h2(margin := "0 0 20px 0", color := "#333", textAlign := "center", "Game Configuration"),
      
      div(marginBottom := "30px")(
        p(fontWeight := "bold", marginBottom := "10px", color := "#555", "1. Select Voting Method:"),
        div(display := "flex", justifyContent := "space-between")(
          methodControl("Borda Count", VoteMethod.Borda),
          methodControl("Copeland", VoteMethod.Copeland),
          methodControl("Kemeny-Young", VoteMethod.Kemeny)
        )
      ),
      
      div(marginBottom := "25px")(
        p(fontWeight := "bold", marginBottom := "10px", color := "#555", "2. Select Number of Round(s):"),
        div(display := "flex", justifyContent := "space-between")(
          roundControl(1),
          roundControl(2),
          roundControl(3)
        )
      ),

      button(
        width := "100%",
        padding := "12px", 
        backgroundColor := "#333", 
        color := "white",
        border := "none",
        borderRadius := "5px", 
        cursor := "pointer", 
        fontWeight := "bold",
        fontSize := "1.2em",
        letterSpacing := "1px",
        transition := "background-color 0.2s",
        onmouseover := { (e: dom.Event) => e.target.asInstanceOf[dom.html.Button].style.backgroundColor = "#000" },
        onmouseout := { (e: dom.Event) => e.target.asInstanceOf[dom.html.Button].style.backgroundColor = "#333" },
        onclick := { () => sendEvent(Event.StartGame) }, 
        "START GAME"
      )
    )

  /**
   * Renders the waiting screen for non-creator players.
   */
  def renderWaitingScreen(v: LobbyView): Frag =
    div(
      if v.waitingForCreator then p(i("Waiting for host..."))
      else div(
        p(b("Configured!")),
        ul(li(s"Rounds: ${v.configuration.map(_.numRounds).getOrElse("?")}"), li(s"Method: ${v.configuration.map(_.voteMethod).getOrElse("?")}")),
        p(color := "blue", "Ready to start")
      )
    )

  /**
   * Renders the Ranking view (voting interface).
   * Automatically resets local state (selections) when a new round begins.
   */
  def renderRanking(v: RankingView): Frag =
    if v.roundNumber != lastRoundSeen then
      currentRanking = List.empty
      currentComments = Map.empty
      lastRoundSeen = v.roundNumber

    div(cls := "container")(
      posterStyles,
      if v.hasSubmitted then
        div(textAlign := "center", color := "green")(
          brandHeader,
          img(src := "https://media1.giphy.com/media/v1.Y2lkPTc5MGI3NjExZ2I3ZHh5Z3hyMnNxMTkwY25sd28wY3Qzd2gxdnZwdjAzYTNpbTV1MCZlcD12MV9pbnRlcm5hbF9naWZfYnlfaWQmY3Q9Zw/QBd2kLB5qDmysEXre9/giphy.gif", width := "576px", marginTop := "20px", borderRadius := "8px"),
          p("✅ Vote Submitted! Waiting for others..."))
      else 
        renderInteractiveVoting(v)
    )

  /**
   * Renders the interactive movie ranking grid.
   * Manages click handlers, selection logic, and comments.
   */
  def renderInteractiveVoting(v: RankingView): Frag =
    lastMovies = v.movies
    val maxSelectable = Math.min(5, v.movies.size)

    // Handler for clicking a movie poster (select/deselect).
    def onMovieClick(movie: Movie): Unit =
      if currentRanking.exists(_.id == movie.id) then
        errorMessage = None
        currentRanking = currentRanking.filterNot(_.id == movie.id)
        refreshUI(v)
      else if currentRanking.size < maxSelectable then
        errorMessage = None 
        currentRanking = currentRanking :+ movie
        refreshUI(v)

    // Handler for resetting all selections.
    def onReset(): Unit =
      currentRanking = List.empty
      currentComments = Map.empty
      errorMessage = None
      refreshUI(v)

    // Handler for submitting the vote (checks validation first).
    def checkAndSubmit(): Unit =
      if currentRanking.size == maxSelectable then
        errorMessage = None
        refreshUI(v)
        submitVote()
      else
        errorMessage = Some(s"You must select ${maxSelectable} movies! (Currently: ${currentRanking.size})")
        refreshUI(v)

    div(id := "voting-interface", textAlign := "center")(
      // Header and Instructions
      div(marginBottom := "20px")(brandHeader),
      h3(marginBottom := "5px", s"Click Posters to Rank Your Top $maxSelectable"),

      h4(color := "#555", marginTop := "0px", fontWeight := "normal")(
        if v.isFinalRound then 
           span(fontWeight := "bold", color := "red", marginRight := "5px", "FINAL ROUND")
        else 
           span(fontWeight := "bold", s"Round ${v.roundNumber}"), 
           
        span(id := "selection-count", s" — Selected: ${currentRanking.size}/$maxSelectable") 
      ),

      // Movie Grid
      div(
        style := "width: 100%; display: flex; flex-direction: row; flex-wrap: wrap; justify-content: center; gap: 15px; margin-top: 20px"
      )(
        for movie <- v.movies yield
          val rankIndex = currentRanking.indexWhere(_.id == movie.id)
          val isRanked = rankIndex >= 0
          div(cls := "movie-container")(
            div(
              id := s"poster-card-${movie.id}",
              cls := "poster-card",
              cursor := "pointer",
              onclick := { () => onMovieClick(movie) }, // Selection handler
              // Rank Badge and Poster/Overlay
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

      div(height := "20px", marginBottom := "10px")( 
        // Error Message Area
        p(
          id := "error-message",
          color := "#b69b58", 
          fontWeight := "bold", 
          margin := "0",
          display := (if errorMessage.isDefined then "block" else "none"),
          errorMessage.getOrElse("")
        )
      ),

      div(style := "text-align: center;")( 
        // Action Buttons
        button(
          style := "width: 182px; padding: 10px 20px; background-color: white; border: 1px solid #ccc; cursor: pointer; margin-right: 15px; border-radius: 5px;",
          onclick := { () => onReset() }, "Reset Ranks"
        ),
        button(
          id := "submit-btn",
          style := s"width: 182px; padding: 10px 20px; background-color: ${if currentRanking.size == maxSelectable then "#b69b58" else "#ccc"}; color: white; border: none; border-radius: 5px; font-weight: bold; cursor: pointer;",
          onclick := { () => checkAndSubmit() },
          "Submit Ranking"
        )
      )
    )

  /**
   * Manually updates specific DOM elements (selection count, button color, badges) 
   * to provide instant feedback without a full Scalatags re-render.
   */
  def refreshUI(v: RankingView): Unit =
    val max = Math.min(5, v.movies.size)
    def $(id: String) = Option(dom.document.getElementById(id)).map(_.asInstanceOf[dom.html.Element])
    
    // Update counter, button color, error message.
    $("selection-count").foreach(_.textContent = s" — Selected: ${currentRanking.size}/$max")
    $("submit-btn").foreach(_.style.backgroundColor = if currentRanking.size == max then "#b69b58" else "#ccc")
    $("error-message").foreach { el =>
      el.style.display = if errorMessage.isDefined then "block" else "none"
      el.textContent = errorMessage.getOrElse("")
    }
    
    // Update individual poster badges and opacity.
    for movie <- v.movies do
      val rank = currentRanking.indexWhere(_.id == movie.id)
      $(s"rank-badge-${movie.id}").foreach { el =>
        el.style.display = if rank >= 0 then "flex" else "none"
        el.textContent = if rank >= 0 then (rank + 1).toString else ""
      }
      $(s"poster-card-${movie.id}").foreach(_.style.opacity = if rank >= 0 || currentRanking.size < max then "1" else "0.5")

  private var lastMovies: Seq[Movie] = Seq.empty

  /**
   * Validates and submits the current ranking and comments to the server.
   */
  def submitVote(): Unit =
    dom.console.log("Sending vote")
    try
      // Create Map[Movie, Rank] for the ranking
      val rankingMap: Map[Movie, Int] = currentRanking.zipWithIndex.map { case (m, i) => m -> (i + 1) }.toMap
      // Filter and map non-empty comments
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

  /**
   * Renders the results for an intermediate round.
   */
  def renderRoundResults(v: RoundResultsView): Frag =
    // Collect all comments related to the round winner
    val winnerComments: Seq[(UserId, String)] = v.allVotes.toSeq.flatMap { case (uId, vote) =>
      vote.comments.flatMap { commentsMap =>
        commentsMap.find(_._1.id == v.winner.id).map(_._2)
      }.filter(_.nonEmpty).map(c => (uId, c))
    }
    div(textAlign := "center")(
      div(marginBottom := "20px")(brandHeader),
      h2(color := "black", s"Round ${v.roundNumber} Winner: ${v.winner.title}"),
      div(display := "flex", alignItems := "flex-start", justifyContent := "center", marginTop := "20px")(
        img(src := v.winner.posterUrl, width := "273px", height := "409.5px", borderRadius := "8px", boxShadow := "0 4px 8px rgba(0, 0, 0, 0.2)", flexShrink := "0", marginTop := "0px", marginRight := "30px"),
        if winnerComments.nonEmpty then
          div(
            padding := "15px",
            backgroundColor := "#f9f9f9",
            borderRadius := "8px",
            width := "273px",
            height := "409.5px",
            border := "1px solid #ddd"
          )(
            h4(color := "#555", marginBottom := "10px", marginTop := "0px", "Comments about this movie:"),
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
      ),
      p(marginTop := "40px", "Next round coming...")
    )

  /**
   * Renders the final results screen, featuring the ultimate winner's details and trailer.
   */
  def renderFinalResults(v: FinalResultsView): Frag =
    // Collect comments related to the ultimate winner
    val winnerComments: Seq[(UserId, String)] = v.finalRoundVotes.toSeq.flatMap { case (uId, vote) =>
      vote.comments.flatMap { commentsMap =>
        commentsMap.find(_._1.id == v.ultimateWinner.id).map(_._2)
      }.filter(_.nonEmpty).map(c => (uId, c))
    }
    div(textAlign := "center", style := "display: flex; flex-direction: column; align-items: center;")(
      brandHeader,
      h1("FINAL WINNER"),
      // Embed YouTube video trailer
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
      // Winner Movie Details (poster and text info)
      div(
        textAlign := "left",
        maxWidth := "100%",
        margin := "20px auto",
        padding := "20px",
        border := "1px solid #ddd",
        borderRadius := "8px",
        backgroundColor := "#f9f9f9",
        boxShadow := "0 4px 12px rgba(0,0,0,0.1)",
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
      // Display comments if available
      if winnerComments.nonEmpty then
        div(
          padding := "15px",
          backgroundColor := "#f9f9f9",
          borderRadius := "8px",
          maxWidth := "600px",
          width := "100%",
          border := "1px solid #ddd",
        )(
          h3(color := "black", marginTop := "0px", marginBottom := "10px", "Comments about the winner:"),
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