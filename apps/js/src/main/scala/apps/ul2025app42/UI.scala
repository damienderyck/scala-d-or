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
 * 
 * @param userId The ID of the current user.
 * @param sendMessage A function to send messages to the server.
 * @param mountTarget The target element to mount the UI to.
 */
class UIInstance(userId: UserId, sendMessage: ujson.Value => Unit, mountTarget: Target)
  extends WebClientAppInstance[Event, View](userId, sendMessage, mountTarget):

  override val wire = apps.ul2025app42.Wire

  private var currentRanking: List[Movie] = List.empty
  private var currentComments: Map[String, String] = Map.empty
  private var lastRoundSeen: Int = -1
  private var errorMessage: Option[String] = None
  private var defaultConfigSent: Boolean = false

  private def brandHeader: Frag =
    div(cls := "brand-header")("Scala d'or")
    
  /**
   * Main render dispatch.
   * Directs the view to the appropriate rendering method based on the server state.
   * 
   * @param userId The ID of the current user.
   * @param view The current view to render.
   * 
   * @return The rendered UI as a Frag.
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
   * 
   * @param v The current LobbyView to render.
   * 
   * @return The rendered Lobby view as a Frag.
   */
  def renderLobby(v: LobbyView): Frag =
    div(cls := "container lobby-container")(
      div(cls := "header-wrapper")(brandHeader),
      if v.isCreator then renderCreatorControls(v) else renderWaitingScreen(v),
      div(cls := "players-list")(
        p(i(s"Players connected: ${v.players.mkString(", ")}"))
      )
    )

  /**
   * Renders the configuration controls for the game creator.
   * Handles sending the configuration events (Rounds, Method, Start).
   * 
   * @param v The current LobbyView to render.
   * 
   * @return The rendered configuration controls as a Frag.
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

    def methodControl(labelTxt: String, method: VoteMethod) =
      val isSelected = currentMethod == method
      div(cls := "control-item")(
        button(
          cls := s"control-btn ${if isSelected then "selected" else ""}",
          onclick := { () => sendEvent(Event.ConfigureGame(currentRounds, method)) },
          labelTxt
        ),
        a(
          cls := "wiki-link",
          href := infoLinks.getOrElse(method, "#"),
          target := "_blank", rel := "noopener noreferrer",
          "Wiki Info ↗"
        )
      )

    def roundControl(count: Int) =
      val isSelected = currentRounds == count
      val labelTxt = if count == 1 then "1 Round" else s"$count Rounds"
      div(cls := "control-item")(
        button(
          cls := s"control-btn ${if isSelected then "selected" else ""}",
          onclick := { () => sendEvent(Event.ConfigureGame(count, currentMethod)) },
          labelTxt
        )
      )

    div(cls := "config-card")(
      h2(cls := "config-title", "Game Configuration"),
      
      div(marginBottom := "30px")(
        p(cls := "config-label", "1. Select Voting Method:"),
        div(cls := "control-row")(
          methodControl("Borda Count", VoteMethod.Borda),
          methodControl("Copeland", VoteMethod.Copeland),
          methodControl("Kemeny-Young", VoteMethod.Kemeny)
        )
      ),
      
      div(marginBottom := "25px")(
        p(cls := "config-label", "2. Select Number of Round(s):"),
        div(cls := "control-row")(
          roundControl(1),
          roundControl(2),
          roundControl(3)
        )
      ),

      button(
        cls := "start-btn",
        onclick := { () => sendEvent(Event.StartGame) }, 
        "START GAME"
      )
    )

  /**
   * Renders the waiting screen for non-creator players.
   * 
   * @param v The current LobbyView to render.
   * 
   * @return The rendered waiting screen as a Frag.
   */
  def renderWaitingScreen(v: LobbyView): Frag =
    div(
      if v.waitingForCreator then p(i("Waiting for host..."))
      else div(
        p(b("Configured!")),
        ul(li(s"Rounds: ${v.configuration.map(_.numRounds).getOrElse("?")}"), li(s"Method: ${v.configuration.map(_.voteMethod).getOrElse("?")}")),
        p(cls := "ready-text", "Ready to start")
      )
    )

  /**
   * Renders the Ranking view (voting interface).
   * Automatically resets local state (selections) when a new round begins.
   * 
   * @param v The current RankingView to render.
   * 
   * @return The rendered Ranking view as a Frag.
   */
  def renderRanking(v: RankingView): Frag =
    if v.roundNumber != lastRoundSeen then
      currentRanking = List.empty
      currentComments = Map.empty
      lastRoundSeen = v.roundNumber

    div(cls := "container")(

      if v.hasSubmitted then
        div(cls := "submitted-msg")(
          brandHeader,
          img(cls := "submitted-gif", src := "https://media1.giphy.com/media/v1.Y2lkPTc5MGI3NjExZ2I3ZHh5Z3hyMnNxMTkwY25sd28wY3Qzd2gxdnZwdjAzYTNpbTV1MCZlcD12MV9pbnRlcm5hbF9naWZfYnlfaWQmY3Q9Zw/QBd2kLB5qDmysEXre9/giphy.gif"),
          p("✅ Vote Submitted! Waiting for others..."))
      else 
        renderInteractiveVoting(v)
    )

  /**
   * Renders the interactive movie ranking grid.
   * Manages click handlers, selection logic, and comments.
   * 
   * @param v The current RankingView to render.
   * 
   * @return The rendered interactive movie ranking grid as a Frag.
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

    div(id := "voting-interface", cls := "voting-container")(
      // Header and Instructions
      div(cls := "header-wrapper")(brandHeader),
      h3(marginBottom := "5px", s"Click Posters to Rank Your Top $maxSelectable"),

      h4(cls := "round-header")(
        if v.isFinalRound then 
           span(cls := "final-round-badge", "FINAL ROUND")
        else 
           span(fontWeight := "bold", s"Round ${v.roundNumber}"), 
           
        span(id := "selection-count", s" — Selected: ${currentRanking.size}/$maxSelectable") 
      ),

      // Movie Grid
      div(
        cls := "movie-grid"
      )(
        for movie <- v.movies yield
          val rankIndex = currentRanking.indexWhere(_.id == movie.id)
          val isRanked = rankIndex >= 0
          div(cls := "movie-container")(
            div(
              id := s"poster-card-${movie.id}",
              cls := s"poster-card ${if isRanked || currentRanking.size < maxSelectable then "" else "dimmed"}",
              onclick := { () => onMovieClick(movie) } // Selection handler
            )(
              div(
                id := s"rank-badge-${movie.id}",
                cls := s"rank-badge ${if isRanked then "visible" else ""}",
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

      div(cls := "error-area")( 
        // Error Message Area
        p(
          id := "error-message",
          cls := s"error-msg ${if errorMessage.isDefined then "visible" else ""}",
          errorMessage.getOrElse("")
        )
      ),

      div(cls := "action-buttons")( 
        // Action Buttons
        button(
          cls := "reset-btn",
          onclick := { () => onReset() }, "Reset Ranks"
        ),
        button(
          id := "submit-btn",
          cls := s"submit-btn ${if currentRanking.size == maxSelectable then "ready" else ""}",
          onclick := { () => checkAndSubmit() },
          "Submit Ranking"
        )
      )
    )

  /**
   * Manually updates specific DOM elements (selection count, button color, badges) 
   * to provide instant feedback without a full Scalatags re-render.
   * 
   * @param v The current RankingView to render.
   */
  def refreshUI(v: RankingView): Unit =
    val max = Math.min(5, v.movies.size)
    def $(id: String) = Option(dom.document.getElementById(id)).map(_.asInstanceOf[dom.html.Element])
    
    // Update counter, button color, error message.
    $("selection-count").foreach(_.textContent = s" — Selected: ${currentRanking.size}/$max")
    
    $("submit-btn").foreach { el =>
      val hasClass = el.classList.contains("ready")
      val shouldHaveClass = currentRanking.size == max
      if hasClass && !shouldHaveClass then el.classList.remove("ready")
      else if !hasClass && shouldHaveClass then el.classList.add("ready")
    }

    $("error-message").foreach { el =>
      val hasClass = el.classList.contains("visible")
      val shouldHaveClass = errorMessage.isDefined
      if hasClass && !shouldHaveClass then el.classList.remove("visible")
      else if !hasClass && shouldHaveClass then el.classList.add("visible")
      
      el.textContent = errorMessage.getOrElse("")
    }
    
    // Update individual poster badges and opacity.
    for movie <- v.movies do
      val rank = currentRanking.indexWhere(_.id == movie.id)
      $(s"rank-badge-${movie.id}").foreach { el =>
        val hasClass = el.classList.contains("visible")
        val shouldHaveClass = rank >= 0
        if hasClass && !shouldHaveClass then el.classList.remove("visible")
        else if !hasClass && shouldHaveClass then el.classList.add("visible")
        
        el.textContent = if rank >= 0 then (rank + 1).toString else ""
      }
      $(s"poster-card-${movie.id}").foreach { el =>
        val hasClass = el.classList.contains("dimmed")
        val shouldHaveClass = !(rank >= 0 || currentRanking.size < max)
        if hasClass && !shouldHaveClass then el.classList.remove("dimmed")
        else if !hasClass && shouldHaveClass then el.classList.add("dimmed")
      }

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
   * 
   * @param v The current RoundResultsView to render.
   * 
   * @return The rendered results for an intermediate round as a Frag.
   */
  def renderRoundResults(v: RoundResultsView): Frag =
    // Collect all comments related to the round winner
    val winnerComments: Seq[(UserId, String)] = v.allVotes.toSeq.flatMap { case (uId, vote) =>
      vote.comments.flatMap { commentsMap =>
        commentsMap.find(_._1.id == v.winner.id).map(_._2)
      }.filter(_.nonEmpty).map(c => (uId, c))
    }
    div(cls := "results-container")(
      div(cls := "header-wrapper")(brandHeader),
      h2(color := "black", s"Round ${v.roundNumber} Winner: ${v.winner.title}"),
      div(cls := "results-flex")(
        img(cls := "winner-poster", src := v.winner.posterUrl),
        if winnerComments.nonEmpty then
          div(cls := "comments-section")(
            h4(cls := "comments-title", "Comments about this movie:"),
            for (uId, comment) <- winnerComments yield
              div(cls := "comment-item")(
                span(cls := "comment-user", s"$uId: "),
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
   * 
   * @param v The current FinalResultsView to render.
   * 
   * @return The rendered final results screen as a Frag.
   */
  def renderFinalResults(v: FinalResultsView): Frag =
    // Collect comments related to the ultimate winner
    val winnerComments: Seq[(UserId, String)] = v.finalRoundVotes.toSeq.flatMap { case (uId, vote) =>
      vote.comments.flatMap { commentsMap =>
        commentsMap.find(_._1.id == v.ultimateWinner.id).map(_._2)
      }.filter(_.nonEmpty).map(c => (uId, c))
    }
    div(cls := "final-results")(
      brandHeader,
      h1("FINAL WINNER"),
      // Embed YouTube video trailer
      iframe(
        cls := "trailer-frame",
        src := v.ultimateWinner.videoUrl,
        title := "YouTube video player",
        attr("allow") := "accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share",
        attr("referrerpolicy") := "strict-origin-when-cross-origin",
        attr("allowfullscreen") := ""
      ),
      // Winner Movie Details (poster and text info)
      div(cls := "details-card")(
        img(cls := "details-poster", src := v.ultimateWinner.posterUrl),
        div(cls := "details-info")(
          h2(color := "black", v.ultimateWinner.title),
          p(b("Director: "), v.ultimateWinner.director),
          p(b("Year: "), v.ultimateWinner.year.toString),
          if v.ultimateWinner.actors.nonEmpty then p(b("Actors: "), v.ultimateWinner.actors.mkString(", "), ", ...") else "",
          p(b("Synopsis: "), v.ultimateWinner.synopsis)
        )
      ),
      // Display comments if available
      if winnerComments.nonEmpty then
        div(cls := "final-comments")(
          h3(cls := "comments-title", "Comments about the winner:"),
          for (uId, comment) <- winnerComments yield
            div(cls := "comment-item")(
              span(cls := "comment-user", s"$uId: "),
              span(comment)
            )
        )
      else
        span()
    )

  override def css: String = super.css + """
    .brand-header {
      background-color: #b69b58;
      color: white;
      width: 100%;
      padding: 15px 10px;
      text-align: center;
      font-weight: bold;
      font-size: 1.5em;
      border-radius: 8px;
    }
    .lobby-container {
      display: flex;
      flex-direction: column;
      align-items: center;
    }
    .header-wrapper {
      margin-bottom: 20px;
      width: 100%;
    }
    .players-list {
      margin-top: 20px;
      color: #666;
      font-size: 0.9em;
    }
    .config-card {
      border: 1px solid #ddd;
      padding: 25px;
      border-radius: 8px;
      width: 100%;
      background-color: white;
      box-shadow: 0 4px 12px rgba(0,0,0,0.1);
    }
    .config-title {
      margin: 0 0 20px 0;
      color: #333;
      text-align: center;
    }
    .config-label {
      font-weight: bold;
      margin-bottom: 10px;
      color: #555;
    }
    .control-row {
      display: flex;
      justify-content: space-between;
    }
    .control-item {
      display: flex;
      flex-direction: column;
      align-items: center;
      flex-grow: 1;
      margin: 0 5px;
    }
    .control-btn {
      padding: 10px;
      width: 100%;
      background-color: white;
      color: #333;
      border: 1px solid #ccc;
      border-radius: 5px;
      cursor: pointer;
      font-weight: bold;
      transition: all 0.2s ease;
    }
    .control-btn.selected {
      background-color: #b69b58;
      color: white;
      border: 2px solid #b69b58;
    }
    .wiki-link {
      margin-top: 5px;
      font-size: 0.75em;
      color: #888;
      text-decoration: underline;
    }
    .start-btn {
      width: 100%;
      padding: 12px;
      background-color: #333;
      color: white;
      border: none;
      border-radius: 5px;
      cursor: pointer;
      font-weight: bold;
      font-size: 1.2em;
      letter-spacing: 1px;
      transition: background-color 0.2s;
    }
    .start-btn:hover {
      background-color: #000;
    }
    .ready-text {
      color: blue;
    }
    .submitted-msg {
      text-align: center;
      color: green;
    }
    .submitted-gif {
      width: 576px;
      margin-top: 20px;
      border-radius: 8px;
    }
    .voting-container {
      text-align: center;
    }
    .round-header {
      color: #555;
      margin-top: 0px;
      font-weight: normal;
    }
    .final-round-badge {
      font-weight: bold;
      color: red;
      margin-right: 5px;
    }
    .movie-grid {
      width: 100%;
      display: flex;
      flex-direction: row;
      flex-wrap: wrap;
      justify-content: center;
      gap: 15px;
      margin-top: 20px;
    }
    .poster-card {
      position: relative;
      width: 182px;
      height: 273px;
      border-radius: 8px;
      transition: transform 0.2s ease;
      cursor: pointer;
    }
    .poster-card.dimmed {
      opacity: 0.5;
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
    .rank-badge {
      position: absolute;
      top: -10px;
      right: -10px;
      width: 30px;
      height: 30px;
      background-color: #b69b58;
      color: white;
      border-radius: 50%;
      display: none;
      justify-content: center;
      align-items: center;
      font-weight: bold;
      z-index: 10;
    }
    .rank-badge.visible {
      display: flex;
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
    .error-area {
      height: 20px;
      margin-bottom: 10px;
    }
    .error-msg {
      color: #b69b58;
      font-weight: bold;
      margin: 0;
      display: none;
    }
    .error-msg.visible {
      display: block;
    }
    .action-buttons {
      text-align: center;
    }
    .reset-btn {
      width: 182px;
      padding: 10px 20px;
      background-color: white;
      border: 1px solid #ccc;
      cursor: pointer;
      margin-right: 15px;
      border-radius: 5px;
    }
    .submit-btn {
      width: 182px;
      padding: 10px 20px;
      background-color: #ccc;
      color: white;
      border: none;
      border-radius: 5px;
      font-weight: bold;
      cursor: pointer;
    }
    .submit-btn.ready {
      background-color: #b69b58;
    }
    /* Results */
    .results-container {
      text-align: center;
    }
    .results-flex {
      display: flex;
      align-items: flex-start;
      justify-content: center;
      margin-top: 20px;
    }
    .winner-poster {
      width: 273px;
      height: 409.5px;
      border-radius: 8px;
      box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
      flex-shrink: 0;
      margin-right: 30px;
    }
    .comments-section {
      padding: 15px;
      background-color: #f9f9f9;
      border-radius: 8px;
      width: 273px;
      height: 409.5px;
      border: 1px solid #ddd;
    }
    .comments-title {
      color: #555;
      margin-bottom: 10px;
      margin-top: 0px;
    }
    .comment-item {
      text-align: left;
      padding: 8px 12px;
      margin-bottom: 8px;
      background-color: white;
      border-radius: 5px;
      border: 1px solid #ddd;
    }
    .comment-user {
      font-weight: bold;
      color: #b69b58;
    }
    .final-results {
      text-align: center;
      display: flex;
      flex-direction: column;
      align-items: center;
    }
    .trailer-frame {
      border-radius: 8px;
      width: 100%;
      height: 324px;
      border: none;
    }
    .details-card {
      text-align: left;
      max-width: 100%;
      margin: 20px auto;
      padding: 20px;
      border: 1px solid #ddd;
      border-radius: 8px;
      background-color: #f9f9f9;
      display: flex;
      align-items: center;
      box-shadow: 0 4px 12px rgba(0,0,0,0.1);
    }
    .details-poster {
      height: 300px;
      flex-shrink: 0;
      border-radius: 8px;
      box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
    }
    .details-info {
      margin-left: 20px;
    }
    .final-comments {
      padding: 15px;
      background-color: #f9f9f9;
      border-radius: 8px;
      max-width: 600px;
      width: 100%;
      border: 1px solid #ddd;
    }
  """