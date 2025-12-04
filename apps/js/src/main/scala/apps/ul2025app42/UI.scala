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

  // Local state for the interactive voting phase
  private var currentRanking: List[Movie] = List.empty
  private var currentComments: Map[String, String] = Map.empty
  private var lastRoundSeen: Int = -1

  override def render(userId: UserId, view: View): Frag =
    div(" ")