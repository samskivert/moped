//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.project

import java.nio.file.{Path, Files}
import com.google.gson.{Gson, JsonElement}
import org.eclipse.lsp4j.{ExecuteCommandParams, Location}
import org.eclipse.lsp4j.jsonrpc.services.JsonNotification

import moped._

object ScalaPlugins {

  @Plugin class SbtRootPlugin extends RootPlugin.File("build.sbt")

  @Plugin class ScalaLangPlugin extends LangPlugin {
    def suffs (root :Project.Root) = Set("scala")
    def canActivate (root :Project.Root) = Files.exists(root.path.resolve(".bloop"))
    def createClient (proj :Project) = Future.success(
      new ScalaLangClient(proj, serverCmd(proj.root.path)))
  }

  private def serverCmd (root :Path) :Seq[String] = {
    // `metals` is a Coursier launcher script, which only passes `-J`-prefixed args to the JVM
    // (anything else is passed to Metals as a program argument, which it ignores); enabling the
    // HTTP server stops Metals prompting about it at startup (it's needed for e.g. Metals Doctor)
    Seq("metals", "-J-Dmetals.http=on")
  }
}

class ScalaLangClient (proj :Project, serverCmd :Seq[String])
    extends LangClient(proj, serverCmd, None) {

  override def name = "Scala"

  private val gson = new Gson()

  // Metals-specific initialization option (see docs/integrations/new-editor.md): by default
  // (false) any file affected by a rename that isn't already open as a buffer is excluded from
  // the returned WorkspaceEdit entirely and instead rewritten *directly on disk* by Metals itself
  // (RenameProvider.scala's changeClosedFiles/awaitingSave), bypassing our client - and thus
  // renameElement's multi-file confirm/save logic - completely. Opting in makes Metals include
  // every affected file in the response instead, regardless of whether it's already open.
  override def initializationOptions :Object = {
    val opts = new java.util.HashMap[String, Object]()
    opts.put("openFilesOnRenameProvider", java.lang.Boolean.TRUE)
    opts
  }

  // Metals protocol extension (no LSP-standard equivalent): rather than returning a location as
  // the result of workspace/executeCommand, commands like goto-super-method (used by
  // LangMode.visitSuper) resolve asynchronously and then push the navigation back at us via this
  // notification instead (see "metals-goto-location" in Metals' ClientCommands.scala); any other
  // client command we don't implement is ignored
  @JsonNotification("metals/executeClientCommand")
  def executeClientCommand (params :ExecuteCommandParams) :Unit = params.getCommand match {
    case "metals-goto-location" =>
      val loc = gson.fromJson(params.getArguments.get(0).asInstanceOf[JsonElement], classOf[Location])
      // this notification arrives on lsp4j's JSON-RPC message-processing thread, not the FX
      // application thread, so any buffer/view mutation (which visit() does) must be redispatched
      exec.runOnUI {
        proj.pspace.wspace.windows.headOption.foreach(w => visit(proj, loc).apply(w))
      }
    case _ => // ignore other client commands we don't support
  }

  // Metals protocol extension: pings the client with status-bar-style text (build/compile
  // progress, indexing, doctor warnings, etc.); we don't have a persistent status bar slot to
  // dedicate to it, so we just route non-blank text through the same transient status channel
  // `messages` already feeds (see ProjectSpace.langClientFor, which wires `messages` to
  // `project.emitStatus`), ignoring the show/hide/tooltip/command bookkeeping that a real status
  // bar item would need
  @JsonNotification("metals/status")
  def metalsStatus (params :MetalsStatusParams) :Unit = {
    val hidden = params.hide != null && params.hide.booleanValue
    if (!hidden && params.text != null && !params.text.isBlank) exec.runOnUI {
      messages.emit(params.text)
    }
  }

  // Metals pulls its own settings (a whole user-configurable schema: sbt/gradle/mill script
  // paths, excluded packages, etc.) via workspace/configuration under the single section "metals"
  // (see UserConfigurationSync.scala); any field we don't mention here just keeps Metals' own
  // default (see UserConfiguration.scala), so we only need to call out settings we actually want
  // to change from their default.
  override protected def configurationValue (section :String, scopeUri :Option[String]) :Object =
    if (section != "metals") super.configurationValue(section, scopeUri)
    else {
      val cfg = new java.util.HashMap[String, Object]()
      // super-method-lenses-enabled defaults to false; flipping it on makes Metals surface an
      // "implements/overrides Foo.bar" code lens above overriding methods, which our existing
      // code lens cache/modeline/invoke-lens machinery picks up automatically, complementing
      // visit-super's direct goto-super-method command with a discoverable in-buffer affordance
      cfg.put("superMethodLensesEnabled", java.lang.Boolean.TRUE)
      cfg
    }
}

// see MetalsLanguageClient.metalsStatus in Metals' own sources for the full parameter shape; we
// only bother modeling the fields metalsStatus (above) actually reads
class MetalsStatusParams (
  val text :String = null,
  val show :java.lang.Boolean = null,
  val hide :java.lang.Boolean = null,
)
