//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.project

import java.nio.file.{Files, Path, Paths}

import org.eclipse.lsp4j.{Command, CompletionItem, CompletionItemKind, InsertTextFormat}

import moped._

object MoonbitPlugins {

  // newer toolchains write `moon.mod`; older projects have `moon.mod.json`
  val ModFiles = Seq("moon.mod", "moon.mod.json")

  def isModRoot (dir :Path) = ModFiles.exists(f => Files.exists(dir.resolve(f)))

  /** Roots MoonBit projects at the module directory (the one containing `moon.mod`). Packages
    * within a module have their own `moon.pkg` files, but the language server works per-module. */
  @Plugin class MoonbitRootPlugin extends RootPlugin {
    def checkRoot (root :Path) = if (isModRoot(root)) 1 else -1
  }

  @Plugin class MoonbitLangPlugin extends LangPlugin {
    def suffs (root :Project.Root) = Set("mbt")
    def canActivate (root :Project.Root) = isModRoot(root.path)
    def createClient (proj :Project) = Future.success(new MoonbitLangClient(proj, serverCmd))
  }

  // the MoonBit toolchain installs into ~/.moon/bin, which often isn't on the PATH Moped inherits
  // (e.g. when launched from the Finder), and moon-lsp itself runs `moon` to build and check the
  // project, so we put that dir at the front of the server's PATH rather than just calling
  // moon-lsp by absolute path
  private def serverCmd :Seq[String] = {
    val moonBin = Paths.get(System.getProperty("user.home"), ".moon", "bin")
    val path = (moonBin.toString +: sys.env.get("PATH").toSeq).mkString(":")
    Seq("/usr/bin/env", s"PATH=$path", "moon-lsp", "--stdio")
  }
}

class MoonbitLangClient (proj :Project, serverCmd :Seq[String])
    extends LangClient(proj, serverCmd, None) {

  override def name = "MoonBit"

  // moon-lsp tracks edits to open files (for hover, definition, etc.), but references and rename
  // run off a project index that it only refreshes when notified via didChangeWatchedFiles, and
  // that index reads the files from disk; without that notification it stays as it was when the
  // server started, and renames land in the wrong places
  override def indexesSavedFilesOnly = true

  // moon-lsp completes functions and methods with just their name (no snippet, even though we
  // advertise snippet support), but its `detail` is always the signature, e.g. `(key : K) -> V?`,
  // so we use that to turn the completion into a call with a placeholder for each required
  // argument, e.g. `get_or_default(${1:key}, ${2:default})`, which the user can tab through;
  // signature help shows their types too
  override protected def adjustCompletion (item :CompletionItem, buffer :BufferV, end :Loc) = {
    import MoonbitLangClient._
    val isFunc = item.getKind == CompletionItemKind.Method ||
      // top-level functions come back as Value (as do constants, whose detail is just a type)
      item.getKind == CompletionItemKind.Value
    val plain = item.getTextEdit == null && item.getInsertTextFormat != InsertTextFormat.Snippet
    // if we're completing the name of an existing call, it already has its parens
    val callFollows = end.col < buffer.line(end).length && buffer.charAt(end) == '('
    if (isFunc && plain && !callFollows) params(item.getDetail).foreach { ps =>
      val name = Option(item.getInsertText) getOrElse item.getLabel
      val args = ps.filter(isRequired(_, autofilled(item.getDetail)))
      item.setInsertText(callSnippet(name, args))
      if (!args.isEmpty) item.setCommand(
        new Command("Show signature", "editor.action.triggerParameterHints"))
      item.setInsertTextFormat(InsertTextFormat.Snippet)
    }
  }
}

object MoonbitLangClient {

  /** Returns the parameters in the function signature `detail` (e.g. `[T : Show](input : T) ->
    * Unit`, possibly preceded by a `#callsite(autofill(loc))` line), or `None` if `detail` isn't a
    * function signature (e.g. it's just a type, for a constant). */
  def params (detail :String) :Option[Seq[String]] = if (detail == null) None else {
    // skip the attribute line (if any) and the type parameters (if any)
    val sig = detail.substring(detail.indexOf('\n')+1).trim
    // (an unclosed `[` yields 0 here, which then fails the `(` check below)
    val start = if (!sig.startsWith("[")) 0 else closing(sig, 0)+1
    if (start >= sig.length || sig.charAt(start) != '(') None
    else {
      val close = closing(sig, start)
      if (close < 0 || !sig.substring(close+1).trim.startsWith("->")) None
      else Some(splitTop(sig.substring(start+1, close)).map(_.trim).filter(_.nonEmpty))
    }
  }

  /** Returns the names of the parameters that the compiler fills in at the call site, per a
    * `#callsite(autofill(loc, args_loc))` attribute in `detail`. */
  def autofilled (detail :String) :Set[String] = {
    val m = """#callsite\(autofill\(([^)]*)\)\)""".r.findFirstMatchIn(detail)
    m.map(_.group(1).split(",").map(_.trim).toSet) getOrElse Set()
  }

  /** Returns an LSP snippet that calls `name` with the (required) parameters `params`, with a
    * placeholder for each argument (labelled ones as `label=${n:label}`), and the exit after the
    * call. */
  def callSnippet (name :String, params :Seq[String]) :String = {
    val args = params.zipWithIndex.map { (param, ii) =>
      val pname = paramName(param)
      if (pname.endsWith("~")) {
        val label = pname.dropRight(1)
        s"$label=$${${ii+1}:$label}"
      }
      else s"$${${ii+1}:$pname}"
    }
    s"$name(${args.mkString(", ")})$$0"
  }

  // the name part of a parameter (e.g. `key` for `key : K`, `start?` for `start? : Int`)
  private def paramName (param :String) = {
    val colon = param.indexOf(':')
    (if (colon < 0) param else param.substring(0, colon)).trim
  }

  /** Whether the parameter `param` (e.g. `key : K`, `start? : Int`, `loc~ : SourceLoc`) must be
    * supplied by the caller. */
  def isRequired (param :String, autofilled :Set[String]) :Boolean = {
    val name = paramName(param)
    !name.endsWith("?") && !autofilled(name.stripSuffix("~")) &&
      // a labelled parameter with a default (`x~ : Int = 0`) is optional too
      splitTop(param, '=').size == 1
  }

  // returns the index of the bracket that closes the one at `open`, or -1
  private def closing (text :String, open :Int) :Int = {
    var depth = 0 ; var ii = open
    while (ii < text.length) {
      text.charAt(ii) match {
        case '(' | '[' | '{' => depth += 1
        case ')' | ']' | '}' => depth -= 1 ; if (depth == 0) return ii
        case _ =>
      }
      ii += 1
    }
    -1
  }

  // splits `text` on `sep`s that aren't nested inside brackets
  private def splitTop (text :String, sep :Char = ',') :Seq[String] = {
    val parts = Seq.newBuilder[String]
    var depth = 0 ; var start = 0
    for (ii <- 0 until text.length) text.charAt(ii) match {
      case '(' | '[' | '{' => depth += 1
      case ')' | ']' | '}' => depth -= 1
      case c if c == sep && depth == 0 => parts += text.substring(start, ii) ; start = ii+1
      case _ =>
    }
    (parts += text.substring(start)).result()
  }
}
