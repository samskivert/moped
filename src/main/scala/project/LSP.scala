//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.project

import java.net.URI
import java.nio.file.Paths
import java.util.concurrent.CompletableFuture
import org.eclipse.lsp4j._
import org.eclipse.lsp4j.jsonrpc.messages.Either

import moped._
import moped.util.Errors

/** Helpers to make it easier to work with lsp4j types. */
object LSP {

  def textDocItem (uri :String, langId :String, vers :Int, text :String) :TextDocumentItem =
    new TextDocumentItem(uri, langId, vers, text)

  def toStore (uri :String) :Store = toStore(new URI(uri))
  def toStore (uri :URI) :Store = Store(Paths.get(uri))

  def toPos (loc :Loc) = new Position(loc.row, loc.col)

  def fromPos (pos :Position) = Loc.apply(pos.getLine, pos.getCharacter)
  def fromRange (range :Range) = Region(fromPos(range.getStart), fromPos(range.getEnd))
  def toRange (region :Region) :Range = new Range(toPos(region.start), toPos(region.end))

  def toScala[A,B] (either :Either[A, B]) =
    if (either.isLeft) Left(either.getLeft) else Right(either.getRight)

  /** Returns a diagnostic's message as plain text. Since LSP 3.18 a message may be
    * `MarkupContent`, in which case we use its raw (likely markdown) text. */
  def message (diag :Diagnostic) :String = toScala(diag.getMessage) match {
    case Left(text) => text
    case Right(markup) => markup.getValue
  }

  /** Converts a `TextDocumentEdit` edit to a plain `TextEdit`. Since LSP 3.18 these may be
    * `SnippetTextEdit`s, which we flatten to plain text (see [[stripSnippet]]). */
  def toTextEdit (edit :Either[TextEdit, SnippetTextEdit]) :TextEdit = toScala(edit) match {
    case Left(te) => te
    case Right(ste) => new TextEdit(ste.getRange, stripSnippet(ste.getSnippet.getValue)._1)
  }

  // converts LSP snippet syntax (tabstops `$1`/`${1:default}`/`${1|a,b|}`, escapes `\$`/`\}`/`\\`)
  // into plain text, using each placeholder's default text if present; we don't support
  // interactive tab-stop cycling, just landing the point at a sensible spot afterward (the first
  // tabstop's position, or the end of the text if there were none)
  def stripSnippet (text :String) :(String, Int) = {
    val out = new StringBuilder
    var firstTabstop = -1
    var ii = 0
    val n = text.length
    while (ii < n) {
      val c = text.charAt(ii)
      if (c == '\\' && ii+1 < n) { out.append(text.charAt(ii+1)) ; ii += 2 }
      else if (c == '$' && ii+1 < n) {
        ii += 1
        if (text.charAt(ii) == '{') {
          val close = text.indexOf('}', ii)
          val (body, next) =
            if (close < 0) (text.substring(ii+1), n) else (text.substring(ii+1, close), close+1)
          ii = next
          val colon = body.indexOf(':') ; val pipe = body.indexOf('|')
          val default =
            if (colon >= 0) body.substring(colon+1)
            else if (pipe >= 0) body.substring(pipe+1, body.lastIndexOf('|'))
            else ""
          if (firstTabstop < 0) firstTabstop = out.length
          out.append(default)
        } else {
          val start = ii
          while (ii < n && Character.isDigit(text.charAt(ii))) ii += 1
          if (ii == start) out.append('$') // lone '$', not followed by a digit or '{'; keep it literal
          else if (firstTabstop < 0) firstTabstop = out.length
        }
      } else { out.append(c) ; ii += 1 }
    }
    (out.toString, if (firstTabstop >= 0) firstTabstop else out.length)
  }

  // maps a file extension to its standard LSP "language identifier" (see the LSP spec's "Text
  // Document Item" section); most servers are lenient and just warn/correct when handed the bare
  // extension instead (e.g. "ts" instead of "typescript"), but there's no reason not to send the
  // right thing when we know it
  private val langIds = Map(
    "ts" -> "typescript", "tsx" -> "typescriptreact",
    "js" -> "javascript", "jsx" -> "javascriptreact", "mjs" -> "javascript", "cjs" -> "javascript",
    "json" -> "json", "jsonc" -> "jsonc",
    "py" -> "python",
    "rb" -> "ruby",
    "rs" -> "rust",
    "go" -> "go",
    "c" -> "c", "h" -> "c",
    "cpp" -> "cpp", "cc" -> "cpp", "cxx" -> "cpp", "hpp" -> "cpp", "hh" -> "cpp",
    "cs" -> "csharp",
    "php" -> "php",
    "html" -> "html", "htm" -> "html",
    "css" -> "css", "scss" -> "scss", "less" -> "less",
    "md" -> "markdown", "markdown" -> "markdown",
    "sh" -> "shellscript", "bash" -> "shellscript", "zsh" -> "shellscript",
    "yaml" -> "yaml", "yml" -> "yaml",
    "xml" -> "xml",
    "sql" -> "sql",
    "mbt" -> "moonbit",
    "kt" -> "kotlin", "kts" -> "kotlin",
    "clj" -> "clojure", "cljs" -> "clojurescript",
    "ex" -> "elixir", "exs" -> "elixir",
    "erl" -> "erlang",
    "hs" -> "haskell",
    "pl" -> "perl",
    "toml" -> "toml",
    "vue" -> "vue",
    "svelte" -> "svelte",
  )

  def langId (uri :String) :String = {
    val ext = uri.substring(uri.lastIndexOf(".")+1).toLowerCase
    langIds.getOrElse(ext, ext)
  }

  def docId (buffer :Buffer) = buffer.state.get[TextDocumentIdentifier] getOrElse {
    throw Errors.feedback("No TextDocumentIdentifier. Buffer not saved to a file?")
  }

  def toTDPP (buffer :Buffer, pos :Loc) = new TextDocumentPositionParams(docId(buffer), toPos(pos))

  def adapt[T] (res :CompletableFuture[T], exec :Executor) :Future[T] = {
    val promise = exec.uiPromise[T]
    res.handle[Unit]((result, error) => {
      if (error != null) promise.fail(error)
      else promise.succeed(result)
    })
    promise
  }
}
