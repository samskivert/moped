//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.grammar

import moped._
import moped.code.{CodeConfig, CodeMode}
import moped.util.Errors

import org.treesitter._

/** Extends [[code.CodeMode]] with support for using TreeSitter parsers for code highlighting. Code
  * major modes which intend to use TreeSitter parsers for code highlighting and other purposes
  * should extend this class rather than [[code.CodeMode]].
  */
abstract class SitterCodeMode (env :Env) extends CodeMode(env) {

  /** The TreeSitter language for this mode. */
  def langId :TSLanguage

  /** Used to map tree-sitter node types to Moped buffer styles. */
  def styles :Map[String, Styler] = Map()

  /** Used to style node types that have no entry in [[styles]], e.g. by matching a common prefix
    * shared by a large family of node types. */
  def fallbackStyles :PartialFunction[String, Styler] = PartialFunction.empty

  /** Used to map tree-sitter node types to Moped syntaxes. */
  def syntaxes :Map[String, Syntaxer] = Map()

  /** Maps a node type that may contain a JSDoc-style doc comment (e.g. "comment") to the
    * (tagStyle, codeStyle, paramStyle) used to additionally highlight `@tag` annotations,
    * backtick-delimited code, and `@param`/`@property` names within it. See `Sitter`. */
  def docStylers :Map[String, (String, String, String)] = Map()

  /** Maps a comment node type (e.g. "comment") to the prefix (e.g. "///") that marks comments of
    * that type as doc comments. Matching comments get `docStyle` and the `DocComment` syntax, so
    * that the [[commenter]]'s `docPrefix` is used when filling them and continuing them onto a new
    * line. */
  def docComments :Map[String, String] = Map()

  /** Handles parsing the buffer and applying styles and syntaxes. */
  val sitter = Sitter(
    langId, buffer, styles, syntaxes, docStylers, fallbackStyles,
    docComments.map((tpe, prefix) => tpe -> (prefix, CodeConfig.docStyle))
  ).connect(buffer, disp.didInvoke)

  protected def always (style :String) = (scopes :List[String]) => style

  override def keymap = super.keymap.
    bind("show-scopes", "M-A-p") // TODO: also M-PI?

  @Fn("Displays the TreeSitter node scopes at the point.")
  def showScopes () :Unit = {
    val ss = sitter.scopesAt(view.point())
    val text = if (ss.isEmpty) List("No scopes.") else ss
    view.popup() = Popup.text(text, Popup.UpRight(view.point()))
  }

  @Fn("Refreshes the colorization of the entire buffer.")
  def refaceBuffer () :Unit = sitter.rethinkBuffer()
}
