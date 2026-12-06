//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.snippet

import java.nio.file.Files
import java.util.HashSet
import moped._
import moped.code.CodeMode
import moped.major.EditingMode

@Minor(name="snippet", tags=Array("text", "code"),
       desc="Provides support for insertion and population of text/code snippets.")
class SnippetMode (env :Env, major :MajorMode) extends MinorMode(env) {
  private val snipsvc = env.msvc.service[SnippetService]

  override def keymap = super.keymap.
    bind("expand-or-next-snippet", "TAB").
    bind("prev-snippet", "S-TAB");

  case class Trigger (m :Matcher, trig :String, snip :Snippet)
  lazy val trigs :Seq[Trigger] = {
    val bb = Seq.newBuilder[Trigger]
    val seenTrigs = new HashSet[String]()
    for (snip <- snipsvc.resolveSnippets(major.name, env.configScope) ; trig <- snip.triggers) {
      // if we've already seen a trigger, don't add it when we see it again later; our snippet
      // sources are returned in order of precedence, so we want the first one we see
      if (seenTrigs.add(trig)) bb += Trigger(Matcher.exact(trig), trig, snip)
    }
    bb.result().sortBy(-_.trig.length) // sort by longest to shortest trigger
  }

  /** The major mode's snippet expander, which inserts snippets and manages tabbing between their
    * holes (it's shared with the major mode's own uses, e.g. LSP snippet completions). */
  private val expander :Option[SnippetExpander] = major match {
    case em :EditingMode => Some(em.snippets)
    case _ => None
  }
  private def reqExpander = expander getOrElse abort("Snippets require an editing mode.")
  private def isActive = expander.exists(_.isActive)

  // whether a code completion popup is showing, in which case TAB belongs to it
  private def completing = major match {
    case code :CodeMode => code.activeComp != null
    case _ => false
  }

  @Fn("""If there is no active snippet, attemps to expand the snippet at the point.
         If there is an active snippet, advances to the next hole in the snippet.""")
  def expandOrNextSnippet () :Boolean =
    if (completing) false
    else if (isActive) { reqExpander.nextHole() ; true }
    else expandSnippet()

  @Fn("Expands the snippet at the point, if any.")
  def expandSnippet () :Boolean = expander.isDefined && {
    // TODO: make this more efficient?
    // (build trie from reversed trigger strings, match backward char by char)
    val p = view.point() ; val pcol = p.col ; val line = buffer.line(p)
    val iter = trigs.iterator ; while (iter.hasNext) {
      val t = iter.next() ; val tlen = t.trig.length ; val tcol = pcol-tlen
      if ((tlen <= pcol) && line.matches(t.m, tcol) && t.snip.canActivate(line, tcol, pcol)) {
        startSnippet(t.snip, p.atCol(tcol), p)
        return true
      }
    }
    false
  }

  @Fn("""Moves to the next hole in the active snippet. If the point is currently on the last
         hole, it will be moved to the snippet's "exit" and the snippet will be deactivated.""")
  def nextSnippet () :Unit =
    if (isActive) reqExpander.nextHole() else abort("No active snippet.")

  @Fn("""Moves to the previous hole in the active snippet.
         NOOPs if the point is already on the first hole in the snippet.""")
  def prevSnippet () :Boolean = if (completing || !isActive) false else {
    reqExpander.prevHole()
    true
  }

  @Fn("""Deactivates the active snippet.""")
  def deactivateSnippet () :Unit = expander.foreach(_.deactivate())

  @Fn("Visits a snippets definition file.")
  def editSnippets () :Unit = {
    window.mini.read("Mode:", major.name, snippetNameHistory, Completer.none) onSuccess { name =>
      val scopes = env.configScope.toList ; val comp = Completer.from(scopes)(_.name)
      window.mini.read("Scope:", scopes.head.name, configScopeHistory, comp) onSuccess { scope =>
        val file = scope.root.resolve("Snippets").resolve(s"$name.snip")
        val view = frame.visit(wspace.openBuffer(Store(file)))
        // if this snippets file doesn't exist, insert some boilerplate
        if (!Files.exists(file)) view.buffer.append(
          Seq(s"# $name snippets",
              "#",
              "# Use M-x insert-stock-snippets to populate this buffer with defaults.",
              "# Use M-x describe-mode to read more about the .snip format.",
              "", "").map(Line.apply))
      }
    }
  }

  @Fn("Displays the template and other info for a particular snippet.")
  def describeSnippet () :Unit = {
    val comp = Completer.from(trigs)(_.trig)
    window.mini.read("Trigger:", "", snippetTriggerHistory, comp) onSuccess { trig =>
      val snip = trig.snip
      val info = Seq(s"Name: ${snip.name}",
                     s"Triggers: ${snip.triggers.mkString(" ")}") ++ snip.template
      // TODO: syntaxes, line constraints
      view.popup() = Popup.text(info, Popup.UpRight(view.point()))
    }
  }

  private def startSnippet (snip :Snippet, start :Loc, pos :Loc) :Unit =
    // replaces the trigger with the snippet's text
    reqExpander.insert(snip.toTemplate, start, pos)

  private def configScopeHistory = wspace.historyRing("config-scope")
  private def snippetNameHistory = wspace.historyRing("snippet-name")
  private def snippetTriggerHistory = wspace.historyRing("snippet-trigger")
}
