//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.snippet

import moped._
import moped.code.CodeMode
import moped.util.{Anchor, Close}

/** Inserts [[Template]]s into a buffer and then lets the user fill in their holes: the point moves
  * to the first hole, typing replaces the hole's default text (and updates its mirrors), and
  * [[nextHole]]/[[prevHole]] move between holes, with moving past the last hole leaving the point
  * at the template's exit and deactivating it. Editing outside the active hole also deactivates
  * it. Each [[major.EditingMode]] has one of these (see `EditingMode.snippets`), used both for
  * expanding `.snip` snippets (by `SnippetMode`) and for inserting LSP snippet completions.
  */
class SnippetExpander (env :Env, major :MajorMode) {
  import SnippetExpander._

  private def view = env.view
  private def buffer = env.view.buffer

  /** A primary hole in an inserted template and the locations of its mirrors (if any). */
  case class Hole (loc :Loc, deflen :Int, mirrors :Seq[Loc])

  /** The currently active snippet, if any. */
  private var activeSnip :ActiveSnip = null

  /** Whether a template is active (i.e. the user is filling in its holes). */
  def isActive :Boolean = activeSnip != null

  /** Replaces `[start, end)` with `template` and activates it, moving the point to its first hole,
    * or to its exit if it has no holes. Any previously active template is deactivated. */
  def insert (template :Template, start :Loc, end :Loc) :Unit = {
    deactivate()
    if (end != start) buffer.delete(start, end)
    val tend = buffer.insert(start, template.lines.map(Line.apply))
    def abs (row :Int, col :Int) = if (row == 0) start + (0, col) else Loc(start.row + row, col)
    // group the holes by id, in id order; each group's primary hole is the one with the default
    // text (or the first), and the rest are its mirrors
    val holes = template.holes.groupBy(_.id).toSeq.sortBy(_._1).map { (_, hs) =>
      val main = hs.find(_.len > 0) getOrElse hs.head
      Hole(abs(main.row, main.col), main.len,
           hs.filterNot(_ eq main).map(h => abs(h.row, h.col)))
    }
    val exit = template.exit.map(abs) getOrElse tend
    new ActiveSnip(holes :+ Hole(exit, 0, Seq()), start, tend) // the exit is a faux final hole
  }

  /** Advances to the next hole in the active template, or past its last hole to its exit (which
    * deactivates it). NOOPs if no template is active. */
  def nextHole () :Unit = if (activeSnip != null) activeSnip.nextHole()

  /** Moves to the previous hole in the active template. NOOPs if no template is active, or if the
    * point is already on its first hole. */
  def prevHole () :Unit = if (activeSnip != null) activeSnip.prevHole()

  /** Deactivates the active template, if any. Its text is left as is. */
  def deactivate () :Unit = if (activeSnip != null) {
    activeSnip.deactivate()
    activeSnip = null
  }

  /** An activated snippet plus a bunch of useful metadata. */
  private class ActiveSnip (holes :Seq[Hole], initStart :Loc, initEnd :Loc) {
    val anchors = new Anchor.Set(buffer)

    /** Tracks the start and end of the entire snippet. */
    val region = Anchor.Region(anchors.add(initStart).bindLeft, anchors.add(initEnd))

    /** Tracks the bounds of each hole and mirror in the snippet, and other bits. */
    class ActiveHole (hole :Hole) {
      /** The region that bounds this hole, automatically adjusted for edits. */
      val region = Anchor.Region(anchors.add(hole.loc), anchors.add(hole.loc + (0, hole.deflen)))

      /** Anchor regions for all of this hole's mirrors (start, end). */
      val amirrors = hole.mirrors.map(l => Anchor.Region(anchors.add(l), anchors.add(l)))

      /** Tracks whether this hole still contains its default text. */
      var isDefault = (hole.deflen > 0)

      /** Like [[Region.contains]] except that the loc *at* our end position is considered
        * contained, which is not true for `Region.contains`. This is what we want when deciding
        * whether or not the point is currently "in" this hole. */
      def containsP (loc :Loc) = (region.start <= loc) && (region.end >= loc)

      def init () :Unit = {
        // if we have a default value and mirrors, stuff our default value into our mirrors
        if (isDefault && !amirrors.isEmpty) {
          amirrors foreach { _.bindOut }
          updateMirrors()
          amirrors foreach { _.bindIn }
        }
      }

      def activate () :Unit = {
        // while we're active, our regions bind out (they expand due to edits on their edges)
        region.bindOut
        buffer.addTag(ActiveHoleStyle, region)
        amirrors foreach { _.bindOut }
        amirrors foreach { buffer.addTag(ActiveHoleStyle, _) }
        moveTo()
      }
      def deactivate () :Unit = {
        // while we're inactive, our regions bind in (no expand due to edits on edges)
        region.bindIn
        amirrors foreach { _.bindIn }
        buffer.removeTag(ActiveHoleStyle, region)
        amirrors foreach { buffer.removeTag(ActiveHoleStyle, _) }
      }

      def moveTo () :Unit = {
        if (!containsP(view.point())) {
          view.point() = if (isDefault) region.start else region.end
          // if we're in column zero, automatically indent
          if (view.point().col == 0) afterEdit { ifCode(_.reindentAtPoint()) }
        }
      }

      def updateMirrors () :Unit = {
        val current = buffer.region(region)
        disableOnEdit = true
        try amirrors foreach { mr => buffer.replace(mr, current) }
        finally disableOnEdit = false
      }

      override def toString = s"H:$region:$isDefault"
    }
    val aholes = holes map { new ActiveHole(_) }

    private var ahole :ActiveHole = null
    def activeHole = ahole
    def activeHole_= (hole :ActiveHole) = if (hole != ahole) {
      if (ahole != null) ahole.deactivate()
      ahole = hole
      if (hole != null) hole.activate()
    }

    // used to disable our buffer listener when we're updating mirrors or doing other buffer
    // changes to which we don't want to react
    private var disableOnEdit = false

    // set ourselves as the active snippet
    activeSnip = this
    // fill in the mirrors for all holes with defval+mirrors
    aholes foreach { _.init() }
    // indent our inserted snippet lines
    ifCode { code =>
      // TODO: reindent starting line?
      var loc = region.start.nextStart ; val end = region.end ; while (loc < end) {
        if (buffer.line(loc).length > 0) code.reindent(loc)
        loc = loc.nextStart
      }
    }

    // wire up our buffer listeners and advance to the first hole
    val toClose = Close.bag()
    toClose += buffer.edited `onValue` onEdit
    toClose += view.point `onValue` checkSwitchHole
    toClose += anchors
    activateHole(0) // this will deactivate this snippet if hole 0 is the exit hole

    def deactivate () :Unit = {
      toClose.close()
      activeHole = null
    }

    def nextHole () :Unit = {
      // if the point is before the currently active hole, just move to the active hole
      val ah = activeHole
      if (view.point() < ah.region.start) ah.moveTo()
      else activateHole(aholes.indexOf(activeHole)+1)
    }

    def prevHole () :Unit = {
      val hidx = aholes.indexOf(activeHole)
      if (hidx > 0) activeHole = aholes(hidx-1)
    }

    private def activateHole (hidx :Int) :Unit = {
      if (hidx < aholes.size-1) activeHole = aholes(hidx)
      // if we're on the penultimate hole, then the next hole is the exit and deactivates us
      else {
        val exit = aholes(hidx).region.end
        SnippetExpander.this.deactivate()
        view.point() = exit
        // if the end is inside the snippet, indent
        if (view.point() < region.end) ifCode { _.reindentAtPoint() }
      }
    }

    // if the point moves outside the active hole, look to see if it moved into another hole, and
    // if so, make that hole active; NOTE: we also don't do this check if listening is disabled
    private def checkSwitchHole (loc :Loc) :Unit = if (!activeHole.containsP(loc)) afterEdit {
      if (activeSnip == this) { // make sure we don't come in too late... blah
        val hidx = aholes.indexWhere(_.containsP(loc))
        if (hidx >= 0) activateHole(hidx)
      }
    }

    // ignore edits if we're currently twiddling the buffer programmatically
    private def onEdit (edit :Buffer.Edit) = if (!disableOnEdit) edit match {
      case Buffer.Insert(istart, iend) =>
        // if they edit outside the bounds of the active hole, deactivate the snippet; they
        // better be done because we can't be keeping track of all that craziness
        val ah = activeHole
        if (!ah.containsP(istart)) SnippetExpander.this.deactivate()
        else {
          // tag the insert with the active hole style
          buffer.addTag(ActiveHoleStyle, istart, iend)

          // if this hole currently contains its default value, queue it up to be cleared (we
          // can't clear it immediately because we're processing a buffer edit right now)
          if (ah.isDefault) {
            // replace the whole hole region with this insertion; that will remove the default and
            // replace it with just what was inserted
            ah.isDefault = false
            // trim the default text in the didInvoke hook so that its combined with the current
            // edit for undo purposes; we can't do it now because we're dispatching an edit
            afterEdit {
              // delete any default text from the end of the insert onward
              if (iend != ah.region.end) {
                disableOnEdit = true
                try buffer.delete(iend, ah.region.end)
                finally disableOnEdit = false
              }
              ah.updateMirrors()
            }
          }
          // otherwise, update our mirrors after this edit commits
          else afterEdit { ah.updateMirrors() }
        }

      case Buffer.Delete(dstart, dend, deleted) =>
        // if this delete is not inside a current hole, then deactivate
        if (!aholes.exists(_.containsP(dstart))) SnippetExpander.this.deactivate()
        // otherwise, update our mirrors after this edit commits
        else afterEdit { if (activeSnip == this && activeHole != null) activeHole.updateMirrors() }

      case _ => // don't care about transforms
    }

    override def toString = s"Snip:$region:$aholes"
  }

  // invokes `action` after the current fn is finished dispatching; this is often necessary when we
  // want to change the buffer but we're reacting to a buffer change (it's not legal to change the
  // buffer during that time); using disp.didInvoke means our changes are bundled up with whatever
  // changes were part of the executing fn, which is generally what we want for sensible undo
  private def afterEdit[U] (action : =>U) :Unit = {
    if (env.disp.curFn != null) (env.disp.didInvoke onEmit { action }).once()
    else env.window.exec.runOnUI(action)
  }

  private def ifCode (fn :CodeMode => Unit) :Unit = major match {
    case code :CodeMode => fn(code)
    case _ => // oh well, nada
  }
}

object SnippetExpander {

  /** The style applied to the hole being currently edited (see `snippet.css`). */
  val ActiveHoleStyle = "activeHoleFace"
}
