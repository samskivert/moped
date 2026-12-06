//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.code

import moped._
import moped.major.EditingMode
import moped.util.{Chars, Errors}

object CodeConfig extends Config.Defs {

  @Var("The number of characters to indent when in a nested scope.")
  val indentWidth = key(4)

  @Var("Enables debug logging for indentation logic.")
  val debugIndent = key(false)

  @Var("""Whether to automatically insert a close bracket when an open bracket is typed at
          the end of a line. See `electric-open-bracket` for details.""")
  val autoCloseBracket = key(true)

  @Var("""When enabled, inserting a (single or double) quote will insert a matching close quote
          and position the point between the quotes. See `electric-quote` for more details.""")
  val autoCloseQuote = key(true)

  @Var("""Whether to auto expand a block when enter is pressed between a pair of open and close
          brackets (`{}`). Expansion means properly indenting the close bracket on the next line
          and then inserting a blank line between the open and close bracket and positioning the
          point properly indented on that line.""")
  val autoExpandBlock = key(true)

  /** The CSS style applied to `builtin` syntax. */
  val builtinStyle = "codeBuiltinFace"
  /** The CSS style applied to `preprocessor` syntax. */
  val preprocessorStyle = "codePreprocessorFace"
  /** The CSS style applied to `comment` syntax. */
  val commentStyle = "codeCommentFace"
  /** The CSS style applied to `constant` syntax. */
  val constantStyle = "codeConstantFace"
  /** The CSS style applied to `doc` syntax. */
  val docStyle = "codeDocFace"
  /** The CSS style applied to `keyword` syntax. */
  val keywordStyle = "codeKeywordFace"
  /** The CSS style applied to `string` syntax. */
  val stringStyle = "codeStringFace"
  /** The CSS style applied to `module` syntax. */
  val moduleStyle = "codeModuleFace"
  /** The CSS style applied to `type` syntax. */
  val typeStyle = "codeTypeFace"
  /** The CSS style applied to `function` syntax. */
  val functionStyle = "codeFunctionFace"
  /** The CSS style applied to `variable` syntax. */
  val variableStyle = "codeVariableFace"
  /** The CSS style applied to `invalid` syntax. */
  val invalidStyle = "codeInvalidFace"
  /** The CSS style applied to markup (e.g. JSX/HTML) tag names. */
  val markupTagStyle = "codeMarkupTagFace"
  /** The CSS style applied to markup (e.g. JSX/HTML) attribute names. */
  val markupAttributeStyle = "codeMarkupAttributeFace"

  /** The CSS style applied to the current block delimiters. */
  val blockDelimStyle = "blockDelimFace"
  /** The CSS style applied to the current block delimiters when mismatched. */
  val blockErrorStyle = "blockErrorFace"

  /** The CSS style applied to the active completion choice. */
  val activeChoiceStyle = "activeChoiceFace"
}

/** A base class for major modes which edit program code. */
abstract class CodeMode (env :Env) extends EditingMode(env) {
  import CodeConfig._
  import Chars._

  override def configDefs = CodeConfig :: super.configDefs
  override def stylesheets = stylesheetURL("/code.css") :: super.stylesheets
  override def keymap = super.keymap.
    bind("reindent-or-complete", "TAB").
    bind("previous-completion",  "S-TAB").
    bind("cancel-complete",      "C-g").

    bind("electric-newline",       "ENTER", "S-ENTER").
    bind("electric-open-bracket",  "{", "(", "[").
    bind("electric-close-bracket", "}", ")", "]").
    bind("electric-quote",         "\"", "'").

    bind("previous-bracket", "S-C-,").
    bind("next-bracket",     "S-C-.").
    bind("bounce-bracket",   "S-C-/").

    bind("indent-region",    "C-M-\\").
    bind("comment-region",   "C-c C-c").
    bind("uncomment-region", "C-c C-u"). // TODO: prefix args?
    bind("quote-region",     "C-c C-q").

    bind("show-syntax", "M-A-s");

  /** Handles indentation for this buffer. */
  lazy val indenter :Indenter = createIndenter()
  protected def createIndenter () = new Indenter(config)

  /** A helper class for dealing with comments. */
  val commenter :Commenter

  /** Used to complete code. */
  def completer :CodeCompleter = CodeCompleter.completerFor(window.workspace, buffer)

  /** Indicates the current block, if any. Updated when bracket is inserted or the point moves. */
  val curBlock = OptValue[Block]()
  /** A helper that tracks blocks throughout the buffer. */
  val blocker = new Blocker(buffer, openBrackets, closeBrackets)

  /** Enumerates the open brackets that will be matched when tracking blocks. */
  def openBrackets = "{(["
  /** Enumerates the close brackets that will be matched when tracking blocks.
    * These must match the order of [[openBrackets]] exactly. */
  def closeBrackets = "})]"

  /** The character used by [[quoteRegion]]. */
  def quoteChar = '"'

  /** The line separator used by [[quoteRegion]]. */
  def quotedLineSeparator = ","

  // as the point moves around...
  view.point onValue { p =>
    curBlock() = blocker(p) // track the active block
    checkClearActiveComp()  // maybe clear the active completion
  }

  // as the active block changes, highlight the delimiters
  curBlock onChange { (nb, ob) =>
    ob.map { b =>
      buffer.removeStyle(blockDelimStyle, b.start, b.start.nextC)
      if (b.isValid) buffer.removeStyle(blockDelimStyle, b.end, b.end.nextC)
      else buffer.removeStyle(blockErrorStyle, b.start, b.start.nextC)
    }
    nb.map { b =>
      buffer.addStyle(blockDelimStyle, b.start, b.start.nextC)
      if (b.isValid) buffer.addStyle(blockDelimStyle, b.end, b.end.nextC)
      else buffer.addStyle(blockErrorStyle, b.start, b.start.nextC)
    }
  }

  /** Computes the indentation for the line at `row`. */
  def computeIndent (row :Int) :Int = indenter(buffer, row)

  /** Computes the indentation for the line at `pos` and adjusts its indentation to match. If the
    * point is in the whitespace at the start of the indented line, it will be moved to the first
    * non-whitespace character in the line, otherwise it will be shifted along with the line to
    * retain its relative position in the line.
    *
    * @param indentBlanks whether blank lines will have whitespace added to their start up to their
    * computed indentation. This is true as one generally wants that if the user is interactively
    * requesting indentation on the current line, but if one is bulk indenting a region, then its
    * preferable not to introduce whitespace on blank lines.
    *
    * @return true if the line's indentation was changed, or if we advanced the point to the first
    * non-whitespace character on the line (i.e. did something meaningful).
    */
  def reindent (pos :Loc, indentBlanks :Boolean = true) :Boolean = {
    val indent = computeIndent(pos.row)
    var acted = false
    if (indent >= 0 && (indentBlanks || buffer.line(pos).length > 0)) {
      // shift the line, if needed
      val delta = indent - Indenter.readIndent(buffer, pos)
      if (delta > 0) buffer.insert(pos.atCol(0), Line(" " * delta))
      else if (delta < 0) buffer.delete(pos.atCol(0), -delta)
      // make a note of whether we changed anything
      acted = (delta != 0)
      // if the point is now in the whitespace preceding the indent, move it to line-start
      val p = view.point()
      if (p.row == pos.row && p.col < indent) {
        view.point() = Loc(p.row, indent)
        acted = true
      }
    } else if (indent < 0) window.emitStatus(
      s"Indenter has lost the plot [pos=$pos, indent=$indent]. Ignoring.")
    acted
  }

  import CodeCompleter._
  class ActiveComp (val comp :Completion) {
    // the current refined choices
    var choices = refined

    var activeIndex = 0
    def active = choices(activeIndex)

    // the number of rows in the completion list popup (so details can be placed below it)
    private var compsRows = 0
    val compsOptPop :OptValue[Popup] = view.addPopup({
      // we might end up in a situation where the first time a completion pops up, the user has
      // already typed in a refinement that matches none of the completions, but we can't clear
      // ourselves out just yet because we're in the middle of our constructor; kinda messy but
      // we'll just punt for now and show a "No matches." popup briefly
      compsPopup(if (choices.isEmpty) Seq(Line("No completions.")) else comps)
    })

    def compsPopup (comps :Seq[LineV]) = {
      compsRows = comps.size
      Popup.lines(comps, Popup.DnRight(comp.start))
    }
    def comps = {
      // figure out the max width of choices + sigs
      def siglen (c :Choice, gap :Int) = c.sig.map(_.length + gap) getOrElse 0
      val width = choices.map(c => c.label.length + siglen(c, 1)).max
      def choiceLine (c :Choice) = {
        val b = Line.builder(c.label)
        b += " " * (width-c.label.length-siglen(c, 0))
        c.sig.map(b.append)
        if (c eq active) b.withStyle(activeChoiceStyle)
        b.build()
      }
      // the popup is anchored just below the completion's starting line, so cap how many choices
      // we show to however many rows are actually visible between there and the bottom of the
      // view; otherwise a long list (e.g. every String method) gets pushed back up over the top of
      // the view (and over any details popup shown above the completion line) to fit. Always show
      // at least a few choices, even if that means running past the bottom of the view and
      // overlapping the line being edited (e.g. completing near the bottom of the buffer).
      val availBelow = view.scrollTop() + view.height() - comp.start.row - 2
      val MaxChoices = math.max(3, math.min(30, availBelow))
      if (choices.size <= MaxChoices) choices.map(choiceLine)
      else {
        // reserve the last slot for a "N more" indicator (so a truncated list doesn't just look
        // like the complete list of choices), trimming above and below the active completion so we
        // show a sliding window around it. If the active choice is near the very end of the full
        // list, just show the last MaxChoices choices with no indicator, since nothing remains
        // below to summarize.
        val shown = MaxChoices - 1
        val lookback = math.min(2, shown-1)
        val trimStart = math.min(math.max(0, activeIndex-lookback), choices.length-shown)
        val hiddenBelow = choices.length - trimStart - shown
        if (hiddenBelow <= 0) choices.takeRight(MaxChoices).map(choiceLine)
        else choices.slice(trimStart, trimStart+shown).map(choiceLine) :+
          Line.builder(s"... $hiddenBelow more ...").withStyle(docStyle).build()
      }
    }

    // if we have details, show those above the completion
    var deetOptPop :OptValue[Popup] = null
    // set once this completion is cleared, after which late-arriving details must not resurrect
    // the details popup (nothing would ever clear it again)
    private var cleared = false
    def checkDeets () = {
      // details are resolved asynchronously (e.g. an LSP completionItem/resolve round trip); if
      // the active choice changes again before this resolves, ignore the now-stale response
      // rather than clobbering the popup for whatever is active by the time it arrives
      val expected = active
      active.details(view.width()).onSuccess(result => if (!cleared && (active eq expected)) result match {
        case Some(buffer) =>
          val popup = Popup.buffer(buffer, fitDeets(buffer))
          if (deetOptPop == null) deetOptPop = view.addPopup(popup)
          else deetOptPop() = popup
        case None =>
          if (deetOptPop != null) {
            deetOptPop.clear()
            deetOptPop = null
          }
      })
    }
    if (!choices.isEmpty) checkDeets()

    // the details popup normally goes just above the completion's starting line, but if it's
    // taller than the rows visible above that line, the popup gets pushed down to stay in the view,
    // right over the completion list; so we trim it to fit (with a "N more lines" indicator so it
    // doesn't look like the complete docs), and if there's barely any room above (completing on
    // the top line or two of the view), we put it below the completion list instead
    private def fitDeets (buffer :Buffer) :Popup.Pos = {
      // trailing blank lines are just wasted space
      while (buffer.lines.size > 1 && buffer.lines.last.length == 0) {
        val last = buffer.lines.size-1
        buffer.delete(Loc(last-1, buffer.line(last-1).length), Loc(last, 0))
      }
      val MinRows = 3
      val rows = buffer.lines.size
      // reserve a row for the popup's padding/border
      val availAbove = comp.start.row - view.scrollTop() - 1
      val listBottom = comp.start.row + compsRows + 1 // the row the list's bottom border is on
      val availBelow = view.scrollTop() + view.height() - listBottom - 2
      val (pos, avail) =
        if (availAbove >= math.min(rows, MinRows) || availAbove >= availBelow)
          (Popup.UpRight(comp.start), availAbove)
        else (Popup.DnRight(Loc(listBottom, comp.start.col)), availBelow)
      val maxRows = math.max(MinRows, avail)
      if (rows > maxRows) {
        val keep = maxRows-1 // the last row goes to the indicator
        buffer.delete(Loc(keep, 0), buffer.end)
        buffer.insert(Loc(keep, 0), Line.builder(s"... ${rows-keep} more lines ...").
          withStyle(docStyle).build())
      }
      pos
    }

    def extendOrAdvance () :Unit = {
      // sanity check that the point isn't somewhere crazy
      val point = view.point()
      if (point.row != comp.start.row) throw Errors.feedback("Point not on completion line?")
      val endCol = point.col
      val startCol = comp.start.col
      if (endCol < startCol) throw Errors.feedback("Point to left of completion start?")
      // compute the longest shared prefix among our available completions
      val longestPrefix = Completer.longestPrefix(choices.map(_.label))
      val typedPrefix = buffer.line(comp.start).sliceString(startCol, endCol)
      val atLongest = typedPrefix `equalsIgnoreCase` longestPrefix
      // if the prefix in the buffer is itself a prefix of the longest prefix (meaning we're not
      // doing funny interspersed letter matching), and the longest prefix is longer than the
      // prefix in the buffer, then extend to the longest prefix
      if (longestPrefix.startsWith(typedPrefix) && !atLongest)
        buffer.replace(comp.start, endCol-startCol, Line(longestPrefix))
      // if we still have more than one choice, advance to the next choice
      else if (choices.size > 1) advance(1)
      // otherwise we've whittled down to a single completion, we're done
      else clearActiveComp()
    }

    def advance (delta :Int) :Unit = if (!choices.isEmpty) {
      activeIndex = (activeIndex + choices.length + delta) % choices.length
      compsOptPop() = compsPopup(comps)
      checkDeets()
    }

    // checks that the letters of glob (which must be lowercase) occur in comp, in order, but
    // potentially skipping other letters along the way
    def matches (glob :String, comp :String) :Boolean = {
      if (glob.length == 0) return true
      var pp = 0 ; var cc = 0 ; while (cc < comp.length) {
        val pc = glob.charAt(pp) ; val cp = comp.charAt(cc)
        if (pc == Character.toLowerCase(cp)) {
          pp += 1
        }
        if (pp == glob.length) return true
        cc += 1
      }
      false
    }

    def refined :Seq[Choice] = {
      val endCol = view.point().col
      val startCol = comp.start.col
      if (endCol < startCol) Seq()
      else {
        val typed = buffer.line(comp.start).sliceString(startCol, endCol)
        val glob = typed.toLowerCase
        // choices that start with what was typed come before those that merely contain its chars
        // in order (e.g. for `formatN`, `formatName` before `FormDataEvent`); the sort is stable,
        // so the completer's own order (e.g. an LSP server's sortText) holds within each rank
        def rank (label :String) =
          if (label.startsWith(typed)) 0
          else if (label.toLowerCase.startsWith(glob)) 1
          else 2
        comp.choices.filter(c => matches(glob, c.label)).toSeq.sortBy(c => rank(c.label))
      }
    }

    def refine () :Unit = {
      val oactive = active
      var ochoices = choices
      choices = refined
      if (choices.isEmpty) clearActiveComp()
      else {
        if (choices != ochoices) activeIndex = 0
        compsOptPop() = compsPopup(comps)
        // the active choice may have changed as a side effect of narrowing the list (even if the
        // index stayed the same, e.g. 0), so refresh the details popup to match; comparing by
        // reference (rather than always refetching) avoids redundant detail fetches (e.g. LSP
        // completionItem/resolve round-trips) on every keystroke when the active choice is stable
        if (active ne oactive) checkDeets()
      }
    }

    def commit () :Unit = {
      val chosen = active
      val region = Region(comp.start, view.point())
      clearActiveComp()
      chosen.commit(view, region, snippets).onFailure(window.exec.handleError)
    }

    def clear () :Unit = {
      cleared = true
      compsOptPop.clear()
      if (deetOptPop != null) deetOptPop.clear()
      deetOptPop = null
    }

    def containsPoint (p :Loc) = {
      val maxlen = choices.map(_.insert.length).foldLeft(0)(_ + _)
      p.row == comp.start.row && p.col >= comp.start.col && p.col < comp.start.col + maxlen
    }
  }

  var activeComp :ActiveComp = null
  val completeFns = Set("reindent-or-complete", "previous-completion")

  /** Activates a completion at `pos`. *Note*: this moves the point to the end of the completion
    * prefix detected at `pos`. This is necessary for completion refinement to work properly. */
  def completeAt (pos :Loc) :Unit = {
    val (pstart, pend) = identBoundsAt(pos)
    view.point() = pend // move the point to the end of the to-be-completed prefix
    if (activeComp != null) clearActiveComp()
    // completions resolve asynchronously, so a request can be superseded by a newer one before it
    // resolves (e.g. typing `.` auto-triggers one, then the user requests another before that
    // returns); a superseded response must be dropped, otherwise whichever arrives last replaces
    // the other's ActiveComp without clearing it, leaving its popups stuck on screen
    compRequests += 1
    val request = compRequests
    completer.completeAt(window, buffer, pstart, pend).
      onFailure(window.emitError).
      onSuccess(comp => if (request == compRequests && !comp.choices.isEmpty) {
        clearActiveComp()
        activeComp = new ActiveComp(comp)
      })
  }
  private var compRequests = 0

  /** Clears the active completion, if any. */
  def clearActiveComp () :Unit = {
    if (activeComp != null) {
      activeComp.clear()
      activeComp = null
    }
  }

  /** Clears the active completion if the point has moved away from it. */
  def checkClearActiveComp () :Unit = {
    if (activeComp != null && !activeComp.containsPoint(view.point())) clearActiveComp()
  }

  /** Returns the close bracket for the supplied open bracket.
    * `?` is returned if the open bracket is unknown. */
  def closeForOpen (bracket :Char) = bracket match {
    case '{' => '}'
    case '(' => ')'
    case '[' => ']'
    case '"' => '"'
    case '\'' => '\''
    case _   => '?'
  }

  /** Used to tag auto-inserted close quote/brackets. */
  case class AutoPair (openLoc :Loc)

  /** Inserts `open` and the corresponding close quote/bracket, leaving the point between the two.
    * The close character will be tagged as auto-inserted so that the electric-foo methods know
    * that it may be overwritten if the user manually types the close character over top of it. */
  def insertTaggedPair (open :Char) :Unit = {
    val fst = view.point()
    val mid = buffer.insert(fst, open, Syntax.Default)
    val end = buffer.insert(mid, closeForOpen(open), Syntax.Default)
    buffer.addTag(AutoPair(fst), mid, end)
    view.point() = mid
  }

  /** Returns true if `loc` contains an auto-inserted close quote/bracket which matches `close`
    * and for which the auto-closed open quote/bracket appears to still be valid. */
  def isTaggedClose (loc :Loc, close :Char) :Boolean = {
    buffer.charAt(loc) == close && (buffer.tagAt(classOf[AutoPair], loc) match {
      case None     => false
      case Some(ap) => closeForOpen(buffer.charAt(ap.openLoc)) == close
    })
  }

  override def shouldAutoFill (p :Loc) = super.shouldAutoFill(p) && canAutoFill(p)
  // when editing code, we only auto-fill comments; auto-filling code is too hairy
  protected def canAutoFill (p :Loc) :Boolean = commenter.inComment(buffer, p)

  override def mkParagrapher (syn :Syntax) =
    if (syn.isComment) commenter.mkParagrapher(syn, buffer)
    else super.mkParagrapher(syn)

  private def pointAtNonWS = {
    val p = view.point()
    buffer.line(p).indexOf(isNotWhitespace, p.col) match {
      case -1 => p
      case ii => p.atCol(ii)
    }
  }

  override def fillParagraph () :Unit = {
    // make sure we're "looking at" something fillable on this line
    if (canAutoFill(pointAtNonWS)) super.fillParagraph()
    else window.popStatus(s"$name-mode doesn't know how to fill this paragraph.")
  }

  override def refillLinesIn (start :Loc, end :Loc) =
    if (!commenter.inComment(buffer, pointAtNonWS)) super.refillLinesIn(start, end)
    else {
      val cend = trimEnd(end)
      buffer.replace(start, cend, commenter.refilled(buffer, fillColumn, start, cend))
    }

  // when we break for auto-fill, insert the appropriate comment prefix
  override def autoBreak (at :Loc) :Unit = {
    val pre = commenter.prefixFor(buffer.syntaxNear(at))
    super.autoBreak(at)
    if (pre != "") {
      buffer.insert(view.point().atCol(0), Line(pre))
      reindentAtPoint()
    }
  }

  // customize some fns to work with code completion
  override def selfInsertCommand (typed :String) :Unit = {
    super.selfInsertCommand(typed)
    if (completer.shouldActivate(buffer, view.point(), typed)) {
      completeAtPoint();
    } else if (activeComp != null) {
      activeComp.refine();
    }
  }

  override def newline () :Unit = {
    if (activeComp == null) super.newline();
    else activeComp.commit();
  }

  override def deleteBackwardChar () :Unit = {
    super.deleteBackwardChar()
    if (activeComp != null) {
      activeComp.refine()
    }
  }

  override def previousLine () :Unit = {
    if (activeComp == null) super.previousLine()
    else activeComp.advance(-1)
  }

  override def nextLine () :Unit = {
    if (activeComp == null) super.nextLine()
    else activeComp.advance(1)
  }

  //
  // FNs

  @Fn("Displays the syntax at the point.")
  def showSyntax () :Unit = {
    val info = Seq(buffer.syntaxAt(view.point()).toString)
    view.popup() = Popup.text(info, Popup.UpRight(view.point()))
  }

  @Fn("""Recomputes the current line's indentation based on the code mode's indentation rules and
         adjusts its indentation accordingly.""")
  def reindentAtPoint () :Unit = reindent(view.point())

  @Fn("Activates a completion at the current point.")
  def completeAtPoint () :Unit = completeAt(view.point())

  @Fn("""If there is an active completion, extends the current match, or advances to the next
         option if the buffer already contains the longest completion prefix. If no active
         completion, reindents the current line. If the current line is properly indented,
         starts a new completion at the point. In other words attempt to 'DWIM' when the tab
         key is pressed.""")
  def reindentOrComplete () :Unit = {
    val point = view.point()
    if (activeComp != null) activeComp.extendOrAdvance()
    else if (!reindent(point) && Chars.isWhitespace(buffer.charAt(point))) completeAtPoint()
  }

  @Fn("If there is an active completion, selects the previous choice.")
  def previousCompletion () :Unit = {
    if (activeComp != null) activeComp.advance(-1)
  }

  @Fn("Clears and abandons any active completion.")
  def cancelComplete () :Unit = {
    clearActiveComp();
  }

  @Fn("""Inserts a newline and performs any other configured automatic actions. This includes
         indenting the cursor according to the mode's indentation rules, processing
         `auto-expand-block` (if enabled) and any other newline-triggered actions.""")
  def electricNewline () :Unit =
    // if a completion is active, ENTER just accepts it; none of the usual newline business
    // applies, and some of it would be harmful (e.g. reindenting the line would end the snippet
    // session of a completion that inserts a call with argument placeholders)
    if (activeComp != null) activeComp.commit()
    else electricNewlineNoComp()

  private def electricNewlineNoComp () :Unit = {
    val p = view.point()
    val expandBlock = config(autoExpandBlock) && (
      buffer.charAt(p.prevC) == '{') && (buffer.charAt(p) == '}')
    newline()
    if (expandBlock) {
      val bp = view.point()
      newline()
      reindentAtPoint()
      view.point() = bp
    }
    // shenanigans to determine whether we should auto-insert the doc prefix
    else if (commenter.inDocComment(buffer, p)) {
      view.point() = commenter.insertDocPre(buffer, view.point())
    }
    reindentAtPoint()
  }

  @Fn("""Inserts an open bracket, and if the `auto-close-bracket` configuration is true, inserts
         a close bracket following the open bracket, leaving the cursor positioned after the open
         bracket.""")
  def electricOpenBracket (typed :String) :Unit = {
    val p = view.point()
    // TODO: instead just scan ahead a bit for the expected close and don't pair if we see it...
    if (config(autoCloseBracket) && p == buffer.lineEnd(p)) insertTaggedPair(typed.charAt(0))
    // if auto-close bracket is disabled or we're not at the end of the line, no magic!
    else selfInsertCommand(typed)
  }

  @Fn("""Automatically indents a close-bracket immediately after typing it. Also avoids duplicating
         the close bracket if the needed bracket is already under the point.""")
  def electricCloseBracket (typed :String) :Unit = {
    val p = view.point()
    // if we're currently on the desired close bracket, just pretend like we typed it and fwd-char
    if (isTaggedClose(p, typed.charAt(0))) view.point() = p.nextC
    else {
      selfInsertCommand(typed)
      reindentAtPoint()
    }
  }

  @Fn("""Inserts a (single or double) quote and, if the point is currently on whitespace and in
         code syntax (not string or comment), a matching close quote. Leaves the point between
         the quotes.
         If the point is currently on the to-be-inserted quote, nothing is inserted and the point
         is simply moved past the quote. This avoids undesirable behavior if the user's fingers
         insist on typing the close quote even though it was already inserted for them.""")
  def electricQuote (typed :String) :Unit =
    if (!config(autoCloseQuote)) selfInsertCommand(typed)
    else {
      val p = view.point()
      // if we're currently on the desired quote, just pretend like we typed it and move forward
      if (isTaggedClose(p, typed.charAt(0))) view.point() = p.nextC
      // if we're not looking at whitespace or not in code mode, no magic
      else if (!isWhitespace(buffer.charAt(p)) ||
               !buffer.syntaxNear(p).isCode) selfInsertCommand(typed)
      // otherwise auto-pair the quote and leave the point betwixt
      else insertTaggedPair(typed.charAt(0))
    }

  @Fn("""Moves the point onto the open bracket (paren, brace, etc.) of the enclosing block. This
         places the point into the block that encloses the current block, so a repeated invocation
         of this fn will move the point to the next outermost block start, and so forth until no
         enclosing block can be found.""")
  def previousBracket () :Unit = {
    curBlock.getOption match {
      case None    => window.popStatus("No enclosing block can be found.")
      case Some(b) => view.point() = b.start
    }
  }

  @Fn("""Moves the point just after the close bracket (parent, brace, etc.) of the enclosing block.
         If the point is already there, the point is moved just after the next-nearest enclosing
         block's close bracket.""")
  def nextBracket () :Unit = {
    curBlock.getOption match {
      case None    => window.popStatus("No enclosing block can be found.")
      case Some(b) => if (view.point() != b.end.nextC) view.point() = b.end.nextC
                      else blocker(buffer.forward(b.end, 2)) match {
                        case None => window.popStatus("No enclosing block can be found.")
                        case Some(b) => view.point() = b.end.nextC
                      }
    }
  }

  @Fn("""Moves the point just after the open bracket (paren, brace, etc.) of the enclosing block.
         If the point is already there, the point is moved just after the block's close bracket.
         If the point is not at either end of the block when this fn is first invoked, the mark
         will be set to the current point (inside the block).

         If this fn is invoked with the point just after the block's close bracket, and the mark
         is inside the block, the point will be moved to the mark. This allows one to cycle from
         a point inside the block, to the block start, to the block end, and back to the starting
         point inside the block.""")
  def bounceBracket () :Unit = {
    curBlock.getOption match {
      case None => window.popStatus("No enclosing block can be found.")
      case Some(b) =>
        val p = view.point()
        // if we're at the start of the block, move to the end of the block
        if (p == b.start.nextC) view.point() = b.end.nextC
        // if we're at the end of the block, move either to the mark (if it's set and inside the
        // block), or to the start of the block
        else if (p == b.end.nextC) view.point() = buffer.mark match {
          case Some(m) => if (b.contains(m)) m else b.start.nextC
          case None => b.start.nextC
        }
        else {
          // otherwise we're somewhere inside the block, so set the mark and move to block start
          buffer.mark = p
          view.point() = b.start.nextC
        }
    }
  }

  @Fn("Indents each non-blank line in the region.")
  def indentRegion () :Unit = {
    withRegion { (start, end) =>
      var pos = start ; while (pos < end) {
        reindent(pos, false)
        pos = pos.nextL
      }
    }
  }

  @Fn("""Comments out the active region. If the start and end of the region are in column zero,
         and line comments are supported by the mode, line comments are used, otherwise the region
         is wrapped in a block comment.""")
  def commentRegion () :Unit = {
    withRegion { (start, end) =>
      if (start.col == 0 && end.col == 0 && commenter.linePrefix != "") {
        buffer.replace(start, end, commenter.lineCommented(buffer, start, end))
      }
      else if (commenter.blockOpen != "") {
        commenter.blockComment(buffer, start, end)
      }
      else window.popStatus("This code mode does not define block comment delimiters.")
    }
  }

  @Fn("""Removes comments from the active region, assuming they were uniformly applied. If the
         region starts and ends with the block comment delimiters, they will be removed. Otherwise
         the line comment delimiters will be sought and removed from the start of each line.""")
  def uncommentRegion () :Unit = {
    withRegion { (start, end) =>
      if (!commenter.unBlockComment(buffer, start, end)) {
        commenter.unLineComment(buffer, start, end)
      }
    }
  }

  @Fn("""Places quotes around the region. If the start and end of the region are in column zero,
         quotes are placed at the start and end of each line in the region, and the quoted line
         separator is inserted between each quoted line. If the start or end of the region are
         not in column zero, a quote character is placed only at the region start and end.""")
  def quoteRegion () :Unit = {
    withRegion { (start, end) =>
      if (start.col == 0 && end.col == 0) {
        val lastEnd = buffer.backward(end, 1)
        val lines = buffer.region(start, lastEnd)
        buffer.replace(start, lastEnd, lines.map(l => quoteLine(l, l != lines.last)))
      } else {
        buffer.insert(end, quoteChar, Syntax.Default)
        buffer.insert(start, quoteChar, Syntax.Default)
      }
    }
  }

  private def quoteLine (line :LineV, addSep :Boolean) =
    if (line.length == 0) line
    else Line.builder("").append(quoteChar).append(line).append(quoteChar).
      append(if (addSep) quotedLineSeparator else "").build()
}
