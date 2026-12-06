//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.snippet

import java.util.regex.Pattern
import scala.collection.mutable.ArrayBuffer

/** A parsed snippet template: the plain text to insert (with each hole's default text, if any,
  * already filled in), plus the location of each hole within it. Produced from a `.snip` file's
  * template syntax by [[Template.fromSnip]] or from an LSP snippet by [[Template.fromLsp]], and
  * inserted and navigated by [[SnippetExpander]].
  *
  * @param lines the text to insert, one entry per line.
  * @param holes the holes (tab stops) in the text; holes with the same `id` are mirrors of one
  * another.
  * @param exit where the point goes once the user tabs past the last hole (`$0`), or `None` for
  * the end of the inserted text.
  */
case class Template (lines :Seq[String], holes :Seq[Template.Hole], exit :Option[(Int, Int)])

object Template {

  /** A hole in a template: tab stop `id`, at `(row, col)` relative to the start of the template,
    * whose default text spans `len` characters. */
  case class Hole (id :Int, row :Int, col :Int, len :Int)

  private val HolePat = Pattern.compile("""\$(([0-9]+)|\{([0-9]+):([^}]+)\})""")

  /** Parses a `.snip` file template (see [[Snippet]]): `$1` or `${1:default}` holes and a `$0`
    * exit. These templates are inserted as whole lines: unless the `$0` is at the very end of the
    * last line, a line break follows the template. */
  def fromSnip (template :Seq[String]) :Template = {
    val lines = ArrayBuffer[String]()
    val holes = ArrayBuffer[Hole]()
    var exit :Option[(Int, Int)] = None
    for ((text, row) <- template.zipWithIndex) {
      val m = HolePat.matcher(text) ; var pos = 0
      val sb = new StringBuilder
      while (m.find(pos)) {
        sb.append(text.substring(pos, m.start))
        val g2 = m.group(2) ; val g3 = m.group(3)
        val id = (if (g2 == null) g3 else g2).toInt
        if (id == 0) exit = Some((row, sb.length))
        else {
          // if we have group(4) then it's a hole with default text, otherwise its just a hole
          val defstr = if (m.group(4) == null) "" else m.group(4)
          holes += Hole(id, row, sb.length, defstr.length)
          sb.append(defstr)
        }
        pos = m.end
      }
      lines += sb.append(text.substring(pos)).toString
    }
    val endsAtExit = exit == Some((lines.size-1, lines.last.length))
    if (!endsAtExit) lines += ""
    Template(lines.toSeq, holes.toSeq, exit)
  }

  /** Parses an LSP snippet (as found in a completion item's `insertText` when its format is
    * `Snippet`). Supports tab stops (`$1`, `${1}`), placeholders (`${1:default}`), choices
    * (`${1|one,two|}`, which become placeholders for the first choice) and the `$0` exit, plus `\`
    * escapes. Placeholders nested in other placeholders contribute their text to the outer
    * placeholder but aren't separate holes, and variables (`$TM_FILENAME`, `${name:default}`)
    * insert their default (if any), as we don't know any variables' values. */
  def fromLsp (text :String) :Template = {
    val out = new StringBuilder
    val holes = ArrayBuffer[(Int, Int, Int)]() // (id, offset, length)
    var exit = -1
    val n = text.length
    var ii = 0

    def peek (off :Int = 0) = if (ii+off < n) text.charAt(ii+off) else '\u0000'
    def readWhile (pred :Char => Boolean) = {
      val start = ii ; while (ii < n && pred(text.charAt(ii))) ii += 1
      text.substring(start, ii)
    }
    def isVarStart (c :Char) = c == '_' || Character.isLetter(c)
    def isVarChar (c :Char) = c == '_' || Character.isLetterOrDigit(c)

    // appends text up to (but not including) an unescaped `stop` char (or the end of the text)
    def parse (stops :String) :Unit = while (ii < n && stops.indexOf(text.charAt(ii)) < 0) {
      val c = text.charAt(ii)
      if (c == '\\' && ii+1 < n && "$}\\,|".indexOf(text.charAt(ii+1)) >= 0) {
        out += text.charAt(ii+1) ; ii += 2
      }
      else if (c == '$') parseDollar()
      else { out += c ; ii += 1 }
    }

    def addHole (id :Int, start :Int) =
      if (id == 0) exit = start else holes += ((id, start, out.length-start))

    // parses the text of a placeholder (up to the closing brace), dropping any holes nested in it
    def parseNested () :Unit = {
      val nholes = holes.size ; val oexit = exit
      parse("}")
      holes.dropRightInPlace(holes.size-nholes) ; exit = oexit
    }

    def parseDollar () :Unit = {
      ii += 1 // skip the $
      if (Character.isDigit(peek())) addHole(readWhile(Character.isDigit).toInt, out.length)
      else if (peek() == '{' && Character.isDigit(peek(1))) {
        ii += 1
        val id = readWhile(Character.isDigit).toInt
        val start = out.length
        peek() match {
          case ':' => ii += 1 ; parseNested()
          case '|' =>
            ii += 1
            val choices = ArrayBuffer[String]() ; val choice = new StringBuilder
            while (ii < n && peek() != '|') {
              if (peek() == '\\' && ii+1 < n) { choice += peek(1) ; ii += 2 }
              else if (peek() == ',') { choices += choice.toString ; choice.clear() ; ii += 1 }
              else { choice += peek() ; ii += 1 }
            }
            choices += choice.toString
            ii += 1 // skip the closing |
            out.append(choices.head)
          case _ => // a bare `${1}`
        }
        if (peek() == '}') ii += 1
        addHole(id, start)
      }
      else if (peek() == '{' && isVarStart(peek(1))) {
        ii += 1
        readWhile(isVarChar)
        peek() match {
          case ':' => ii += 1 ; parseNested() // insert the default
          case '/' => // a transform; skip it (and the regex/format inside it)
            var depth = 0
            while (ii < n && !(peek() == '}' && depth == 0)) {
              if (peek() == '\\') ii += 1
              else if (peek() == '{') depth += 1
              else if (peek() == '}') depth -= 1
              ii += 1
            }
          case _ =>
        }
        if (peek() == '}') ii += 1
      }
      else if (isVarStart(peek())) readWhile(isVarChar)
      else out += '$' // a lone $, keep it literal
    }

    parse("")

    // now convert char offsets into (row, col)s
    val str = out.toString
    val lines = str.split("\n", -1).toSeq
    val starts = lines.scanLeft(0)(_ + _.length + 1)
    def rowCol (offset :Int) = {
      val row = starts.lastIndexWhere(_ <= offset) min (lines.size-1)
      (row, offset - starts(row))
    }
    val tholes = holes.toSeq.map { case (id, off, len) =>
      val (row, col) = rowCol(off) ; Hole(id, row, col, len)
    }
    Template(lines, tholes, if (exit < 0) None else Some(rowCol(exit)))
  }
}
