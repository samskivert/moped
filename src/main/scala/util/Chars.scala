//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.util

import scala.annotation.switch
import moped._

/** Provides functions for efficiently testing the nature of characters. Specifically, whether they
  * are whitespace, word or punctuation characters.
  *
  * Note: these predicates classify individual UTF-16 code units (`Char`), not Unicode codepoints,
  * so a codepoint outside the Basic Multilingual Plane (most emoji, some rare scripts) is tested
  * one surrogate half at a time. This happens to be harmless for emoji (neither half is ever a
  * "word" character), but a supplementary-plane *letter* would not be recognized as a word
  * character by either half alone. Fixing this (and extending it to full grapheme clusters) is
  * tracked alongside `Buffer.nextChar`/`prevChar`, which already step over a surrogate pair as one
  * unit when scanning past a single non-word character (see `wordBoundsAt` below).
  */
object Chars {

  /** Identifies a category of characters. */
  class Category (val is :Pred, val isNot :Pred)

  /** Returns true for characters that are whitespace. */
  lazy val isWhitespace = new Pred() {
    protected def slowApply (c :Char) = Character.isWhitespace(c)
    override def toString = "isWhitespace"
  }
  /** Returns true for characters that are not whitespace. */
  lazy val isNotWhitespace = new Pred() {
    protected def slowApply (c :Char) = !Character.isWhitespace(c)
    override def toString = "isNotWhitespace"
  }
  /** The whitespace category. */
  case object Whitespace extends Category(isWhitespace, isNotWhitespace)

  /** Returns true for characters that comprise "words". */
  lazy val isWord = new Pred() {
    protected def slowApply (c :Char) = isWordClass(c)
    override def toString = "isWord"
  }
  /** Returns true for characters that do not comprise "words". */
  lazy val isNotWord = new Pred() {
    protected def slowApply (c :Char) = !isWordClass(c)
    override def toString = "isNotWord"
  }
  /** The word category. */
  case object Word extends Category(isWord, isNotWord)

  /** Returns true for characters that are punctuation. */
  lazy val isPunctuation = new Pred() {
    // small hack here to include ` and ^ in the punctuation class
    protected def slowApply (c :Char) = isPunctuationClass(c)
    override def toString = "isPunctuation"
  }
  /** Returns true for characters that are not punctuation. */
  lazy val isNotPunctuation = new Pred() {
    protected def slowApply (c :Char) = !isPunctuationClass(c)
    override def toString = "isNotPunctuation"
  }
  /** The punctuation category. */
  case object Punctuation extends Category(isPunctuation, isNotPunctuation)

  /** Returns true for characters that are uppercase. */
  lazy val isUpperCase = new Pred() {
    protected def slowApply (c :Char) = Character.isUpperCase(c)
    override def toString = "isUpperCase"
  }
  /** Returns true for characters that are not uppercase. */
  lazy val isNotUpperCase = new Pred() {
    protected def slowApply (c :Char) = !Character.isUpperCase(c)
    override def toString = "isNotUpperCase"
  }
  /** The upper-case category. */
  case object UpperCase extends Category(isUpperCase, isNotUpperCase)

  /** Retursn whether `cs` has any upper-case characters. */
  def mixedCase (cs :CharSequence, ii :Int = 0) :Boolean =
    if (ii == cs.length) false
    else if (isUpperCase(cs.charAt(ii))) true
    else mixedCase(cs, ii+1)

  /** Returns the start and end of the "word" at the specified location in the buffer. This scans
    * backward and forward from `pos` for all characters that match the [[isWord]] predicate. */
  def wordBoundsAt (buffer :BufferV, pos :Loc) :(Loc, Loc) = boundsAt(buffer, pos, isWord)

  /** Returns true for characters that can appear in an identifier in most programming languages:
    * word characters plus `_`. Unlike [[isWord]] (which drives word motion, and so deliberately
    * stops at underscores), this treats `get_or_default` as one unit. Major modes can refine this
    * per language; see `ReadingMode.isIdentChar`. */
  def isIdent (c :Char) :Boolean = isWord(c) || c == '_'

  /** Returns the start and end of the run of characters matching `pred` that contains or ends at
    * `pos`. Both are `pos` if there's no such run. */
  def boundsAt (buffer :BufferV, pos :Loc, pred :Char => Boolean) :(Loc, Loc) = {
    val notPred = (c :Char, _ :Syntax) => !pred(c)
    val pstart = buffer.scanBackward(notPred, pos)
    val start = if (pred(buffer.charAt(pstart))) pstart else buffer.nextChar(pstart)
    val end = if (!pred(buffer.charAt(start))) start
              else buffer.scanForward(notPred, pos)
    (start, end)
  }

  /** Returns the "word" at the specified location in the buffer. This scans backward and forward
    * from `pos` for all characters that match the [[isWord]] predicate. */
  def wordAt (buffer :BufferV, pos :Loc) :String = {
    val (start, end) = wordBoundsAt(buffer, pos)
    buffer.region(start, end).map(_.asString).mkString
  }

  abstract class Pred extends Function1[Char,Boolean] with Function2[Char,Syntax,Boolean] {
    private val masks = new Array[Long](4)
    private def computeMask (mm :Int) :Long = {
      var mask = 0L ; val off = mm*64 ; var ii = 0 ; while (ii < 64) {
        if (slowApply((off+ii).toChar)) mask |= (1L << ii) ; ii += 1
      }
      mask
    }
    // initialize our masks array
    { var mm = 0; while (mm < masks.length) { masks(mm) = computeMask(mm) ; mm += 1 }}

    def apply (c :Char) :Boolean = {
      if (c < 256) (masks(c/64) & (1L << c%64)) != 0L
      else slowApply(c)
    }

    def apply (c :Char, s :Syntax) :Boolean = {
      if (c < 256) (masks(c/64) & (1L << c%64)) != 0L
      else slowApply(c)
    }

    protected def slowApply (c :Char) :Boolean
  }

  private def isWordClass (c :Char) :Boolean = {
    import Character._
    (getType(c) : @switch) match {
      // small hack here to exclude ` and ^ from the word class
      case UNASSIGNED|UPPERCASE_LETTER|LOWERCASE_LETTER|TITLECASE_LETTER|MODIFIER_LETTER|
           OTHER_LETTER|NON_SPACING_MARK|ENCLOSING_MARK|COMBINING_SPACING_MARK|
           DECIMAL_DIGIT_NUMBER|LETTER_NUMBER|OTHER_NUMBER|PRIVATE_USE|SURROGATE|
           CURRENCY_SYMBOL|MODIFIER_SYMBOL|OTHER_SYMBOL => !(c == '`' || c == '^')
      case _ => false
    }
  }

  private def isPunctuationClass (c :Char) :Boolean = {
    import Character._
    (getType(c) : @switch) match {
      case DASH_PUNCTUATION|START_PUNCTUATION|END_PUNCTUATION|CONNECTOR_PUNCTUATION|
           OTHER_PUNCTUATION|INITIAL_QUOTE_PUNCTUATION|FINAL_QUOTE_PUNCTUATION|MATH_SYMBOL => true
      // small hack here to include ` and ^ in the punctutation class
      case _ => (c == '`' || c == '^')
    }
  }
}
