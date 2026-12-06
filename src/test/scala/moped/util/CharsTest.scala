//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.util

import org.junit._
import org.junit.Assert._
import moped._

class CharsTest {

  val buffer = Buffer("test", Seq("  let w = m.get_or_default(key)", "").map(Line.apply))

  def text (bounds :(Loc, Loc)) = buffer.region(bounds._1, bounds._2).map(_.asString).mkString

  @Test def testBoundsAt () :Unit = {
    // identifiers span underscores, words don't
    assertEquals("get_or_default", text(Chars.boundsAt(buffer, Loc(0, 13), Chars.isIdent)))
    assertEquals("get", text(Chars.boundsAt(buffer, Loc(0, 13), Chars.isWord)))
    assertEquals("default", text(Chars.wordBoundsAt(buffer, Loc(0, 22))))
    // at the end of an identifier (the usual case when completing) we get the whole thing
    assertEquals("get_or_default", text(Chars.boundsAt(buffer, Loc(0, 26), Chars.isIdent)))
    // at the start of one, likewise
    assertEquals("get_or_default", text(Chars.boundsAt(buffer, Loc(0, 12), Chars.isIdent)))
    // with nothing there, both bounds are the position
    assertEquals((Loc(0, 1), Loc(0, 1)), Chars.boundsAt(buffer, Loc(0, 1), Chars.isIdent))
    assertEquals((Loc(1, 0), Loc(1, 0)), Chars.boundsAt(buffer, Loc(1, 0), Chars.isIdent))
  }
}
