//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.snippet

import org.junit._
import org.junit.Assert._

class TemplateTest {
  import Template.Hole

  @Test def testSnip () :Unit = {
    // a trailing line break follows the template unless it ends with the exit
    assertEquals(Template(Seq("class Name {", "", "}", ""), Seq(Hole(1, 0, 6, 4)), Some((1, 0))),
                 Template.fromSnip(Seq("class ${1:Name} {", "$0", "}")))
    assertEquals(Template(Seq("override def hashCode = "), Seq(), Some((0, 24))),
                 Template.fromSnip(Seq("override def hashCode = $0")))
    // mirrors: the same id more than once
    assertEquals(Template(Seq("val ll = MAX ; while (ii < ) {", ""),
                          Seq(Hole(1, 0, 4, 2), Hole(2, 0, 9, 3), Hole(1, 0, 27, 0)), None),
                 Template.fromSnip(Seq("val ${1:ll} = ${2:MAX} ; while (ii < $1) {")))
  }

  @Test def testLsp () :Unit = {
    // no trailing line break, unlike .snip templates
    assertEquals(Template(Seq("get_or_default(key, default)"),
                          Seq(Hole(1, 0, 15, 3), Hole(2, 0, 20, 7)), None),
                 Template.fromLsp("get_or_default(${1:key}, ${2:default})"))
    assertEquals(Template(Seq("foo()"), Seq(Hole(1, 0, 4, 0)), Some((0, 5))),
                 Template.fromLsp("foo($1)$0"))
    assertEquals(Template(Seq("foo()"), Seq(Hole(1, 0, 4, 0)), None), Template.fromLsp("foo(${1})"))
    // choices become a placeholder for the first choice
    assertEquals(Template(Seq("let x = a"), Seq(Hole(1, 0, 8, 1)), None),
                 Template.fromLsp("let x = ${1|a,b,c|}"))
    // multiple lines
    assertEquals(Template(Seq("if (cond) {", "  ", "}"), Seq(Hole(1, 0, 4, 4)), Some((1, 2))),
                 Template.fromLsp("if (${1:cond}) {\n  $0\n}"))
    // escapes, and lone $s
    assertEquals(Template(Seq("a $1 } $ b"), Seq(), None), Template.fromLsp("a \\$1 \\} $ b"))
    // nested placeholders contribute their text, but aren't holes themselves
    assertEquals(Template(Seq("f(x, y)"), Seq(Hole(1, 0, 2, 4)), None),
                 Template.fromLsp("f(${1:x, ${2:y}})"))
    // variables insert their default, if any; transforms are skipped
    assertEquals(Template(Seq("// main.mbt"), Seq(), None),
                 Template.fromLsp("// ${TM_FILENAME:main.mbt}$TM_SELECTED_TEXT${TM_LINE/(.*)/${1:/upcase}/}"))
    // a placeholder whose default contains braces
    assertEquals(Template(Seq("let m = {}"), Seq(Hole(1, 0, 8, 2)), None),
                 Template.fromLsp("let m = ${1:{\\}}"))
  }
}
