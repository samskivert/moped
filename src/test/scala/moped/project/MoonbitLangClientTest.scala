//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.project

import org.junit._
import org.junit.Assert._

// the `detail` strings here are real ones sent by moon-lsp
class MoonbitLangClientTest {
  import MoonbitLangClient._

  def required (detail :String) :Option[Seq[String]] =
    params(detail).map(_.filter(isRequired(_, autofilled(detail))))

  @Test def testParams () :Unit = {
    assertEquals(Some(Seq("key : K")), params("(key : K) -> V?"))
    assertEquals(Some(Seq()), params("() -> Bool"))
    assertEquals(Some(Seq("f : (Char) -> Bool raise?")), params("(f : (Char) -> Bool raise?) -> Bool raise?"))
    assertEquals(Some(Seq("input : T")), params("[T : Show](input : T) -> Unit"))
    assertEquals(Some(Seq("arr : ArrayView[(K, V)]", "capacity? : Int")),
                 params("(arr : ArrayView[(K, V)], capacity? : Int) -> Map[K, V]"))
    // not functions: constants, types
    assertEquals(None, params("Int"))
    assertEquals(None, params("@async/stdio.Output"))
    assertEquals(None, params("Result[T, E]"))
    assertEquals(None, params(null))
  }

  @Test def testCallSnippet () :Unit = {
    assertEquals("length()$0", callSnippet("length", Seq()))
    assertEquals("get_or_default(${1:key}, ${2:default})$0",
                 callSnippet("get_or_default", Seq("key : K", "default : V")))
    assertEquals("replace_all(old=${1:old}, new=${2:new})$0",
                 callSnippet("replace_all", Seq("old~ : StringView", "new~ : StringView")))
  }

  @Test def testRequired () :Unit = {
    assertEquals(Some(Seq("key : K")), required("(key : K) -> V?"))
    assertEquals(Some(Seq()), required("(start? : Int, end? : Int) -> String"))
    assertEquals(Some(Seq("old~ : StringView", "new~ : StringView")),
                 required("(old~ : StringView, new~ : StringView) -> String"))
    // compiler-supplied (autofilled) parameters aren't required
    assertEquals(Some(Seq("a : T", "b : T")), required(
      "[T : Eq + @debug.Debug]#callsite(autofill(loc))\n" +
        "(a : T, b : T, msg? : String, loc~ : SourceLoc) -> Unit raise"))
    assertEquals(Some(Seq("obj : &@json.ToJson")), required(
      "#callsite(autofill(args_loc, loc))\n" +
        "(obj : &@json.ToJson, content? : @json.Json, loc~ : SourceLoc, args_loc~ : ArgsLoc) -> " +
        "Unit raise InspectError"))
    assertEquals(Some(Seq()), required("[T]() -> T"))
    assertEquals(Some(Seq()), required("(x~ : Int = 0) -> Unit"))
  }
}
