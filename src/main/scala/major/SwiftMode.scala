//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.major

import moped._
import moped.code.{CodeConfig, Commenter, BlockIndenter}
import moped.grammar._
import moped.util.Paragrapher

@Major(name="swift",
       tags=Array("code", "project", "swift"),
       pats=Array(".*\\.swift"),
       ints=Array("swift"),
       desc="A major editing mode for Swift source files.")
class SwiftMode (env :Env) extends SitterCodeMode(env) {
  import CodeConfig._
  import moped.util.Chars._
  import Syntax.{HereDocLiteral => HD}
  import Selector._

  override def langId = Sitter.loadNative("swift", "tree_sitter_swift")

  override def styles = {
    // keywords the grammar exposes as anonymous tokens (taken from its node-types.json, minus
    // non-keyword tokens like the `u` in `\u{...}` string escapes and the bare words that follow
    // `#` in `#file`, `#available(...)` etc.); a keyword used as an identifier (e.g. a variable
    // named `copy`) parses as a `simple_identifier` instead, so these are safe to style
    // unconditionally; local to this method for the same reason as TypeScriptMode's keyword set
    // (SitterCodeMode's constructor calls `styles` before our fields are initialized)
    val keywords = Set(
      "#if", "#elseif", "#else", "#endif", "@autoclosure", "@escaping", "_modify",
      "actor", "any", "as", "associatedtype", "async", "await", "borrowing", "break", "case",
      "class", "consume", "consuming", "continue", "convenience", "copy", "deinit", "didSet",
      "discard", "distributed", "do", "dynamic", "each", "else", "enum", "extension",
      "fallthrough", "fileprivate", "for", "func", "get", "guard", "if", "import", "in",
      "indirect", "infix", "init", "inout", "internal", "is", "isolated", "lazy", "let", "macro",
      "mutating", "nonisolated", "nonmutating", "nonsending", "open", "operator", "optional",
      "override", "package", "postfix", "precedencegroup", "prefix", "private", "protocol",
      "public", "repeat", "required", "return", "self", "sending", "set", "some", "static",
      "struct", "subscript", "switch", "try", "typealias", "unowned", "unowned(safe)",
      "unowned(unsafe)", "unsafe", "var", "weak", "while", "willSet", "yield",
      // these are named nodes rather than anonymous tokens (either external scanner tokens, or
      // rules that match a single keyword, like `inheritance_modifier: $ => "final"`)
      "catch_keyword", "default_keyword", "throw_keyword", "throws", "where_keyword",
      "inheritance_modifier", "self_expression", "super_expression")

    keywords.map(_ -> always(keywordStyle)).toMap ++ Map[String, Styler](
    "comment" -> always(commentStyle),
    "multiline_comment" -> always(commentStyle),

    "integer_literal" -> always(constantStyle),
    "line_string_literal" -> always(stringStyle),
    "raw_str_end_part" -> always(stringStyle),

    "true" -> always(constantStyle),
    "false" -> always(constantStyle),
    "nil_literal" -> always(constantStyle),

    // "&&" -> always(keywordStyle),
    // "||" -> always(keywordStyle),
    // "??" -> always(keywordStyle),
    // "==" -> always(keywordStyle),
    // "@" -> always(keywordStyle),

    "type_identifier" -> always(typeStyle),
    "simple_identifier" -> (scopes => scopes.head match {
      case "function_declaration" => functionStyle
      case "call_expression" => functionStyle
      case "navigation_suffix" => functionStyle
      case "array_literal" => typeStyle
      case "enum_entry" => typeStyle
      case _ => variableStyle
    })
    )
  }

  // `///` comments are doc comments
  override def docComments = Map("comment" -> "///")

  override def syntaxes = Map(
    "comment" -> (_ => Syntax.LineComment),
    "multiline_comment" -> (_ => Syntax.BlockComment),

    "integer_literal" -> (_ => Syntax.OtherLiteral),
    "line_string_literal" -> (_ => Syntax.StringLiteral),
    "raw_str_end_part" -> (_ => Syntax.HereDocLiteral),
  )

  override def mkParagrapher (syntax :Syntax) =
    if (syntax != HD) super.mkParagrapher(syntax)
    else new Paragrapher(syntax, buffer) {
      override def isDelim (row :Int) = super.isDelim(row) || {
        val ln = line(row)
        (ln.syntaxAt(0) != HD) || (ln.syntaxAt(ln.length-1) != HD)
      }
    }

  import BlockIndenter._
  override protected def createIndenter () = new BlockIndenter(config, Seq(
    new LambdaBlockRule(" in"),
    new AlignUnderDotRule()
  ))

  override protected def canAutoFill (p :Loc) :Boolean =
    super.canAutoFill(p) || (buffer.syntaxNear(p) == HD)

  override val commenter = new Commenter() {
    override def linePrefix  = "//"
    override def blockPrefix = "*"
    override def blockOpen   = "/*"
    override def blockClose  = "*/"
    override def docOpen     = "/**"
    override def docPrefix   = "///"
  }

  // TODO: more things!
}
