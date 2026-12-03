//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.major

import moped._
import moped.code.{CodeConfig, Commenter, BlockIndenter}
import moped.grammar._

@Major(name="moonbit",
       tags=Array("code", "project", "moonbit"),
       pats=Array(".*\\.mbt"),
       desc="A major editing mode for MoonBit source files.")
class MoonbitMode (env :Env) extends SitterCodeMode(env) {
  import CodeConfig._

  // the grammar is vendored as a git submodule (native/tree-sitter-moonbit) and built by the
  // buildTreeSitterGrammars sbt task, as it's not published as a Java artifact
  override def langId = Sitter.loadNative("moonbit", "tree_sitter_moonbit")

  override def styles = {
    // keywords the grammar exposes as anonymous tokens (taken from its node-types.json, minus
    // literal prefixes like `b"` and `re"`); a few soft keywords (e.g. `defer` in some positions)
    // parse as plain `lowercase_identifier`s and so go unstyled; local to this method rather than
    // a class-level val because SitterCodeMode's constructor calls `styles` before our fields are
    // initialized
    val keywords = Set(
      "all", "and", "as", "async", "break", "catch", "const", "continue", "declare", "defer",
      "derive", "else", "enum", "errdefer", "extend", "extenum", "extern", "first", "fn",
      "fnalias", "for", "guard", "guard!", "if", "impl", "import", "in", "is", "let", "letrec",
      "lexmatch", "lexmatch?", "lexscan", "longest", "loop", "match", "mut", "nobreak",
      "nocancel", "noraise", "not", "open", "package", "priv", "proof_assert", "proof_let", "pub",
      "raise", "readonly", "return", "struct", "suberror", "test", "trait", "traitalias", "try",
      "type", "typealias", "using", "where", "while", "with")

    keywords.map(_ -> always(keywordStyle)).toMap ++ Map[String, Styler](
      "comment" -> always(commentStyle),
      "block_comment" -> always(commentStyle),

      // string literals contain `string_fragment` children and (for interpolated strings)
      // `interpolator` children; the latter's identifiers are styled as usual, over the string style
      "string_literal" -> always(stringStyle),
      "string_interpolation" -> always(stringStyle),
      "multiline_string_literal" -> always(stringStyle),
      "bytes_literal" -> always(stringStyle),
      "regex_literal" -> always(stringStyle),
      "char_literal" -> always(constantStyle),
      "byte_literal" -> always(constantStyle),
      "byte_escape_literal" -> always(constantStyle),
      "integer_literal" -> always(constantStyle),
      "double_literal" -> always(constantStyle),
      "float_literal" -> always(constantStyle),
      "true" -> always(constantStyle),
      "false" -> always(constantStyle),

      // `#derive(...)`, `#deprecated`, etc.; the identifiers inside are left unstyled (see below)
      // so the whole attribute keeps this style
      "attribute" -> always(preprocessorStyle),

      // `@pkg` in `@pkg.name` references
      "package_identifier" -> always(moduleStyle),
      "loop_label" -> always(constantStyle),

      "uppercase_identifier" -> (scopes =>
        if (scopes.contains("attribute")) null
        else scopes.head match {
          case "const_definition" => constantStyle
          // types, type definitions, enum constructors (both definitions and uses) and traits
          case _ => typeStyle
        }),
      // `.Name` in `@pkg.Name`
      "dot_uppercase_identifier" -> always(typeStyle),

      "lowercase_identifier" -> (scopes =>
        if (scopes.contains("attribute")) null
        else scopes match {
          case "function_identifier" :: _ => functionStyle
          case "method_expression" :: _ => functionStyle
          // `name(...)`; arguments are wrapped in `argument` nodes, so this is just the callee
          case "qualified_identifier" :: "apply_expression" :: _ => functionStyle
          case _ => variableStyle
        }),
      // `.name` in `@pkg.name(...)` (a qualified_identifier) and `x.name(...)`/`x.name` (a
      // dot_identifier)
      "dot_lowercase_identifier" -> (scopes => scopes match {
        case "qualified_identifier" :: "apply_expression" :: _ => functionStyle
        case "dot_identifier" :: "dot_apply_expression" :: _ => functionStyle
        case "dot_identifier" :: "dot_dot_apply_expression" :: _ => functionStyle
        case _ => variableStyle
      }),
    )
  }

  // `///` comments are doc comments; `///|` lines (which `moon fmt` puts before every top-level
  // definition) are block separators that also start a doc comment, which the commenter handles
  // by treating `///|` as the doc "open" delimiter (see below)
  override def docComments = Map("comment" -> "///")

  override def syntaxes = Map(
    "comment" -> (_ => Syntax.LineComment),
    "block_comment" -> (_ => Syntax.BlockComment),
    "string_literal" -> (_ => Syntax.StringLiteral),
    "string_interpolation" -> (_ => Syntax.StringLiteral),
    "multiline_string_literal" -> (_ => Syntax.StringLiteral),
    "bytes_literal" -> (_ => Syntax.StringLiteral),
    "regex_literal" -> (_ => Syntax.StringLiteral),
    "char_literal" -> (_ => Syntax.OtherLiteral),
    "integer_literal" -> (_ => Syntax.OtherLiteral),
    "double_literal" -> (_ => Syntax.OtherLiteral),
    "float_literal" -> (_ => Syntax.OtherLiteral),
  )

  // MoonBit has no statement terminators, so the C-like continued-statement rules (which indent
  // any line following one that doesn't end in `;`) don't apply; plain block indentation (plus
  // aligning `.method()` chains) covers most code
  override protected def createIndenter () = new BlockIndenter(config, Seq(
    new BlockIndenter.AlignUnderDotRule()
  ))

  override val commenter = new Commenter() {
    override def linePrefix = "//"
    override def docPrefix = "///"
    // a bare `///|` at the top of a doc paragraph is left alone when filling, rather than having
    // the `|` merged into the text
    override def docOpen = "///|"
  }
}
