//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.project

import org.eclipse.lsp4j.jsonrpc.services.ServiceEndpoints
import org.junit._

class LangClientTest {

  // lsp4j scans the local service for @JsonRequest/@JsonNotification methods when the launcher is
  // created, and throws "Duplicate RPC method" if Scala 3 synthesized an annotated mixin forwarder
  // for one of LanguageClient's default methods (see the NOTE in LangClient); this catches a new
  // lsp4j version adding a default method that LangClient doesn't yet override
  @Test def testNoDuplicateRpcMethods () :Unit = {
    for (clazz <- Seq(
      classOf[LangClient],
      classOf[ScalaLangClient],
      classOf[SwiftLangClient],
      classOf[EclipseLangClient],
      classOf[MoonbitLangClient],
      classOf[moped.typescript.TypeScriptLangClient],
      classOf[moped.code.DartLangClient],
    )) ServiceEndpoints.getSupportedMethods(clazz)
  }
}
