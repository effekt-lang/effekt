package effekt

import com.google.gson.{Gson, GsonBuilder, JsonElement, JsonParser}
import effekt.Intelligence.{BindingInfo, BindingKind, BindingOrigin, Code, LSPLocation, HoleItemKind, LSPPosition, LSPRange, NaturalLanguage, ScopeInfo, ScopeKind, TermBinding, TypeBinding}
import munit.FunSuite
import org.eclipse.lsp4j.{ClientCapabilities, CodeAction, DefinitionCapabilities, LocationLink, CodeActionContext, CodeActionKind, CodeActionParams, Command, DefinitionParams, Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, DidChangeConfigurationParams, DidChangeTextDocumentParams, DidCloseTextDocumentParams, DidOpenTextDocumentParams, DidSaveTextDocumentParams, DocumentSymbol, DocumentSymbolParams, Hover, HoverParams, InitializeParams, InitializeResult, InlayHint, InlayHintKind, InlayHintParams, Location, MarkupContent, MessageActionItem, MessageParams, Position, PublishDiagnosticsCapabilities, PublishDiagnosticsParams, Range, ReferenceContext, ReferenceParams, SaveOptions, ServerCapabilities, SetTraceParams, ShowMessageRequestParams, SymbolInformation, SymbolKind, TextDocumentClientCapabilities, TextDocumentContentChangeEvent, TextDocumentItem, TextDocumentSyncKind, TextDocumentSyncOptions, TextEdit, VersionedTextDocumentIdentifier, WorkspaceEdit}
import org.eclipse.lsp4j.jsonrpc.messages
import org.eclipse.lsp4j.jsonrpc.services.ServiceEndpoints

import java.io.{PipedInputStream, PipedOutputStream}
import java.util
import java.util.concurrent.CompletableFuture
import scala.collection.mutable
import scala.collection.mutable.Queue
import scala.jdk.CollectionConverters.*

class LSPTests extends FunSuite {
  // Import the extension method for String
  import TextDocumentSyntax.*

  // Test helpers
  //
  //

  /**
   * @param compileOnChange The server currently uses `compileOnChange = false` by default, but we set it to `true` for testing
   *                        because we would like to switch to `didChange` events once we have working caching for references.
   */
  def withClientAndServer(compileOnChange: Boolean)(testBlock: (MockLanguageClient, Server) => Unit): Unit = {
    val driver = new Driver {}
    val config = EffektConfig(Seq("--server"))
    config.verify()

    val clientIn = new PipedInputStream()
    val clientOut = new PipedOutputStream()
    val serverIn = new PipedInputStream(clientOut)
    val serverOut = new PipedOutputStream(clientIn)

    val server = new Server(config, compileOnChange)

    val mockClient = new MockLanguageClient()
    server.connect(mockClient)

    val launcher = server.launch(_ => mockClient, serverIn, serverOut)

    testBlock(mockClient, server)
  }

  def withClientAndServer(testBlock: (MockLanguageClient, Server) => Unit): Unit = {
    withClientAndServer(true)(testBlock)
  }

  def codeActionsAt(server: Server, textDoc: TextDocumentItem, position: Position): List[CodeAction] = {
    val params = new CodeActionParams(textDoc.versionedTextDocumentIdentifier, new Range(position, position), new CodeActionContext(util.List.of()))
    server.codeAction(params).get().asScala.toList.map { action => action.getRight }
  }

  /** The code action `title` is offered at the `↑` in `before`, and gives `after`. */
  def assertCodeAction(title: String, kind: String)(before: String, after: String)(using munit.Location): Unit =
    withClientAndServer { (client, server) =>
      val (textDoc, position) = before.textDocumentAndPosition
      server.didOpen(new DidOpenTextDocumentParams(textDoc))

      codeActionsAt(server, textDoc, position).filter { action => action.getTitle == title } match {
        case List(action) =>
          assertEquals(action.getKind, kind)
          assertNoDiff(textDoc.applyEdits(action.getEdit.getChanges.get(textDoc.getUri).asScala.toSeq), after.stripMargin)
        case actions =>
          fail(s"Should be offered once: '${title}', but is offered ${actions.size} times")
      }
    }

  /** Normalize the output of the IR by replacing the generated identifiers and stripping all whitespace
   */
  def normalizeIRString(ir: String): String = {
    ir.replaceAll("_\\d+", "_whatever")
      .replaceAll("\\s+", "")
  }

  def assertIREquals(ir: String, expected: String): Unit = {
    val normalizedIR = normalizeIRString(ir)
    val normalizedExpected = normalizeIRString(expected)
    assertEquals(normalizedIR, normalizedExpected)
  }

  // Fixtures
  //
  //

  val helloWorld = raw"""
                        |def main() = { println("Hello, world!") }
                        |""".textDocument

  val helloEffekt = raw"""
                        |def main() = { println("Hello, Effekt!") }
                        |"""

  // LSP: lifecycle events
  //
  //

  /**
   * We declare the JSON-RPC methods explicitly, see the comment on [[Server]].
   * This test checks that the names are correct and that we're not implementing things twice.
   */
  test("Server advertises exactly the implemented JSON-RPC methods") {
    val advertised = ServiceEndpoints.getSupportedMethods(classOf[Server]).keySet.asScala.toSet
    val expected = Set(
      "initialize",
      "initialized",
      "shutdown",
      "exit",
      "$/setTrace",
      "textDocument/didOpen",
      "textDocument/didChange",
      "textDocument/didSave",
      "textDocument/didClose",
      "textDocument/hover",
      "textDocument/definition",
      "textDocument/references",
      "textDocument/documentSymbol",
      "textDocument/codeAction",
      "textDocument/inlayHint",
      "workspace/didChangeConfiguration",
      "workspace/didChangeWatchedFiles",
    )
    assertEquals(advertised, expected)
  }

  test("Initialization works") {
    withClientAndServer { (client, server) =>
      val initializeResult = server.initialize(new InitializeParams()).get()
      val expectedCapabilities = new ServerCapabilities()
      expectedCapabilities.setHoverProvider(true)
      expectedCapabilities.setDefinitionProvider(true)
      expectedCapabilities.setReferencesProvider(true)
      expectedCapabilities.setDocumentSymbolProvider(true)
      expectedCapabilities.setCodeActionProvider(true)
      expectedCapabilities.setInlayHintProvider(true)

      val saveOptions = new SaveOptions()
      saveOptions.setIncludeText(true)

      val syncOptions = new TextDocumentSyncOptions();
      syncOptions.setOpenClose(true);
      syncOptions.setChange(TextDocumentSyncKind.Full);
      syncOptions.setSave(saveOptions);
      expectedCapabilities.setTextDocumentSync(syncOptions);

      assertEquals(initializeResult, new InitializeResult(expectedCapabilities))
    }
  }

  // Regression test: https://github.com/effekt-lang/effekt/issues/1041
  test("Initialization with initializationOptions set to null does not crash") {
    withClientAndServer { (client, server) =>
      val params = new InitializeParams()
      params.setInitializationOptions(JsonParser.parseString("null"))
      server.initialize(params).get()
    }
  }

  test("didOpen yields empty diagnostics") {
    withClientAndServer { (client, server) =>
      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(helloWorld)
      server.didOpen(didOpenParams)

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, Seq(new PublishDiagnosticsParams(helloWorld.getUri, new util.ArrayList())))
    }
  }

  // Diagnostics
  //
  //

  for (example <- List(
    "missing_include", "invalid_region", "assign_constant", "assign_parameter", "assign_block",
    "unknown_operation", "type_variable_arguments", "alias_too_few_arguments", "alias_too_many_arguments", "missing_function",
    "empty_interface_alias", "multiple_interface_alias", "effect_alias_too_few_arguments", "effect_alias_too_many_arguments", "missing_effect",
    "empty_interface_alias_body_error", "empty_interface_operation", "unknown_operation_after_interface_error"
  )) {
    test(s"definitions remain available after Namer errors in $example") {
      withClientAndServer { (client, server) =>
        val input = java.nio.file.Files.readString(java.nio.file.Paths.get(s"examples/neg/namer/recovery/$example.effekt"))
        val text = input + "\ndef destination(): Unit = ()\ndef query(): Unit = destination()\n"
        val textDoc = text.textDocument
        val lines = text.linesIterator.toVector
        val declaration = new Position(lines.indexWhere(_.startsWith("def destination")), 4)
        val cursor = new Position(lines.size - 1, lines.last.indexOf("destination"))
        server.didOpen(new DidOpenTextDocumentParams(textDoc))

        val diagnostics = client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala)
        assert(diagnostics.nonEmpty)
        assert(diagnostics.forall(_.getSource == "effekt [namer]"))

        given effekt.context.Context = server.context
        val compiler = server.context.compiler
        val src = server.sources(textDoc.getUri)
        val checked = compiler.ParserUntilTyper(src).get
        assert(server.context.messaging.hasErrors)
        assert(server.context.functionTypeOption(checked.mod.terms("destination").head).isEmpty)

        // Repeated position queries must use the same tree and retain the resolved symbols.
        for (_ <- 0 until 2) {
          val definitions = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, cursor)).get().getLeft
          assertEquals(definitions.size(), 1)
          assertEquals(definitions.get(0).getUri, textDoc.getUri)
          assertEquals(definitions.get(0).getRange.getStart, declaration)
          assert(compiler.getAST(src).get eq checked.tree)
        }
        assert(compiler.Frontend(src).isEmpty)
        // Other editor requests must tolerate missing types and operation symbols too.
        server.documentSymbol(new DocumentSymbolParams(textDoc.versionedTextDocumentIdentifier)).get()
        server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)).get()
        if (example == "alias_too_few_arguments" || example == "alias_too_many_arguments") {
          val parameterLine = lines.indexWhere(_.startsWith("def f(value:"))
          val parameterCursor = new Position(parameterLine, lines(parameterLine).indexOf("value"))
          val hover = server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, parameterCursor)).get()
          val expected = if (example == "alias_too_few_arguments") "value: ?" else "value: Int"
          val contents = hover.getContents.getRight.getValue
          assert(contents.contains(expected), clues(contents))
        }
        if (example == "missing_effect") {
          val effectLine = lines.indexWhere(_.contains("do missingEffect"))
          val effectCursor = new Position(effectLine, lines(effectLine).indexOf("missingEffect"))
          val definitions = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, effectCursor)).get().getLeft
          assert(definitions.isEmpty)
        }
      }
    }
  }

  for (linkSupport <- List(false, true)) {
    test(s"unresolved names have no definition and naming resumes after edits (links=$linkSupport)") {
      withClientAndServer { (client, server) =>
        val definitionCapabilities = new DefinitionCapabilities()
        definitionCapabilities.setLinkSupport(linkSupport)
        val textCapabilities = new TextDocumentClientCapabilities()
        textCapabilities.setDefinition(definitionCapabilities)
        val capabilities = new ClientCapabilities()
        capabilities.setTextDocument(textCapabilities)
        val initializeParams = new InitializeParams()
        initializeParams.setCapabilities(capabilities)
        server.initialize(initializeParams).get()

        val (textDoc, positions) = raw"""
          |def destination(): Unit = ()
          |    ↑
          |def main(): Unit = {
          |  missing()
          |  ↑
          |  destination()
          |  ↑
          |}
          |""".textDocumentAndPositions
        server.didOpen(new DidOpenTextDocumentParams(textDoc))
        assert(client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala).exists(_.getSeverity == DiagnosticSeverity.Error))

        val missing = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, positions(1))).get()
        assert(if (missing.isLeft) missing.getLeft.isEmpty else missing.getRight.isEmpty)
        val found = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, positions(2))).get()
        val target = if (linkSupport) found.getRight.get(0).getTargetSelectionRange else found.getLeft.get(0).getRange
        assertEquals(target.getStart, positions(0))

        given effekt.context.Context = server.context
        val compiler = server.context.compiler
        val before = compiler.getAST(server.sources(textDoc.getUri)).get
        val (updated, change) = textDoc.changeTo(textDoc.getText.replace("missing()", "()"))
        val changeParams = new DidChangeTextDocumentParams()
        changeParams.setTextDocument(updated.versionedTextDocumentIdentifier)
        changeParams.setContentChanges(util.List.of(change))
        server.didChange(changeParams)
        assert(client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala).isEmpty)

        val checked = compiler.ParserUntilTyper(server.sources(textDoc.getUri)).get
        assert(!server.context.messaging.hasErrors)
        assert(!(checked.tree eq before))
        assert(server.context.functionTypeOption(checked.mod.terms("destination").head).nonEmpty)
        assert(compiler.Frontend(server.sources(textDoc.getUri)).nonEmpty)
      }
    }
  }

  for (example <- List(
    "must_box_function", "must_box_existing_obj", "must_box_new_obj", "must_box_recovery",
    "must_box_block_param", "must_box_block_param_nullary", "must_box_capability", "must_box_region",
    "must_box_resume", "constructor_as_value"
  )) {
    test(s"definitions remain available after unbox errors in $example") {
      withClientAndServer { (client, server) =>
        val input = java.nio.file.Files.readString(java.nio.file.Paths.get(s"examples/neg/$example.effekt"))
        val text = input + "\ndef destination(): Unit = ()\ndef query(): Unit = destination()\n"
        val textDoc = text.textDocument
        val lines = text.linesIterator.toVector
        val declaration = new Position(lines.indexWhere(_.startsWith("def destination")), 4)
        val cursor = new Position(lines.size - 1, lines.last.indexOf("destination"))
        server.didOpen(new DidOpenTextDocumentParams(textDoc))

        val diagnostics = client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala)
        assert(diagnostics.nonEmpty)
        assert(diagnostics.forall(_.getSource == "effekt [unbox]"))
        for (_ <- 0 until 2) {
          val definitions = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, cursor)).get().getLeft
          assertEquals(definitions.size(), 1)
          assertEquals(definitions.get(0).getUri, textDoc.getUri)
          assertEquals(definitions.get(0).getRange.getStart, declaration)
        }

        if (example == "must_box_recovery") {
          val actionDeclaration = new Position(lines.indexWhere(_.startsWith("def action")), 4)
          for (reference <- List("val first = action", "def run() = action()", "val last = action")) {
            val line = lines.indexWhere(_.contains(reference))
            val action = new Position(line, lines(line).lastIndexOf("action"))
            val definitions = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, action)).get().getLeft
            assertEquals(definitions.size(), 1)
            assertEquals(definitions.get(0).getRange.getStart, actionDeclaration)
          }
        }

        given effekt.context.Context = server.context
        val compiler = server.context.compiler
        val src = server.sources(textDoc.getUri)
        val checked = compiler.ParserUntilTyper(src).get
        assert(server.context.messaging.hasErrors)
        assert(compiler.getAST(src).get eq checked.tree)
        assert(server.context.functionTypeOption(checked.mod.terms("destination").head).isEmpty)
        assert(compiler.Frontend(src).isEmpty)
      }
    }
  }

  test("definitions remain available after unbox inference errors") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = raw"""
        |def destination(): Unit = ()
        |    ↑
        |def main(): Unit = {
        |  val value = destination
        |              ↑
        |  val callback = box destination
        |  callback()
        |  ()
        |}
        |""".textDocumentAndPositions
      server.didOpen(new DidOpenTextDocumentParams(textDoc))
      val diagnostics = client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala)
      assert(diagnostics.nonEmpty)
      assert(diagnostics.forall(_.getSource == "effekt [unbox]"))
      val definitions = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, positions(1))).get().getLeft
      assertEquals(definitions.size(), 1)
      assertEquals(definitions.get(0).getRange.getStart, positions(0))

      given effekt.context.Context = server.context
      val checked = server.context.compiler.ParserUntilTyper(server.sources(textDoc.getUri)).get
      val trees = source.Tree.subtrees(checked.tree)
      // The callback call is implicitly unboxed: retain this transformation despite the earlier error.
      assert(trees.exists { case _: effekt.source.Unbox => true; case _ => false })
      assert(server.context.messaging.hasErrors)
      assert(server.context.functionTypeOption(checked.mod.terms("main").head).isEmpty)
    }
  }

  test("type errors retain inferred types, IDE queries, and cached tree identity") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = raw"""
        |def identity[A](x: A): A = x
        |    ↑
        |def main(): Unit = {
        |  val result = identity(41)
        |               ↑
        |  println(result)
        |          ↑
        |  val broken: Int = "not an integer"
        |  ()
        |}
        |""".textDocumentAndPositions
      server.didOpen(new DidOpenTextDocumentParams(textDoc))

      val errors = client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala)
      assertEquals(errors.count(_.getSeverity == DiagnosticSeverity.Error), 1)
      assert(errors.exists(_.getMessage.getLeft.contains("Expected Int but got String")))

      given effekt.context.Context = server.context
      val compiler = server.context.compiler
      val src = server.sources(textDoc.getUri)
      server.context.messaging.clear()
      val checked = compiler.ParserUntilTyper(src).get
      assert(server.context.messaging.hasErrors)
      val typingMessages = server.context.messaging.get

      val definitions = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, positions(1))).get().getLeft
      assertEquals(definitions.size(), 1)
      assertEquals(definitions.get(0).getRange.getStart, positions(0))
      val hover = server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, positions(2))).get()
      assert(hover.getContents.getRight.getValue.contains("result: Int"))
      val references = server.references(new ReferenceParams(textDoc.versionedTextDocumentIdentifier, positions(2), new ReferenceContext(false))).get()
      assertEquals(references.size(), 1)

      server.context.messaging.clear()
      val cached = compiler.ParserUntilTyper(src).get
      assert(checked.tree eq cached.tree)
      assertEquals(server.context.messaging.get, typingMessages)
      assert(compiler.Frontend(src).isEmpty)

    }
  }

  test("a resolved overload remains selected after a later type error") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = raw"""
        |def f(x: Int): Int = x
        |    ↑
        |def f(x: Bool): Bool = x
        |def main(): Unit = {
        |  val result = f(41)
        |               ↑
        |  println(result)
        |          ↑
        |  val broken: Int = "not an integer"
        |  ()
        |}
        |""".textDocumentAndPositions
      server.didOpen(new DidOpenTextDocumentParams(textDoc))

      val errors = client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala)
      assertEquals(errors.count(_.getSeverity == DiagnosticSeverity.Error), 1)
      val definitions = server.definition(new DefinitionParams(textDoc.versionedTextDocumentIdentifier, positions(1))).get().getLeft
      assertEquals(definitions.size(), 1)
      assertEquals(definitions.get(0).getRange.getStart, positions(0))
      val hover = server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, positions(2))).get()
      assert(hover.getContents.getRight.getValue.contains("result: Int"))
    }
  }

  for ((outcome, overloads, argument) <- List(
    ("failed", "def f(x: Int, y: Bool): Int = x\ndef f(x: Int, y: String): Int = x", "1, ()"),
    ("ambiguous", "def f[A](x: A): A = x\ndef f(x: Int): Int = x", "if (true) { 1 } else { 2 }")
  )) {
    test(s"$outcome overload resolution retains earlier types without committing candidate annotations") {
      withClientAndServer { (client, server) =>
        val (textDoc, cursor) = s"""
          |$overloads
          |def main(): Unit = {
          |  val before = 41
          |  println(before)
          |          ↑
          |  f($argument)
          |  ()
          |}
          |""".textDocumentAndPosition
        server.didOpen(new DidOpenTextDocumentParams(textDoc))

        val errors = client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala)
        assertEquals(errors.count(_.getSeverity == DiagnosticSeverity.Error), 1)
        val message = errors.find(_.getSeverity == DiagnosticSeverity.Error).get.getMessage.getLeft
        assert(message.contains(if (outcome == "failed") "Cannot typecheck call" else "Ambiguous overload"))
        val hover = server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)).get()
        assert(hover.getContents.getRight.getValue.contains("before: Int"))

        given effekt.context.Context = server.context
        val checked = server.context.compiler.ParserUntilTyper(server.sources(textDoc.getUri)).get
        assert(server.context.messaging.hasErrors)
        val trees = source.Tree.subtrees(checked.tree)
        val literal = trees.collectFirst { case l: effekt.source.Literal if l.value == 1L => l }.get
        assert(server.context.inferredTypeOption(literal).isEmpty)
      }
    }
  }

  test("a type error in one definition retains the types of all others and an error-free prefix") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = raw"""
        |def one(x: Int): Int = x
        |def broken() = {
        |  val before = 1
        |      ↑
        |  one(1, 2)
        |}
        |def usesBroken() = {
        |  val beforeUse = 2
        |      ↑
        |  broken()
        |}
        |namespace inner {
        |  def later() = {
        |    val unrelated = 3
        |        ↑
        |    unrelated
        |  }
        |}
        |def main() = ()
        |""".textDocumentAndPositions
      server.didOpen(new DidOpenTextDocumentParams(textDoc))

      val errors = client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala)
      assertEquals(errors.count(_.getSeverity == DiagnosticSeverity.Error), 1)
      assert(errors.exists(_.getMessage.getLeft.contains("Wrong number of arguments to one")))

      for ((position, expected) <- positions.zip(List("before: Int", "beforeUse: Int", "unrelated: Int"))) {
        val hover = server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, position)).get()
        assert(hover.getContents.getRight.getValue.contains(expected))
      }
    }
  }

  test("main function return type") {
    withClientAndServer { (client, server) =>
      val (textDoc, range) = raw"""
                                |def main() = 1
                                |↑            ↑
                                |""".stripMargin.textDocumentAndRange

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [typer]")
      diagnostic.setMessage("Main must return Unit, please use `exit(n)` to return an error code.")

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, expected)
    }
  }

  test("exactly one main function") {
    withClientAndServer { (client, server) =>
      val (textDoc, range) = raw"""
                                |def main() = println("hello")
                                |↑
                                |def main() = 42
                                |              ↑
                                |""".stripMargin.textDocumentAndRange

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [typer]")
      diagnostic.setMessage("Multiple main functions defined: test::main, test::main")

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, expected)
    }
  }

  test("no unhandled effects in main function") {
    withClientAndServer { (client, server) =>
      val (textDoc, range) = raw"""
                                |effect Eff(): Unit
                                |def main() = {
                                |  do Eff()
                                |  ↑      ↑
                                |}
                                |""".stripMargin.textDocumentAndRange

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [typer]")
      diagnostic.setMessage("Effect Eff is not allowed in this context.\n  * note: main cannot have effects.")

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, expected)
    }
  }

  test("setTrace is implemented") {
    withClientAndServer { (client, server) =>
      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(helloWorld)
      server.didOpen(didOpenParams)

      val params = SetTraceParams("off")
      server.setTrace(params)
    }
  }

  // LSP: Changes to text documents
  //
  //

  test("didOpen yields error diagnostics") {
    withClientAndServer { (client, server) =>
      val (textDoc, range) = raw"""
                       |val x: Int = "String"
                       |             ↑      ↑
                       |""".textDocumentAndRange

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [typer]")
      diagnostic.setMessage("Expected Int but got String.")

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, expected)
    }
  }

  def initializeWithRelatedInformation(server: Server): Unit = {
    val publishDiagnostics = new PublishDiagnosticsCapabilities()
    publishDiagnostics.setRelatedInformation(true)
    val textDocument = new TextDocumentClientCapabilities()
    textDocument.setPublishDiagnostics(publishDiagnostics)
    val capabilities = new ClientCapabilities()
    capabilities.setTextDocument(textDocument)
    val initializeParams = new InitializeParams()
    initializeParams.setCapabilities(capabilities)
    server.initialize(initializeParams).get()
  }

  test("an overload search's candidates are part of its message in LSP") {
    withClientAndServer { (client, server) =>
      val (textDoc, List(call)) = raw"""
                       |def f(x: Int): Int = x
                       |def f(x: Bool): Bool = x
                       |def main() = f("a")
                       |             ↑↑↑↑↑↑
                       |""".textDocumentAndRanges: @unchecked

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(call)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [typer]")
      diagnostic.setMessage(
        """Cannot typecheck call.
          |  There are multiple overloads, which all fail to check:
          |  * test::f of type Int => Int
          |    Expected Int but got String.
          |  * test::f of type Bool => Bool
          |    Expected Bool but got String.""".stripMargin)

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      assertEquals(client.receivedDiagnostics(), expected)
    }
  }

  test("an overload search's candidates are also its related information in LSP, if the client shows it") {
    withClientAndServer { (client, server) =>
      initializeWithRelatedInformation(server)

      val textDoc = raw"""
                       |def f(x: Int): Int = x
                       |def f(x: Bool): Bool = x
                       |def main() = f("a")
                       |""".textDocument
      def range(line: Int, from: Int, to: Int) = new Range(new Position(line, from), new Position(line, to))
      def at(r: Range, text: String) = new DiagnosticRelatedInformation(new Location("file://test.effekt", r), text)

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range(3, 13, 19))
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [typer]")
      diagnostic.setMessage(
        """Cannot typecheck call.
          |  There are multiple overloads, which all fail to check:
          |  * test::f of type Int => Int
          |    Expected Int but got String.
          |  * test::f of type Bool => Bool
          |    Expected Bool but got String.""".stripMargin)
      diagnostic.setRelatedInformation(util.List.of(
        at(range(1, 4, 5), "candidate: test::f of type Int => Int"),
        at(range(3, 15, 18), "test::f of type Int => Int: Expected Int but got String."),
        at(range(2, 4, 5), "candidate: test::f of type Bool => Bool"),
        at(range(3, 15, 18), "test::f of type Bool => Bool: Expected Bool but got String.")))

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      assertEquals(client.receivedDiagnostics(), expected)
    }
  }

  test("a diagnostic's helps are also its related information in LSP, if the client shows it") {
    withClientAndServer { (client, server) =>
      initializeWithRelatedInformation(server)

      val (textDoc, range) = raw"""
                       |def bar(f: (Int, Int) => Bool) = ()
                       |           ↑                ↑
                       |""".textDocumentAndRange

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [namer]")
      diagnostic.setMessage(
        """Expected value type, but got a second-class function type (Int, Int) => Bool.
          |  * help: Did you mean to use braces in order to receive a block type `(Int, Int) => Bool`?
          |  * help: Did you mean to use a first-class, boxed function type `(Int, Int) => Bool at {}`?""".stripMargin)
      diagnostic.setRelatedInformation(util.List.of(
        new DiagnosticRelatedInformation(new Location("file://test.effekt", range),
          "help: Did you mean to use braces in order to receive a block type `(Int, Int) => Bool`?"),
        new DiagnosticRelatedInformation(new Location("file://test.effekt", range),
          "help: Did you mean to use a first-class, boxed function type `(Int, Int) => Bool at {}`?")))

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      assertEquals(client.receivedDiagnostics(), expected)
    }
  }

  test("a diagnostic without subdiagnostics has no related information in LSP") {
    withClientAndServer { (client, server) =>
      initializeWithRelatedInformation(server)

      val (textDoc, range) = raw"""
                       |val x: Int = "String"
                       |             ↑      ↑
                       |""".textDocumentAndRange

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [typer]")
      diagnostic.setMessage("Expected Int but got String.")

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      assertEquals(client.receivedDiagnostics(), expected)
    }
  }

  test("a diagnostic's help is part of the diagnostic itself in LSP") {
    withClientAndServer { (client, server) =>
      val (textDoc, range) = raw"""
                       |def bar(f: (Int, Int) => Bool) = ()
                       |           ↑                ↑
                       |""".textDocumentAndRange

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val diagnostic = new Diagnostic()
      diagnostic.setRange(range)
      diagnostic.setSeverity(DiagnosticSeverity.Error)
      diagnostic.setSource("effekt [namer]")
      diagnostic.setMessage(
        """Expected value type, but got a second-class function type (Int, Int) => Bool.
          |  * help: Did you mean to use braces in order to receive a block type `(Int, Int) => Bool`?
          |  * help: Did you mean to use a first-class, boxed function type `(Int, Int) => Bool at {}`?""".stripMargin)

      val diagnosticsWithError = new util.ArrayList[Diagnostic]()
      diagnosticsWithError.add(diagnostic)

      val expected = List(
        new PublishDiagnosticsParams("file://test.effekt", new util.ArrayList[Diagnostic]()),
        new PublishDiagnosticsParams("file://test.effekt", diagnosticsWithError)
      )

      assertEquals(client.receivedDiagnostics(), expected)
    }
  }

  test("didChange yields empty diagnostics") {
    withClientAndServer { (client, server) =>
      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(helloWorld)
      server.didOpen(didOpenParams)
      // Pop the diagnostics from the queue before changing the document
      val _ = client.receivedDiagnostics()

      val (textDoc, changeEvent) = helloWorld.changeTo(helloEffekt)

      val didChangeParams = new DidChangeTextDocumentParams()
      didChangeParams.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      didChangeParams.setContentChanges(util.Arrays.asList(changeEvent))
      server.didChange(didChangeParams)

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, Seq(new PublishDiagnosticsParams(textDoc.getUri, new util.ArrayList())))
    }
  }

  test("didSave yields empty diagnostics") {
    withClientAndServer { (client, server) =>
      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(helloWorld)
      server.didOpen(didOpenParams)
      // Pop the diagnostics from the queue before changing the document
      val _ = client.receivedDiagnostics()

      val (textDoc, changeEvent) = helloWorld.changeTo(helloEffekt)

      val didSaveParams = new DidSaveTextDocumentParams()
      didSaveParams.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      didSaveParams.setText(textDoc.getText)
      server.didSave(didSaveParams)

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, Seq(new PublishDiagnosticsParams(textDoc.getUri, new util.ArrayList())))
    }
  }


  test("didClose yields empty diagnostics") {
    withClientAndServer { (client, server) =>
      // We use an erroneous example to show that closing the document clears the diagnostics.
      val textDoc = raw"""val x: Int = "String"""".textDocument

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)
      // Pop the diagnostics from the queue before closing the document
      val _ = client.receivedDiagnostics()

      val didCloseParams = new DidCloseTextDocumentParams()
      didCloseParams.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      server.didClose(didCloseParams)

      val diagnostics = client.receivedDiagnostics()
      assertEquals(diagnostics, Seq(new PublishDiagnosticsParams(textDoc.getUri, new util.ArrayList())))
    }
  }

  test("didSave doesn't throw a NullPointerException when text is null") {
    withClientAndServer { (client, server) =>
      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(helloWorld)
      server.didOpen(didOpenParams)
      // Clear any initial diagnostics.
      val _ = client.receivedDiagnostics()

      val didSaveParams = new DidSaveTextDocumentParams()
      didSaveParams.setTextDocument(helloWorld.versionedTextDocumentIdentifier)
      // The text is set to null
      didSaveParams.setText(null)

      server.didSave(didSaveParams)
    }
  }

  // LSP: Hovering
  //
  //

  test("Hovering over symbol shows type information") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) = raw"""
                                |val x: Int = 42
                                |    ↑
                                |""".textDocumentAndPosition
      val hoverContents =
        raw"""|#### Value binder
              |```effekt
              |test::x: Int
              |```
              |""".stripMargin

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  test("Code generated for a declaration is not visible in the editor") {
    // `repr` is derived for `R` and `Void`, at the position of their declarations
    val content = """record R(foo: Int)
                    |         ↑
                    |type Void {}
                    |     ↑
                    |def a(r: R) = r.foo
                    |"""
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = content.textDocumentAndPositions
      val id = textDoc.versionedTextDocumentIdentifier
      server.didOpen(new DidOpenTextDocumentParams(textDoc))

      val hover = server.hover(new HoverParams(id, positions(0))).get()
      assert(hover.getContents.getRight.getValue.contains("foo: Int"))

      val symbols = server.documentSymbol(new DocumentSymbolParams(id)).get().asScala.map(_.getRight.getName).toSet
      assertEquals(symbols, Set("foo", "a", "r"))

      val hints = server.inlayHint(new InlayHintParams(id, new Range(new Position(0, 0), new Position(2, 0)))).get()
      assertEquals(hints.asScala.toList, Nil)

      assertEquals(codeActionsAt(server, textDoc, positions(1)), Nil)
    }
  }

  test("Hovering shows what is written at the cursor") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = raw"""def foo(x: Int) = x
                                      |def a() = [foo(1)]
                                      |           ↑
                                      |def b(x: Int) = [x]
                                      |                 ↑
                                      |def c(n: Int) = println("$${n}")
                                      |                           ↑
                                      |def d() = 1 + 2
                                      |            ↑
                                      |effect ask(): Int
                                      |       ↑
                                      |interface Log { def log(): Int }
                                      |def e(x: Int) = try { do log() } with Log { def log() = x }
                                      |                                                         ↑
                                      |""".textDocumentAndPositions
      server.didOpen(new DidOpenTextDocumentParams(textDoc))

      val hovers = positions.map { position =>
        server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, position)).get().getContents.getRight.getValue
      }
      for ((hover, expected) <- hovers.zip(List("def foo", "x: Int", "n: Int", "def infixPlus", "def ask", "x: Int")))
        assert(hover.contains(expected), hover)
    }
  }

  test("Hovering over documented symbol shows doc comment") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) = raw"""
                                |/// Calculate the answer to the ultimate question of life, the universe, and everything
                                |def calculate() = 42
                                |
                                |def main() = println(calculate())
                                |                     ↑
                                |""".textDocumentAndPosition
      val hoverContents =
        raw"""#### Function
             |```effekt
             |def calculate(): Int / {}
             |```
             | Calculate the answer to the ultimate question of life, the universe, and everything
             |""".stripMargin

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  test("Hovering over documented extern def shows doc comment") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) =
        raw"""
             |/// Calculate the answer to the ultimate question of life, the universe, and everything
             |extern def calculate() at io: Int = default { 42 }
             |
             |def main() = println(calculate())
             |                     ↑
             |""".textDocumentAndPosition
      val hoverContents =
        raw"""#### External function definition
             |```effekt
             |extern def calculate(): Int / {}
             |```
             | Calculate the answer to the ultimate question of life, the universe, and everything
             |""".stripMargin

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  test("Hovering over documented extern type shows doc comment") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) =
        raw"""
             |/// Represents an open TCP connection. Please use linearly!
             |extern type Connection
             |extern def conn(): Connection = default { <> }
             |                   ↑
             |def main() = ()
             |""".textDocumentAndPosition
      val hoverContents =
        raw"""#### External type definition
             |```effekt
             |extern type Connection
             |```
             | Represents an open TCP connection. Please use linearly!
             |""".stripMargin

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  test("Hovering over hole shows inside and outside types") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) = raw"""
                                |def foo(x: Int): Bool = <{ x }>
                                |                          ↑
                                |""".textDocumentAndPosition
      val hoverContents = "Hole of type `Bool`"

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  // TODO: Hovering over a hole should show effects as well!
  test("Hovering over hole doesn't show effects") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) = raw"""
                                |effect raise(): Unit
                                |def foo(x: Int): Int / { raise } = <{ do raise(); 42 }>
                                |                                     ↑
                                |""".textDocumentAndPosition
      val hoverContents = "Hole of type `Int`"

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  test("Hovering over mutable binder without extended description") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) = raw"""
                                |def main() = {
                                |  var foo = 1
                                |       ↑
                                |  <>
                                |}
                                |""".textDocumentAndPosition
      val hoverContents =
        raw"""#### Mutable variable binder
             |```effekt
             |foo: Int
             |```
             |""".stripMargin

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  test("Hovering over mutable binder with extended description") {
    withClientAndServer { (client, server) =>
      val (textDoc, cursor) = raw"""
                                |def main() = {
                                |  var foo = 1
                                |       ↑
                                |  <>
                                |}
                                |""".textDocumentAndPosition
      val hoverContents =
        raw"""#### Mutable variable binder
             |```effekt
             |foo: Int
             |```
             |Like in other languages, mutable variable binders like `foo`
             |can be modified (e.g., `foo = VALUE`) by code that has `foo`
             |in its lexical scope.
             |
             |However, as opposed to other languages, variable binders in Effekt
             |are stack allocated and show the right backtracking behavior in
             |combination with effect handlers.
             |""".stripMargin + "         \n"

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val configParams = new DidChangeConfigurationParams()
      val settings: JsonElement = JsonParser.parseString("""{"effekt": {"showExplanations": true}}""")
      configParams.setSettings(settings)
      server.didChangeConfiguration(configParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, cursor)
      val hover = server.hover(hoverParams).get()

      val expectedHover = new Hover()
      expectedHover.setRange(new Range(cursor, cursor))
      expectedHover.setContents(new MarkupContent("markdown", hoverContents))
      assertEquals(hover, expectedHover)
    }
  }

  test("Hovering works after editing") {
    withClientAndServer { (client, server) =>
      // Initial code
      //
      //

      val (textDoc, firstPos) = raw"""
                                   |val x: Int = 42
                                   |    ↑
                                   |""".textDocumentAndPosition
      val hoverContents =
        raw"""|#### Value binder
              |```effekt
              |test::x: Int
              |```
              |""".stripMargin

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val hoverParams = new HoverParams(textDoc.versionedTextDocumentIdentifier, firstPos)
      val hover = server.hover(hoverParams).get()

      val expectedHover = (pos: Position) => {
        val expectedHover = new Hover()
        expectedHover.setRange(new Range(pos, pos))
        expectedHover.setContents(new MarkupContent("markdown", hoverContents))
        expectedHover
      }
      assertEquals(hover, expectedHover(firstPos))

      // First edit: now we add a blank line in front
      //
      //

      val (newTextDoc, changeEvent) = textDoc.changeTo(
        raw"""
             |
             |val x: Int = 42
             |""".stripMargin
      )
      val secondPos = new Position(firstPos.getLine + 1, firstPos.getCharacter)

      val didChangeParams = new DidChangeTextDocumentParams()
      didChangeParams.setTextDocument(newTextDoc.versionedTextDocumentIdentifier)
      didChangeParams.setContentChanges(util.Arrays.asList(changeEvent))
      server.didChange(didChangeParams)

      val hoverParamsAfterChange = new HoverParams(newTextDoc.versionedTextDocumentIdentifier, secondPos)
      val hoverAfterChange = server.hover(hoverParamsAfterChange).get()

      assertEquals(hoverAfterChange, expectedHover(secondPos))

      // Second edit: we revert the change
      //
      //

      val (revertedTextDoc, revertedChangeEvent) = newTextDoc.changeTo(textDoc.getText)

      val didChangeParamsReverted = new DidChangeTextDocumentParams()
      didChangeParamsReverted.setTextDocument(revertedTextDoc.versionedTextDocumentIdentifier)
      didChangeParamsReverted.setContentChanges(util.Arrays.asList(revertedChangeEvent))
      server.didChange(didChangeParamsReverted)

      val hoverParamsAfterRevert = new HoverParams(revertedTextDoc.versionedTextDocumentIdentifier, firstPos)
      val hoverAfterRevert = server.hover(hoverParamsAfterRevert).get()

      assertEquals(hoverAfterRevert, expectedHover(firstPos))
    }
  }

  // LSP: Document symbols
  //
  //

  test("documentSymbols returns expected symbols") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) =
        raw"""
             |def mySymbol() = <>
             |↑   ↑       ↑      ↑
             |""".textDocumentAndPositions

      val expectedSymbols: List[messages.Either[SymbolInformation, DocumentSymbol]] = List(
        messages.Either.forRight(new DocumentSymbol(
          "mySymbol",
          SymbolKind.Method,
          new Range(positions(0), positions(3)),
          new Range(positions(1), positions(2)),
          "Function",
        ))
      )

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new DocumentSymbolParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      val actualSymbols = server.documentSymbol(params).get()
      assertEquals(actualSymbols, expectedSymbols.asJava)
    }
  }

  // LSP Go to definition
  //
  //

  test("definition returns the name of the definition") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) =
        raw"""
             |def foo() = <>
             |    ↑  ↑
             |def bar() = foo()
             |             ↑
           """.textDocumentAndPositions

      val expectedRange = new Range(positions(0), positions(1))

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new DefinitionParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setPosition(positions(2))

      val definition = server.definition(params).get().getLeft.get(0)
      assertEquals(definition.getRange, expectedRange)
    }
  }

  test("right edge of a reference returns the name of the definition") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) =
        raw"""
             |def foo() = <>
             |    ↑  ↑
             |def bar() = foo()
             |               ↑
             """.textDocumentAndPositions

      val expectedRange = new Range(positions(0), positions(1))

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new DefinitionParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setPosition(positions(2))

      val definition = server.definition(params).get().getLeft.get(0)
      assertEquals(definition.getRange, expectedRange)
    }
  }

  test("definition is a link to the whole declaration, selecting its name, provided the client follows definition links") {
    withClientAndServer { (client, server) =>
      val definitionCapabilities = new DefinitionCapabilities()
      definitionCapabilities.setLinkSupport(true)
      val textDocumentCapabilities = new TextDocumentClientCapabilities()
      textDocumentCapabilities.setDefinition(definitionCapabilities)
      val capabilities = new ClientCapabilities()
      capabilities.setTextDocument(textDocumentCapabilities)
      val initializeParams = new InitializeParams()
      initializeParams.setCapabilities(capabilities)
      server.initialize(initializeParams).get()

      val (textDoc, positions) =
        raw"""
             |/// Does nothing.
             |↑
             |private def foo() = <>
             |            ↑  ↑     ↑
             |def bar() = foo()
             |            ↑  ↑
             |""".textDocumentAndPositions

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new DefinitionParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setPosition(positions(4))

      val links = server.definition(params).get().getRight
      val expected = new LocationLink("file://test.effekt",
        new Range(positions(0), new Position(positions(3).getLine, positions(3).getCharacter + 1)),
        new Range(positions(1), positions(2)),
        new Range(positions(4), positions(5)))
      assertEquals(links, util.List.of(expected))
    }
  }

  // LSP References
  //
  //

  test("references with setIncludeDeclaration include the declaration") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) =
        raw"""
             |def foo() = <>
             |    ↑  ↑
             |def bar() = foo()
             |            ↑  ↑
           """.textDocumentAndPositions

      val expectedReferences: List[Range] = List(
        new Range(positions(0), positions(1)),
        new Range(positions(2), positions(3)),
      )

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new ReferenceParams()
      params.setPosition(positions(0))
      val context = new ReferenceContext()
      context.setIncludeDeclaration(true)
      params.setContext(context)
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)

      val references = server.references(params).get()
      assertEquals(references.asScala.map(_.getRange).toList, expectedReferences)
    }
  }

  /**
   * All marked places, and no others, are references to the same declaration, no matter from which one we ask
   * (or only from the first one, if it is unknown what the others refer to).
   */
  def checkReferences(content: String, onlyFromFirst: Boolean = false): Unit = withClientAndServer { (client, server) =>
    val (textDoc, marked) = content.textDocumentAndRanges
    server.didOpen(new DidOpenTextDocumentParams(textDoc))

    (if onlyFromFirst then marked.take(1) else marked).foreach { range =>
      val params = new ReferenceParams(textDoc.versionedTextDocumentIdentifier, range.getStart, new ReferenceContext(true))
      val found = server.references(params).get().asScala.map(_.getRange).toList
      assertEquals(textDoc.withMarkers(found), textDoc.withMarkers(marked))
      assertEquals(found.size, marked.size, "some are listed more than once")
    }
  }

  test("references cover all kinds of calls") {
    checkReferences(
      raw"""def foo(x: Int) = x
           |    ↑↑↑
           |def hof { f: Int => Int }: Int = f(1)
           |def a() = foo(1) + 2.foo + 3.foo()
           |          ↑↑↑        ↑↑↑     ↑↑↑
           |def b() = hof { foo } + hof { x => foo(x) }
           |                ↑↑↑                ↑↑↑
           |def main() = println(foo(4).show)
           |                     ↑↑↑
           |""")
  }

  test("references cover operators") {
    checkReferences(
      raw"""def infixMinusMinus(a: Int, b: Int) = a
           |    ↑↑↑↑↑↑↑↑↑↑↑↑↑↑↑
           |def main() = println(((1 -- 2) + infixMinusMinus(3, 4)).show)
           |                         ↑↑      ↑↑↑↑↑↑↑↑↑↑↑↑↑↑↑
           |""")
  }

  test("references to a name that starts like an operator are listed once") {
    checkReferences(
      raw"""effect infixFoo(): Int
           |       ↑↑↑↑↑↑↑↑
           |def main() = try { println(do infixFoo().show) } with infixFoo { resume(1) }
           |                              ↑↑↑↑↑↑↑↑                ↑↑↑↑↑↑↑↑
           |""")
  }

  test("references to an overload include calls that are not resolved due to an error") {
    checkReferences(
      raw"""def foo(x: Int) = 1
           |    ↑↑↑
           |def foo(x: String) = 2
           |def a() = foo("")
           |          ↑↑↑
           |def b() = unknown()
           |""", onlyFromFirst = true)
    checkReferences(
      raw"""def foo(x: Int) = 1
           |def foo(x: String) = 2
           |    ↑↑↑
           |def a() = foo("")
           |          ↑↑↑
           |def b() = unknown()
           |""", onlyFromFirst = true)
  }

  test("references only cover the resolved overload") {
    checkReferences(
      raw"""def foo(x: Int) = 1
           |    ↑↑↑
           |def foo(x: String) = 2
           |def main() = println((foo(1) + foo("")).show)
           |                      ↑↑↑
           |""")
  }

  test("references to an effect cover signatures, calls, and handlers") {
    checkReferences(
      raw"""effect ask(): Int
           |       ↑↑↑
           |def a(): Int / ask = do ask()
           |               ↑↑↑      ↑↑↑
           |def main() = try { println(a().show) } with ask { resume(1) }
           |                                            ↑↑↑
           |""")
  }

  test("references to a capability cover its declaration") {
    checkReferences(
      raw"""effect get(): Int
           |def foo {g: get} = g.get()
           |def main() = try { println((foo {c} + c.get()).show) } with c: get { resume(1) }
           |                                 ↑    ↑                     ↑
           |""")
  }

  test("references to a record cover its type and constructor") {
    checkReferences(
      raw"""record R(foo: Int)
           |       ↑
           |def a(r: R): R = R(r.foo)
           |         ↑   ↑   ↑
           |""")
  }

  test("references to fields and mutable variables only cover their names") {
    checkReferences(
      raw"""record R(foo: Int)
           |         ↑↑↑
           |def a(r: R) = r.foo
           |                ↑↑↑
           |""")
    checkReferences(
      raw"""def main() = { var x = 1; x = x + 1; println(x.show) }
           |                   ↑      ↑   ↑              ↑
           |""")
  }

  test("references are listed once") {
    // `x += 1` stands for `x = x + 1`, and `with e: ask` binds `e` with type `ask`
    checkReferences(
      raw"""def main() = { var x = 1; x += 1; println(x.show) }
           |                   ↑      ↑               ↑
           |""")
    checkReferences(
      raw"""effect ask(): Int
           |       ↑↑↑
           |def main() = try { println(e.ask().show) } with e: ask { resume(1) }
           |                             ↑↑↑                   ↑↑↑
           |""")
  }

  test("references cover imported modules") {
    withClientAndServer { (client, server) =>
      val (textDoc, position) =
        raw"""def main() = println(Some(1).isDefined)
             |                             ↑
             |""".textDocumentAndPosition
      server.didOpen(new DidOpenTextDocumentParams(textDoc))
      val params = new ReferenceParams(textDoc.versionedTextDocumentIdentifier, position, new ReferenceContext(false))
      val uris = server.references(params).get().asScala.map(_.getUri)
      assert(uris.contains(textDoc.getUri))
      // from the prelude
      assert(uris.exists(_.endsWith("/option.effekt")))
    }
  }

  test("references cover all open documents") {
    withClientAndServer { (client, server) =>
      val (content, position) =
        raw"""def foo() = Some(1).isDefined
             |                    ↑
             |""".textDocumentAndPosition
      def document(name: String): TextDocumentItem = {
        val textDoc = content.getText.textDocument
        textDoc.setUri(s"file://${name}")
        server.didOpen(new DidOpenTextDocumentParams(textDoc))
        textDoc
      }
      val (one, two, three) = (document("one.effekt"), document("two.effekt"), document("three.effekt"))
      server.didClose(new DidCloseTextDocumentParams(two.versionedTextDocumentIdentifier))

      val params = new ReferenceParams(one.versionedTextDocumentIdentifier, position, new ReferenceContext(false))
      val uris = server.references(params).get().asScala.map(_.getUri).toSet
      assertEquals(List(one, two, three).map { textDoc => uris.contains(textDoc.getUri) }, List(true, false, true))
    }
  }

  // LSP: Inlay hints
  //
  //

  test("inlayHint shows the io capture on a def") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = raw"""
                                |↑
                                |def main(): Unit = {
                                |          ↑
                                |  println("Hello, world!")
                                |}
                                |↑
                                |""".textDocumentAndPositions

      val inlayHint = new InlayHint()
      inlayHint.setKind(InlayHintKind.Type)
      inlayHint.setPosition(positions(1))
      inlayHint.setLabel("at {io}")
      val markup = new MarkupContent()
      markup.setKind("markdown")
      markup.setValue("captures: `{io}`")
      inlayHint.setTooltip(markup)
      inlayHint.setPaddingLeft(true)
      inlayHint.setTextEdits(
        List(
          new TextEdit(new Range(positions(1), positions(1)), " at {io}")
        ).asJava
      )


      val expectedInlayHints = List(inlayHint)

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new InlayHintParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setRange(new Range(positions(0), positions(2)))

      val inlayHints = server.inlayHint(params).get()
      assertEquals(inlayHints, expectedInlayHints.asJava)
    }
  }

  test("inlayHint shows the io capture in explicit box syntax") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) = raw"""def foo(): Unit = { println("foo") }
                                |
                                |↑
                                |val bar = box { () => foo() }
                                |                             ↑
                                |
                                |↑
                                |""".textDocumentAndPositions

      val inlayHint = new InlayHint()
      inlayHint.setKind(InlayHintKind.Type)
      inlayHint.setPosition(positions(1))
      inlayHint.setLabel("at {io}")
      val markup = new MarkupContent()
      markup.setKind("markdown")
      markup.setValue("captures: `{io}`")
      inlayHint.setTooltip(markup)
      inlayHint.setPaddingLeft(true)
      inlayHint.setTextEdits(
        List(
          new TextEdit(new Range(positions(1), positions(1)), " at {io}")
        ).asJava
      )
      val expectedInlayHints = List(inlayHint)

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new InlayHintParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setRange(new Range(positions(0), positions(2)))

      val inlayHints = server.inlayHint(params).get()
      assertEquals(inlayHints, expectedInlayHints.asJava)
    }
  }

  test("inlayHint shows omitted return type and effect") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) =
        raw"""effect raise(): Unit
             |
             |↑
             |def boo() = { do raise(); 5 }
             |         ↑
             |
             |↑
             |""".textDocumentAndPositions

      val captureHint = new InlayHint()
      captureHint.setKind(InlayHintKind.Type)
      captureHint.setPosition(positions(1))
      captureHint.setLabel("at {}")
      captureHint.setTooltip(new MarkupContent("markdown", "captures: `{}`"))
      captureHint.setPaddingLeft(true)
      captureHint.setTextEdits(
        List(
          new TextEdit(new Range(positions(1), positions(1)), " at {}")
        ).asJava
      )

      val omittedHint = new InlayHint()
      omittedHint.setKind(InlayHintKind.Type)
      omittedHint.setPosition(positions(1))
      omittedHint.setLabel(": Int / { raise }")
      omittedHint.setTextEdits(List(
        new TextEdit(
          new Range(positions(1), positions(1)),
          ": Int / { raise }"
        )
      ).asJava)
      omittedHint.setTooltip(new MarkupContent("markdown", "return type: Int / { raise }"))
      omittedHint.setPaddingLeft(true)

      val expectedInlayHints = List(captureHint, omittedHint)

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new InlayHintParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setRange(new Range(positions(0), positions(2)))

      val inlayHints = server.inlayHint(params).get()
      assertEquals(inlayHints, expectedInlayHints.asJava)
    }
  }

  test("inlayHint works after editing") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) =
        raw"""
             |↑
             |def main(): Unit = {
             |          ↑
             |  println("Hello, world!")
             |}
             |↑
             |""".textDocumentAndPositions

      val inlayHint = new InlayHint()
      inlayHint.setKind(InlayHintKind.Type)
      inlayHint.setPosition(positions(1))
      inlayHint.setLabel("at {io}")
      val markup = new MarkupContent()
      markup.setKind("markdown")
      markup.setValue("captures: `{io}`")
      inlayHint.setTooltip(markup)
      inlayHint.setPaddingLeft(true)
      inlayHint.setTextEdits(
        List(
          new TextEdit(new Range(positions(1), positions(1)), " at {io}")
        ).asJava
      )

      val expectedInlayHints = List(inlayHint)

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new InlayHintParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setRange(new Range(positions(0), positions(2)))

      val inlayHints = server.inlayHint(params).get()
      assertEquals(inlayHints, expectedInlayHints.asJava)

      // First edit: now we add a blank line in front
      //
      //

      val (newTextDoc, changeEvent) = textDoc.changeTo(
        raw"""
             |
             |def main(): Unit = {
             |  println("Hello, world!")
             |}
             |""".stripMargin
      )
      val newPos = new Position(positions(1).getLine + 1, positions(1).getCharacter)

      val didChangeParams = new DidChangeTextDocumentParams()
      didChangeParams.setTextDocument(newTextDoc.versionedTextDocumentIdentifier)
      didChangeParams.setContentChanges(util.Arrays.asList(changeEvent))
      server.didChange(didChangeParams)

      val paramsAfterChange = new InlayHintParams()
      paramsAfterChange.setTextDocument(newTextDoc.versionedTextDocumentIdentifier)
      paramsAfterChange.setRange(new Range(positions(0), new Position(positions(2).getLine + 1, positions(2).getCharacter)))

      inlayHint.setPosition(newPos)
      inlayHint.setTextEdits(
        List(
          new TextEdit(new Range(newPos, newPos), " at {io}")
        ).asJava
      )
      val inlayHintsAfterChange = server.inlayHint(paramsAfterChange).get()
      assertEquals(inlayHintsAfterChange, expectedInlayHints.asJava)

      // Second edit: we revert the change
      //
      //

      val (revertedTextDoc, revertedChangeEvent) = newTextDoc.changeTo(textDoc.getText)
      inlayHint.setPosition(positions(1))

      val didChangeParamsReverted = new DidChangeTextDocumentParams()
      didChangeParamsReverted.setTextDocument(revertedTextDoc.versionedTextDocumentIdentifier)
      didChangeParamsReverted.setContentChanges(util.Arrays.asList(revertedChangeEvent))
      server.didChange(didChangeParamsReverted)

      val paramsAfterRevert = new InlayHintParams()
      paramsAfterRevert.setTextDocument(revertedTextDoc.versionedTextDocumentIdentifier)
      paramsAfterRevert.setRange(new Range(positions(0), positions(2)))

      inlayHint.setTextEdits(
        List(
          new TextEdit(new Range(positions(1), positions(1)), " at {io}")
        ).asJava
      )
      val inlayHintsAfterRevert = server.inlayHint(paramsAfterRevert).get()
      assertEquals(inlayHintsAfterRevert, expectedInlayHints.asJava)
    }

  }

  test("inlayHint works after invalid edits") {
    withClientAndServer(false) { (client, server) =>
      val (textDoc, positions) =
        raw"""
             |↑
             |def main(): Unit = {
             |          ↑
             |  println("Hello, world!")
             |}
             |↑
             |""".textDocumentAndPositions

      val inlayHint = new InlayHint()
      inlayHint.setKind(InlayHintKind.Type)
      inlayHint.setPosition(positions(1))
      inlayHint.setLabel("at {io}")
      val markup = new MarkupContent()
      markup.setKind("markdown")
      markup.setValue("captures: `{io}`")
      inlayHint.setTooltip(markup)
      inlayHint.setPaddingLeft(true)
      inlayHint.setTextEdits(
        List(
          new TextEdit(new Range(positions(1), positions(1)), " at {io}")
        ).asJava
      )

      val expectedInlayHints = List(inlayHint)

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(textDoc)
      server.didOpen(didOpenParams)

      val params = new InlayHintParams()
      params.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      params.setRange(new Range(positions(0), positions(2)))

      val inlayHints = server.inlayHint(params).get()
      assertEquals(inlayHints, expectedInlayHints.asJava)

      // Edit: now we add some invalid syntax to the end
      //
      //

      val (newTextDoc, changeEvent) = textDoc.changeTo(
        raw"""
             |def main(): Unit = {
             |  println("Hello, world!")
             |}
             |invalid syntax
             |""".stripMargin
      )

      val didChangeParams = new DidChangeTextDocumentParams()
      didChangeParams.setTextDocument(newTextDoc.versionedTextDocumentIdentifier)
      didChangeParams.setContentChanges(util.Arrays.asList(changeEvent))
      server.didChange(didChangeParams)

      val paramsAfterChange = new InlayHintParams()
      paramsAfterChange.setTextDocument(newTextDoc.versionedTextDocumentIdentifier)
      // The client may send a range that is outside of the text the server currently has
      // We use somewhat arbitrary values here.
      paramsAfterChange.setRange(new Range(positions(0), new Position(positions(2).getLine + 1, positions(2).getCharacter + 5)))

      val inlayHintsAfterChange = server.inlayHint(paramsAfterChange).get()
      assertEquals(inlayHintsAfterChange, expectedInlayHints.asJava)
    }
  }

  // LSP: Code Actions
  //
  //

  test("codeAction infers return type and effects") {
    assertCodeAction("Update return type with inferred effects", CodeActionKind.Refactor)(
      """
        |effect bar(): Unit
        |def foo(x: Int) = { do bar(); x }
        |    ↑
        |""",
      """
        |effect bar(): Unit
        |def foo(x: Int): Int / { bar } = { do bar(); x }
        |""")
  }

  test("codeAction doesn't show empty effects list") {
    assertCodeAction("Update return type with inferred effects", CodeActionKind.Refactor)(
      """
        |def foo(x: Int) = x
        |    ↑
        |""",
      """
        |def foo(x: Int): Int = x
        |""")
  }

  // Regression test: we had codeActions targeting the wrong file
  test("codeAction response targets correct file") {
    withClientAndServer { (client, server) =>
      val (textDoc1, positions1) =
        raw"""
             |def foo(x: Int) = <{ x }>
             |    ↑          ↑
             |""".textDocumentAndPositions

      textDoc1.setUri("file://foo.effekt")

      val (textDoc2, positions2) =
        raw"""
             |def bar(x: Int) = <{ x }>
             |     ↑         ↑
             |""".textDocumentAndPositions

      textDoc2.setUri("file://bar.effekt")

      val didOpenParams1 = new DidOpenTextDocumentParams()
      didOpenParams1.setTextDocument(textDoc1)
      server.didOpen(didOpenParams1)

      val didOpenParams2 = new DidOpenTextDocumentParams()
      didOpenParams2.setTextDocument(textDoc2)
      server.didOpen(didOpenParams2)

      val codeActionParams1 = new CodeActionParams()
      codeActionParams1.setTextDocument(textDoc1.versionedTextDocumentIdentifier)
      codeActionParams1.setRange(new Range(positions1(0), positions1(0)))

      val codeActionParams2 = new CodeActionParams()
      codeActionParams2.setTextDocument(textDoc2.versionedTextDocumentIdentifier)
      codeActionParams2.setRange(new Range(positions2(0), positions2(0)))

      val expected1: Seq[messages.Either[Command, CodeAction]] = Seq(
        messages.Either.forRight[Command, CodeAction]({
          val action = new CodeAction()
          action.setTitle("Update return type with inferred effects")
          action.setKind(CodeActionKind.Refactor)

          val edit = new WorkspaceEdit()

          val textEdit = new TextEdit()
          textEdit.setRange(Range(positions1(1), positions1(1)))
          textEdit.setNewText(": Nothing")

          val changes = new util.HashMap[String, util.List[TextEdit]]()
          val textEdits = new util.ArrayList[TextEdit]()
          textEdits.add(textEdit)
          changes.put("file://foo.effekt", textEdits)

          edit.setChanges(changes)

          action.setEdit(edit)

          action
        })
      )

      val expected2: Seq[messages.Either[Command, CodeAction]] = Seq(
        messages.Either.forRight[Command, CodeAction]({
          val action = new CodeAction()
          action.setTitle("Update return type with inferred effects")
          action.setKind(CodeActionKind.Refactor)

          val edit = new WorkspaceEdit()

          val textEdit = new TextEdit()
          val range = new Range(positions2(1), positions2(1))
          textEdit.setRange(range)
          textEdit.setNewText(": Nothing")

          val changes = new util.HashMap[String, util.List[TextEdit]]()
          val textEdits = new util.ArrayList[TextEdit]()
          textEdits.add(textEdit)
          changes.put("file://bar.effekt", textEdits)

          edit.setChanges(changes)

          action.setEdit(edit)

          action
        })
      )

      val response1 = server.codeAction(codeActionParams1).get()
      val response2 = server.codeAction(codeActionParams2).get()

      assertEquals(response1, expected1.asJava)
      assertEquals(response2, expected2.asJava)
    }
  }

  test("codeAction can close hole with an expression") {
    assertCodeAction("Close hole", CodeActionKind.Refactor)(
      """
        |def foo(x: Int): Int = <" ${ x } ">
        |                       ↑
        |""",
      """
        |def foo(x: Int): Int = x
        |""")
  }

  test("codeAction is only offered for the text that was compiled") {
    withClientAndServer(compileOnChange = false) { (client, server) =>
      def codeActions(textDoc: TextDocumentItem, position: Position): List[String] =
        codeActionsAt(server, textDoc, position).map { action => action.getTitle }

      val (before, position) =
        """
          |def foo(x: Int): Int = <" ${ x } ">
          |                       ↑
          |""".textDocumentAndPosition
      server.didOpen(new DidOpenTextDocumentParams(before))
      assertEquals(codeActions(before, position), List("Close hole"))

      val (after, change) = before.changeTo(
        """
          |def bar(x: Int): Int = x + 1000
          |def foo(x: Int): Int = <" ${ x } ">
          |""")
      server.didChange(new DidChangeTextDocumentParams(after.versionedTextDocumentIdentifier, util.List.of(change)))
      assertEquals(codeActions(after, position), Nil)

      server.didSave(new DidSaveTextDocumentParams(after.versionedTextDocumentIdentifier, after.getText))
      assertEquals(codeActions(after, position), Nil)
      assertEquals(codeActions(after, new Position(position.getLine + 1, position.getCharacter)), List("Close hole"))
    }
  }

  test("codeAction can close hole with statements") {
    assertCodeAction("Close hole", CodeActionKind.Refactor)(
      """
        |def foo[T](x: T): Unit = <" ${ println("1"); println("2") } ">
        |                         ↑
        |""",
      """
        |def foo[T](x: T): Unit = locally { println("1"); println("2") }
        |""")
  }

  // Effekt: Publish IR
  //
  //

  test("a fix of a diagnostic is a codeAction") {
    val before =
      """
        |def answer(): Int = 42
        |def main() = { val x = answer; () }
        |                         ↑
        |"""
    assertCodeAction("Use `box answer` to pass it as a value.", CodeActionKind.QuickFix)(before,
      """
        |def answer(): Int = 42
        |def main() = { val x = box answer; () }
        |""")
    assertCodeAction("Use `answer()` to call the function.", CodeActionKind.QuickFix)(before,
      """
        |def answer(): Int = 42
        |def main() = { val x = answer(); () }
        |""")
  }

  test("fixes belong to the text and the diagnostics that the client has") {
    withClientAndServer { (client, server) =>
      val (textDoc, position) =
        """
          |def answer(): Int = 42
          |def main(): Unit = { val x = answer; () }
          |                             ↑
          |""".textDocumentAndPosition
      def fixes(textDoc: TextDocumentItem) = codeActionsAt(server, textDoc, position)

      server.didOpen(new DidOpenTextDocumentParams(textDoc))
      assertEquals(fixes(textDoc).size, 2)
      assertEquals(fixes(textDoc).head.getDiagnostics, client.receivedDiagnostics().last.getDiagnostics)

      val (moved, change) = textDoc.changeTo("\n" + textDoc.getText)
      server.didChange(new DidChangeTextDocumentParams(moved.versionedTextDocumentIdentifier, util.List.of(change)))
      assertEquals(fixes(moved), Nil)

      val (fixed, change2) = moved.changeTo(textDoc.getText.replace("= answer;", "= answer();"))
      server.didChange(new DidChangeTextDocumentParams(fixed.versionedTextDocumentIdentifier, util.List.of(change2)))
      assertEquals(fixes(fixed), Nil)
    }
  }

  test("a fix is offered from the start of the error up to the cursor right after it") {
    withClientAndServer { (client, server) =>
      val (textDoc, positions) =
        """
          |def answer(x: Int): Int = x
          |def main() = { val x = answer; () }
          |                      ↑↑     ↑↑
          |""".textDocumentAndPositions
      server.didOpen(new DidOpenTextDocumentParams(textDoc))
      assertEquals(positions.map { position => codeActionsAt(server, textDoc, position).size }, Seq(0, 1, 1, 0))
    }
  }

  test("a fix in a literate file is at the position in the file") {
    withClientAndServer { (client, server) =>
      val (textDoc, position) =
        """
          |# An answer
          |```effekt
          |def answer(x: Int): Int = 42
          |def main() = { val x = answer; () }
          |                       ↑
          |```
          |""".textDocumentAndPosition
      textDoc.setUri("file://test.effekt.md")
      server.didOpen(new DidOpenTextDocumentParams(textDoc))
      val edits = codeActionsAt(server, textDoc, position).head.getEdit.getChanges.get(textDoc.getUri)
      assertEquals(edits.asScala.toList, List(new TextEdit(new Range(position, position), "box ")))
    }
  }

  test("When showIR=source, server should provide source AST") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""def main() = <>""".textDocument
      val textDoc = new TextDocumentItem("file://path/to/test.effekt", "effekt", 0, source.getText)
      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showIR": "source"}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)


      val expectedIRContents =
        raw"""ModuleDecl(
             |  test,
             |  Nil,
             |  List(
             |    FunDef(
             |      IdDef(
             |        Nil,
             |        main,
             |        Span(StringSource(def main() = <>, file://test.effekt), 4, 8, Real())
             |      ),
             |      Many(
             |        Nil,
             |        Span(StringSource(def main() = <>, file://test.effekt), 8, 8, Real())
             |      ),
             |      Many(
             |        Nil,
             |        Span(StringSource(def main() = <>, file://test.effekt), 8, 10, Real())
             |      ),
             |      Many(
             |        Nil,
             |        Span(StringSource(def main() = <>, file://test.effekt), 10, 10, Real())
             |      ),
             |      Maybe(
             |        None(),
             |        Span(StringSource(def main() = <>, file://test.effekt), 10, 10, Real())
             |      ),
             |      Maybe(
             |        None(),
             |        Span(StringSource(def main() = <>, file://test.effekt), 10, 10, Real())
             |      ),
             |      Return(
             |        Hole(
             |          IdDef(
             |            Nil,
             |            hole,
             |            Span(
             |              StringSource(def main() = <>, file://test.effekt),
             |              13,
             |              15,
             |              Synthesized()
             |            )
             |          ),
             |          Template(Nil, Nil),
             |          Span(StringSource(def main() = <>, file://test.effekt), 13, 15, Real())
             |        ),
             |        Span(StringSource(def main() = <>, file://test.effekt), 13, 15, Real())
             |      ),
             |      Info(
             |        Maybe(
             |          None(),
             |          Span(StringSource(def main() = <>, file://test.effekt), 0, 0, Real())
             |        ),
             |        Maybe(
             |          None(),
             |          Span(StringSource(def main() = <>, file://test.effekt), 0, 0, Real())
             |        ),
             |        Maybe(
             |          None(),
             |          Span(StringSource(def main() = <>, file://test.effekt), 0, 0, Real())
             |        )
             |      ),
             |      Span(StringSource(def main() = <>, file://test.effekt), 0, 15, Real())
             |    )
             |  ),
             |  Maybe(
             |    None(),
             |    Span(StringSource(def main() = <>, file://test.effekt), 0, 0, Synthesized())
             |  ),
             |  Span(StringSource(def main() = <>, file://test.effekt), 0, 15, Real())
             |)
             |""".stripMargin

      val receivedIRContent = client.receivedIR()
      assertEquals(receivedIRContent.length, 1)
      assertIREquals(receivedIRContent.head.content, expectedIRContents)
    }
  }

  test("When configuration changes, server should publish requested IR") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""
             |val foo = 42
             |"""
      val textDoc = new TextDocumentItem("file://path/to/test.effekt", "effekt", 0, source.stripMargin)
      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showIR": "source"}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(helloWorld)
      server.didOpen(didOpenParams)

      // Receive the initial IR
      assertEquals(client.receivedIR().length, 1)

      val configParams = new DidChangeConfigurationParams()
      // When configuring the VSCode language client with `synchronize: { configurationSection: 'effekt' }`,
      // we get a `DidChangeConfigurationParams` with the configuration nested under the "effekt" key.
      val settings: JsonElement = JsonParser.parseString("""{"effekt": {"showIR": "core", "showTree": true}}""")
      configParams.setSettings(settings)
      server.didChangeConfiguration(configParams)

      // Send a didSave event to trigger recompilation and IR publication
      val didSaveParams = new DidSaveTextDocumentParams()
      didSaveParams.setTextDocument(textDoc.versionedTextDocumentIdentifier)
      didSaveParams.setText(textDoc.getText)
      server.didSave(didSaveParams)

      val expectedIRContents =
        raw"""ModuleDecl(
             |  test,
             |  List(effekt, option, partial, stream, control, list, result, exception, array, char, bytearray, stringbuffer, string, ref),
             |  Nil,
             |  Nil,
             |  List(
             |    Val(foo_whatever, Return(List(Literal(42, Data(Int_whatever, Nil)))))
             |  ),
             |  List(foo_whatever)
             |)""".stripMargin


      val receivedIRContent = client.receivedIR()
      assertEquals(receivedIRContent.length, 1)
      assertIREquals(receivedIRContent.head.content, expectedIRContents)
    }
  }

  // Effekt: Publish holes
  //
  //

  test("Server publishes list of holes in file") {
    withClientAndServer { (client, server) =>
      val source =
           """
             |type MyInt = Int
             |def foo(x: Int): Bool = <" ${ x } ">
             |def bar(x: String): Int = <" ${ <> } "> // a hole within a hole
             |""".textDocument
      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val expectedHoles = List()

      val innerScopeBindings = List(
        TermBinding(
          qualifier = List(),
          name = "x",
          origin = BindingOrigin.Defined,
          signature = Some(
            "x: Int"
          ),
          signatureHtml = Some("<span class=\"effekt-ident camel-case\">x</span>: <span class=\"effekt-ident pascal-case\">Int</span>"),
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 2, character = 8),
              end = Intelligence.LSPPosition(line = 2, character = 14)
            )
          ))
        )
      )

      val globalScopeBindings = List(
        TermBinding(
          qualifier = List(),
          name = "bar",
          origin = BindingOrigin.Defined,
          signature = Some(
            "def bar(x: String): Int / {}"
          ),
          signatureHtml = Some(
            "<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident camel-case\">bar</span>(<span class=\"effekt-ident camel-case\">x</span>: <span class=\"effekt-ident pascal-case\">String</span>): <span class=\"effekt-ident pascal-case\">Int</span> / {}"
          ),
          kind = BindingKind.Term,
          definitionLocation = Some(LSPLocation("file://test.effekt", LSPRange(LSPPosition(3, 0), LSPPosition(3, 39))))
        ),
        TermBinding(
          qualifier = List(),
          name = "foo",
          origin = BindingOrigin.Defined,
          signature = Some(
            "def foo(x: Int): Bool / {}"
          ),
          signatureHtml = Some(
            "<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident camel-case\">foo</span>(<span class=\"effekt-ident camel-case\">x</span>: <span class=\"effekt-ident pascal-case\">Int</span>): <span class=\"effekt-ident pascal-case\">Bool</span> / {}"
          ),
          kind = BindingKind.Term,
          definitionLocation = Some(LSPLocation("file://test.effekt", LSPRange(LSPPosition(2, 0), LSPPosition(2, 36))))
        ),
        TypeBinding(
          qualifier = Nil,
          name = "MyInt",
          origin = BindingOrigin.Defined,
          signature = Some("type MyInt"),
          signatureHtml = Some(
            "<span class=\"effekt-keyword\">type</span> <span class=\"effekt-ident pascal-case\">MyInt</span>"
          ),
          kind = BindingKind.Type,
          definitionLocation = Some(LSPLocation("file://test.effekt", LSPRange(LSPPosition(1, 0), LSPPosition(1, 16))))
        )
      )

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)

      val hole0 = receivedHoles.head.holes(0)

      assertEquals(receivedHoles.head.holes.length, 3)
      assertEquals(hole0.id, "foo0")
      assertEquals(hole0.innerType, Some("Int"))
      assertEquals(hole0.expectedType, Some("Bool"))
      assertEquals(hole0.scope.name, Some("foo"))
      assertEquals(hole0.scope.kind, ScopeKind.Local)
      assertEquals(hole0.scope.bindings, innerScopeBindings)
      val globalScope = hole0.scope.outer.get
      assertEquals(globalScope.kind, ScopeKind.Global)

      assert(globalScopeBindings.forall(globalScope.bindings.contains),
        s"Expected global scope to contain: $globalScopeBindings, but was: ${globalScope.bindings}")

      // ... the remaining bindings come from the prelude
      val importedBindings = globalScope.bindings.filterNot(globalScopeBindings.contains)
      importedBindings.foreach { b =>
        assertEquals(
          BindingOrigin.Imported,
          b.origin,
          s"Expected imported binding for $b, but origin was ${b.origin}"
        )
      }

      val hole1 = receivedHoles.head.holes(1)
      assertEquals(hole1.id, "bar0")
      assertEquals(hole1.innerType, Some("Nothing"))
      assertEquals(hole1.expectedType, Some("Int"))

      val hole2 = receivedHoles.head.holes(2)
      assertEquals(hole2.id, "bar1")
      assertEquals(hole2.innerType, None)
      assertEquals(hole2.expectedType, None)
    }
  }

  test("Server publishes a signature for every binding in scope of a typed hole") {
    withClientAndServer { (client, server) =>
      val source =
        """
          |def kinds[A](v: Int) { f: Int => Unit }: Unit = region r {
          |  val w = 1
          |  var x = 2
          |  var y: Int = 3
          |  var z in r = 4
          |  def d() = 5
          |  try { do emit(6) }
          |  with emit[Int] { n =>
          |    <>
          |  }
          |}
          |""".textDocument
      val initializeParams = new InitializeParams()
      initializeParams.setInitializationOptions(JsonParser.parseString("""{"effekt": {"showHoles": true}}"""))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val hole = client.receivedHoles().head.holes.head
      def local(scope: Intelligence.ScopeInfo): List[(String, Option[String])] =
        if scope.kind == ScopeKind.Global then Nil
        else scope.bindings.map { b => (b.name, b.signature) } ++ scope.outer.toList.flatMap(local)

      assertEquals(local(hole.scope).toMap, Map(
        "A" -> Some("type A"),
        "v" -> Some("v: Int"),
        "f" -> Some("{ f: Int => Unit }"),
        "r" -> Some("{ r: Region }"),
        "w" -> Some("val w: Int"),
        "x" -> Some("var x: Int"),
        "y" -> Some("var y: Int"),
        "z" -> Some("var z: Int in r"),
        "d" -> Some("def d(): Int / {}"),
        "n" -> Some("n: Int"),
        "resume" -> Some("{ resume: Unit => Unit }")
      ))

      val resume = hole.scope.bindings.find(_.name == "resume").get
      assertEquals(resume.definitionLocation, Some(LSPLocation("file://test.effekt", LSPRange(LSPPosition(8, 7), LSPPosition(9, 6)))))

      def bindings(scope: Intelligence.ScopeInfo): List[Intelligence.BindingInfo] =
        scope.bindings ++ scope.outer.toList.flatMap(bindings)
      val typeParam = bindings(hole.scope).find(_.name == "A").get
      assertEquals(typeParam.definitionLocation, Some(LSPLocation("file://test.effekt", LSPRange(LSPPosition(1, 10), LSPPosition(1, 11)))))
    }
  }

  test("Server publishes implicit parameters in signatures") {
    withClientAndServer { (client, server) =>
      val source =
        """
          |interface Ctx { def foo(?ctx: String): Unit }
          |def withValue(x: Int, ?n: Int): Int = x + n
          |def withBlock[A](a: A){ ?show: A => String }: String = show(a)
          |def both[A](?v: A){ ?f: A => Unit }: Unit = <>
          |""".textDocument
      val initializeParams = new InitializeParams()
      initializeParams.setInitializationOptions(JsonParser.parseString("""{"effekt": {"showHoles": true}}"""))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val hole = client.receivedHoles().head.holes.head
      def defined(scope: Intelligence.ScopeInfo): List[(String, Option[String])] =
        scope.bindings.filter(_.origin == BindingOrigin.Defined).map { b => (b.name, b.signature) } ++ scope.outer.toList.flatMap(defined)

      assertEquals(defined(hole.scope).toMap, Map(
        "A" -> Some("type A"),
        "v" -> Some("?v: A"),
        "f" -> Some("{ ?f: A => Unit }"),
        "Ctx" -> Some("interface Ctx"),
        "foo" -> Some("effect foo(?ctx: String): Unit / {}"),
        "withValue" -> Some("def withValue(x: Int, ?n: Int): Int / {}"),
        "withBlock" -> Some("def withBlock[A](a: A){ ?show: A => String }: String / {}"),
        "both" -> Some("def both[A](?v: A){ ?f: A => Unit }: Unit / {}")
      ))
    }
  }

  test("Server only publishes an interface as an effect if it is written as one") {
    withClientAndServer { (client, server) =>
      val initializeParams = new InitializeParams()
      initializeParams.setInitializationOptions(JsonParser.parseString("""{"effekt": {"showHoles": true}}"""))
      server.initialize(initializeParams).get()

      val source =
        """effect ask(): Int
          |interface same { def same(): Int }
          |interface One { def other(): Int }
          |def main() = <>
          |""".textDocument
      server.didOpen(new DidOpenTextDocumentParams(source))

      def bindings(scope: Intelligence.ScopeInfo): List[Intelligence.BindingInfo] =
        scope.bindings ++ scope.outer.toList.flatMap(bindings)
      val types = bindings(client.receivedHoles().head.holes.head.scope).collect {
        case t: Intelligence.TypeBinding if Set("ask", "same", "One").contains(t.name) => t.name -> t.signature
      }
      assertEquals(types.toMap, Map(
        "ask" -> Some("effect ask(): Int / {}"),
        "same" -> Some("interface same"),
        "One" -> Some("interface One")
      ))
    }
  }

  test("Server publishes holes for literate Effekt") {
    withClientAndServer { (client, server) =>
      val source = new TextDocumentItem("file://path/to/test.effekt.md", "literate effekt", 0,
        raw"""# Some title
             |```effekt
             |def foo(x: Int): Bool = <>
             |```
             |""".stripMargin)

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)
    }
  }

  test("Server publishes hole id for nested defs") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""
             |def foo(): Unit = {
             |  def bar() = <>
             |  bar()
             |}
             |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)
      assertEquals(receivedHoles.head.holes.head.id, "foo_bar0")
    }
  }

  test("Server does not publish binders outside of the hole scope") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""
             |def foo(): Unit = {
             |  def bar() = <>
             |  val baz = 42
             |}
             |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)

      val expectedBindings = List(
        TermBinding(
          qualifier = List(),
          name = "bar",
          origin = BindingOrigin.Defined,
          signature = Some("def bar(): Nothing / {}"),
          signatureHtml = Some("<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident camel-case\">bar</span>(): <span class=\"effekt-ident pascal-case\">Nothing</span> / {}"),
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 2, character = 2),
              end = Intelligence.LSPPosition(line = 2, character = 16)
            )
          ))
        )
      )

      assertEquals(receivedHoles.head.holes.head.scope.outer.get.bindings, expectedBindings)
    }
  }

  /**
   * By default, Scala types such as List and Option show pathological (de)serialization behavior with Gson.
   * We use a custom extension method `withScalaSupport` which adds support for Scala collections, fixing serialization.
   */
  test("Hole info serializes to expected JSON") {
    val holeInfo = EffektHoleInfo(
      id = "foo_bar0",
      range = new Range(
        new Position(0, 0),
        new Position(0, 0)
      ),
      uri = "file://test.effekt",
      innerType = None,
      expectedType = Some("Bool"),
      scope = ScopeInfo(
        name = None,
        kind = ScopeKind.Local,
        bindings = List(
          TermBinding(
            qualifier = List(),
            name = "x",
            origin = BindingOrigin.Defined,
            signature = Some("x: Int"),
            signatureHtml = None,
          )
        ),
        outer = Some(ScopeInfo(
          name = Some("something"),
          kind = ScopeKind.Namespace,
          bindings = List(),
          outer = Some(ScopeInfo(
            name = None,
            kind = ScopeKind.Global,
            bindings = List(
              TypeBinding(
                qualifier = List(),
                name = "MyInt",
                origin = BindingOrigin.Defined,
                signature = Some("type MyInt"),
                signatureHtml = None,
              )),
            outer = None
          ))
        ))
      ),
      body = List(
        NaturalLanguage(text = "This is some natural language text."),
        Code(text = "do foo()", `type` = Some("String"))
      )
    )

    val expectedJsonStr =
      """{
        |  "id": "foo_bar0",
        |  "range": {
        |    "start": {
        |      "line": 0,
        |      "character": 0
        |    },
        |    "end": {
        |      "line": 0,
        |      "character": 0
        |    }
        |  },
        |  "uri": "file://test.effekt",
        |  "expectedType": "Bool",
        |  "scope": {
        |    "kind": "Local",
        |    "bindings": [
        |      {
        |        "qualifier": [],
        |        "name": "x",
        |        "origin": "Defined",
        |        "signature": "x: Int",
        |        "kind": "Term"
        |      }
        |    ],
        |    "outer": {
        |      "name": "something",
        |      "kind": "Namespace",
        |      "bindings": [],
        |      "outer": {
        |        "kind": "Global",
        |        "bindings": [
        |          {
        |            "qualifier": [],
        |            "name": "MyInt",
        |            "origin": "Defined",
        |            "signature": "type MyInt",
        |            "kind": "Type"
        |          }
        |        ]
        |      }
        |    }
        |  },
        |  "body": [
        |    {
        |      "kind": "NaturalLanguage",
        |      "text": "This is some natural language text."
        |    },
        |    {
        |      "kind": "Code",
        |      "text": "do foo()",
        |      "type": "String"
        |    }
        |  ]
        |}""".stripMargin

    val expectedJson: JsonElement = JsonParser.parseString(expectedJsonStr)

    val gson: Gson = new GsonBuilder().withScalaSupport.create()

    val actualJson: JsonElement = gson.toJsonTree(holeInfo)

    assertEquals(actualJson, expectedJson)
  }

  test("Empty holes list is sent when there are no holes") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""
             |def foo(x: Int): Int = x + 1
             |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assert(receivedHoles.head.holes.isEmpty)
    }
  }

  test("Server publishes single-expression hole body") {
    withClientAndServer { (client, server) =>
      val source =
        """
          |def foo(x: Int): Int = <{ x + 1 }>
          |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val expectedBody = List(
        Code(
          text = "x + 1",
          `type` = Some("Int")
        )
      )

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)
      val hole = receivedHoles.head.holes.head
      assertEquals(hole.body, expectedBody)
    }
  }

  test("Server publishes hole body if program typechecks") {
    withClientAndServer { (client, server) =>
      val source =
             """
             |effect foo(): Int
             |effect bar(): String
             |def baz(x: Int): Int / {foo, bar} = <"
             |  This is some natural language text.
             |  ${ do foo() }
             |  Some more text.
             |  ${ do bar() }
             |">
             |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val expectedBody = List(
        NaturalLanguage(
          text = "\n  This is some natural language text.\n  "
        ),
        Code(
          text = "do foo()",
          `type` = Some("Int")
        ),
        NaturalLanguage(
          text = "\n  Some more text.\n  "
        ),
        Code(
          text = "do bar()",
          `type` = Some("String")
        ),
        NaturalLanguage(
          text = "\n"
        )
      )

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)
      val hole = receivedHoles.head.holes.head
      assertEquals(hole.body, expectedBody)
    }
  }

  test("Server publishes hole body if program doesn't typecheck") {
    withClientAndServer { (client, server) =>
      val source =
        """
          |effect foo(): Int
          |effect bar(): String
          |// Missing effect annotations in the return type, so this doesn't typecheck
          |def baz(x: Int): Int = <"
          |  This is some natural language text.
          |  ${ do foo() }
          |  Some more text.
          |  ${ do bar() }
          |">
          |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val expectedBody = List(
        NaturalLanguage(
          text = "\n  This is some natural language text.\n  "
        ),
        Code(
          text = "do foo()",
          `type` = None
        ),
        NaturalLanguage(
          text = "\n  Some more text.\n  "
        ),
        Code(
          text = "do bar()",
          `type` = None
        ),
        NaturalLanguage(
          text = "\n"
        )
      )

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)
      val hole = receivedHoles.head.holes.head
      assertEquals(hole.body, expectedBody)
    }
  }

  test("Server publishes term names in the correct order") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""namespace Foo {
             |  effect e1: Int
             |  def foo(z: Int, y: Int, x: Int){b1: => Int}{b2: => Bool}: Int = <>
             |  effect e2: Int
             |}
             |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)

      // Check that the scope bindings are in the correct order
      val hole = receivedHoles.head.holes.head

      val innerBindings = hole.scope.bindings

      assertEquals(innerBindings.length, 5)
      assertEquals(innerBindings(0).name, "z")
      assertEquals(innerBindings(1).name, "y")
      assertEquals(innerBindings(2).name, "x")
      assertEquals(innerBindings(3).name, "b1")
      assertEquals(innerBindings(4).name, "b2")

      val outerBindings = hole.scope.outer.get.bindings

      assertEquals(outerBindings.length, 4)
      assertEquals(outerBindings(0).name, "e1") // the type `effect e1(): Int / {}`
      assertEquals(outerBindings(1).name, "e1") // the operation term
      assertEquals(outerBindings(2).name, "foo")
      assertEquals(outerBindings(3).name, "e2") // only the type since, but why?
    }
  }

  test("Server correctly publishes overloaded field accessors") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""namespace N {
             |  // Accessor functions are generated for all record fields
             |  record Foo1(theField: String)
             |  record Foo2(theField: String)
             |
             |  // There are no accessor functions for data type constructor fields
             |  type Bar { Bar(theField: Int) }
             |
             |  def main() = <>
             |}
             |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val expectedBindings = List(
        TypeBinding(
          qualifier = Nil,
          name = "Foo1",
          origin = "Defined",
          signature = Some("type Foo1"),
          signatureHtml = Some("<span class=\"effekt-keyword\">type</span> <span class=\"effekt-ident pascal-case\">Foo1</span>"),
          kind = "Type",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 2, character = 2),
              end = Intelligence.LSPPosition(line = 2, character = 31)
            )
          ))
        ),
        TermBinding(
          qualifier = Nil,
          name = "Foo1",
          origin = "Defined",
          signature = Some(
            "def Foo1(theField: String): Foo1 / {}"
          ),
          signatureHtml = Some("<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident pascal-case\">Foo1</span>(<span class=\"effekt-ident camel-case\">theField</span>: <span class=\"effekt-ident pascal-case\">String</span>): <span class=\"effekt-ident pascal-case\">Foo1</span> / {}"),
          kind = "Term",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 2, character = 2),
              end = Intelligence.LSPPosition(line = 2, character = 31)
            )
          ))
        ),
        TermBinding(
          qualifier = Nil,
          name = "theField",
          origin = "Defined",
          signature = Some(
            "def theField(Foo1: Foo1): String / {}"
          ),
          signatureHtml = Some("<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident camel-case\">theField</span>(<span class=\"effekt-ident pascal-case\">Foo1</span>: <span class=\"effekt-ident pascal-case\">Foo1</span>): <span class=\"effekt-ident pascal-case\">String</span> / {}"),
          kind = "Term",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 2, character = 14),
              end = Intelligence.LSPPosition(line = 2, character = 30)
            )
          ))
        ),
        TypeBinding(
          qualifier = Nil,
          name = "Foo2",
          origin = "Defined",
          signature = Some("type Foo2"),
          signatureHtml = Some("<span class=\"effekt-keyword\">type</span> <span class=\"effekt-ident pascal-case\">Foo2</span>"),
          kind = "Type",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 3, character = 2),
              end = Intelligence.LSPPosition(line = 3, character = 31)
            )
          ))
        ),
        TermBinding(
          qualifier = Nil,
          name = "Foo2",
          origin = "Defined",
          signature = Some("def Foo2(theField: String): Foo2 / {}"),
          signatureHtml = Some("<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident pascal-case\">Foo2</span>(<span class=\"effekt-ident camel-case\">theField</span>: <span class=\"effekt-ident pascal-case\">String</span>): <span class=\"effekt-ident pascal-case\">Foo2</span> / {}"),
          kind = "Term",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 3, character = 2),
              end = Intelligence.LSPPosition(line = 3, character = 31)
            )
          ))
        ),
        TermBinding(
          qualifier = Nil,
          name = "theField",
          origin = "Defined",
          signature = Some("def theField(Foo2: Foo2): String / {}"),
          signatureHtml = Some("<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident camel-case\">theField</span>(<span class=\"effekt-ident pascal-case\">Foo2</span>: <span class=\"effekt-ident pascal-case\">Foo2</span>): <span class=\"effekt-ident pascal-case\">String</span> / {}"),
          kind = "Term",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 3, character = 14),
              end = Intelligence.LSPPosition(line = 3, character = 30)
            )
          ))
        ),
        TypeBinding(
          qualifier = Nil,
          name = "Bar",
          origin = "Defined",
          signature = Some("type Bar"),
          signatureHtml = Some("<span class=\"effekt-keyword\">type</span> <span class=\"effekt-ident pascal-case\">Bar</span>"),
          kind = "Type",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 6, character = 2),
              end = Intelligence.LSPPosition(line = 6, character = 33)
            )
          ))
        ),
        TermBinding(
          qualifier = Nil,
          name = "Bar",
          origin = "Defined",
          signature = Some("def Bar(theField: Int): Bar / {}"),
          signatureHtml = Some("<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident pascal-case\">Bar</span>(<span class=\"effekt-ident camel-case\">theField</span>: <span class=\"effekt-ident pascal-case\">Int</span>): <span class=\"effekt-ident pascal-case\">Bar</span> / {}"),
          kind = "Term",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 6, character = 13),
              end = Intelligence.LSPPosition(line = 6, character = 31)
            )
          ))
        ),
        TermBinding(
          qualifier = Nil,
          name = "main",
          origin = "Defined",
          signature = Some("def main(): Nothing / {}"),
          signatureHtml = Some("<span class=\"effekt-keyword\">def</span> <span class=\"effekt-ident camel-case\">main</span>(): <span class=\"effekt-ident pascal-case\">Nothing</span> / {}"),
          kind = "Term",
          definitionLocation = Some(Intelligence.LSPLocation(
            uri = "file://test.effekt",
            range = Intelligence.LSPRange(
              start = Intelligence.LSPPosition(line = 8, character = 2),
              end = Intelligence.LSPPosition(line = 8, character = 17)
            )
          ))
        )
      )

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)

      val hole = receivedHoles.head.holes.head
      val outerScope = hole.scope.outer.get

      assertEquals(outerScope.bindings.length, expectedBindings.length)
      assertEquals(outerScope.bindings, expectedBindings)
    }
  }

  test("Server publishes qualifiers for symbols") {
    withClientAndServer { (client, server) =>
      val source =
        """
          |namespace N {
          |  namespace A {
          |    namespace B {
          |      def foo(): Int = 42
          |    }
          |  }
          |  def bar() = <>
          |}
          |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()
      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)
      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)
      val hole = receivedHoles.head.holes.head
      val bindings = hole.scope.outer.get.bindings
      assertEquals(bindings(0).name, "foo")
      assertEquals(bindings(0).qualifier, List("A", "B"))
      assertEquals(bindings(1).name, "bar")
      assertEquals(bindings(1).qualifier, Nil)
    }
  }

  test("Server does not crash on file with type variables") {
    withClientAndServer { (client, server) =>
      val source =
        raw"""def foo[T]() = <>
             |""".textDocument

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()
      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)
      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
    }
  }

  // LSP: memory
  //
  //

  test("Only the last version of a document is kept") {
    withClientAndServer { (client, server) =>
      val textDoc = helloWorld
      def open(text: String): Unit = {
        textDoc.setText(text)
        server.didOpen(new DidOpenTextDocumentParams(textDoc))
      }
      def edit(text: String): Unit =
        server.didChange(new DidChangeTextDocumentParams(textDoc.versionedTextDocumentIdentifier, util.List.of(new TextDocumentContentChangeEvent(text))))
      def kept = (server.context.db.size, server.context.cache.size)

      val text = textDoc.getText
      open(text)
      val once = kept

      (1 to 10).foreach { i => edit(text + s"// ${i}") }
      assertEquals(kept, once)

      // undo
      edit(text)
      assertEquals(kept, once)
      val hover = server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, new Position(1, 4))).get()
      assertNoDiff(hover.getContents.getRight.getValue, "#### Function\n```effekt\ndef main(): Unit / {}\n```")

      server.didClose(new DidCloseTextDocumentParams(textDoc.versionedTextDocumentIdentifier))
      open("\n" + text)
      assertEquals(kept, once)
    }
  }

  test("Requests do not keep anything, even if Namer aborts") {
    withClientAndServer { (client, server) =>
      val textDoc = "def foo(x: Int) = x\ndef bar(l: List[Int, Int]) = 1".textDocument
      server.didOpen(new DidOpenTextDocumentParams(textDoc))
      assertEquals(client.receivedDiagnostics().flatMap(_.getDiagnostics.asScala).map(_.getSeverity).toList, List(DiagnosticSeverity.Error))

      def hover() = server.hover(new HoverParams(textDoc.versionedTextDocumentIdentifier, new Position(0, 4))).get()
      def symbols() = server.documentSymbol(new DocumentSymbolParams(textDoc.versionedTextDocumentIdentifier)).get().asScala.map(_.getRight.getName).toList
      hover()
      val once = (symbols(), server.context.db.size)
      hover()
      assertEquals((symbols(), server.context.db.size), once)
    }
  }

  // Tests for hole URI feature (for "Jump to definition" support)
  //
  //

  test("Hole info includes correct file URI") {
    withClientAndServer { (client, server) =>
      val source = new TextDocumentItem("file://custom/path/example.effekt", "effekt", 0,
        """def bar(): String = <>""")

      val initializeParams = new InitializeParams()
      val initializationOptions = """{"effekt": {"showHoles": true}}"""
      initializeParams.setInitializationOptions(JsonParser.parseString(initializationOptions))
      server.initialize(initializeParams).get()

      val didOpenParams = new DidOpenTextDocumentParams()
      didOpenParams.setTextDocument(source)
      server.didOpen(didOpenParams)

      val receivedHoles = client.receivedHoles()
      assertEquals(receivedHoles.length, 1)
      assertEquals(receivedHoles.head.holes.length, 1)

      val hole = receivedHoles.head.holes.head
      assertEquals(hole.uri, "file://custom/path/example.effekt")
    }
  }

  // Text document DSL
  //
  //

  test("Correct cursor position") {
    val (textDoc, cursor) = raw"""
                                |def main() = { println("Hello, world!") }
                                |    ↑
                                |""".textDocumentAndPosition

    assertEquals(cursor, new org.eclipse.lsp4j.Position(1, 4))
  }

  test("Missing cursor throws exception") {
    intercept[IllegalArgumentException] {
      raw"""
           |def main() = { println("Hello, world!") }
           |""".textDocumentAndPosition
    }
  }

  test("Correct multiline range") {
    val (textDoc, range) = raw"""
      | There is some content here.
      |     ↑
      | And here.
      |     ↑
      |""".textDocumentAndRange

    val textWithoutRanges = raw"""
      | There is some content here.
      | And here.""".stripMargin

    assertEquals(range.getStart, new org.eclipse.lsp4j.Position(1, 5))
    assertEquals(range.getEnd, new org.eclipse.lsp4j.Position(2, 6))
    assertEquals(textDoc.getText, textWithoutRanges)
  }
}

class MockLanguageClient extends EffektLanguageClient {
  private val diagnosticQueue: mutable.Queue[PublishDiagnosticsParams] = mutable.Queue.empty
  private val publishIRQueue: mutable.Queue[EffektPublishIRParams] = mutable.Queue.empty
  private val publishHolesQueue: mutable.Queue[EffektPublishHolesParams] = mutable.Queue.empty

  /**
   * Pops all diagnostics received since the last call to this method.
   */
  def receivedDiagnostics(): Seq[PublishDiagnosticsParams] = {
    val diagnostics = diagnosticQueue.toSeq
    diagnosticQueue.clear()
    diagnostics
  }

  /**
   * Pops all publishIR events received since the last call to this method.
   */
  def receivedIR(): Seq[EffektPublishIRParams] = {
    val irs = publishIRQueue.toSeq
    publishIRQueue.clear()
    irs
  }

  def receivedHoles(): Seq[EffektPublishHolesParams] = {
    val holes = publishHolesQueue.toSeq
    publishHolesQueue.clear()
    holes
  }

  override def telemetryEvent(`object`: Any): Unit = {
    // Not implemented for testing.
  }

  override def publishDiagnostics(diagnostics: PublishDiagnosticsParams): Unit = {
    diagnosticQueue.enqueue(diagnostics)
  }

  override def showMessage(messageParams: MessageParams): Unit = {
    // Not implemented for testing.
  }

  override def showMessageRequest(requestParams: ShowMessageRequestParams): CompletableFuture[MessageActionItem] = {
    // Not implemented for testing.
    CompletableFuture.completedFuture(null)
  }

  override def logMessage(message: MessageParams): Unit = {
    // Not implemented for testing.
  }

  override def publishIR(params: EffektPublishIRParams): Unit = {
    publishIRQueue.enqueue(params)
  }

  override def publishHoles(params: EffektPublishHolesParams): Unit = {
    publishHolesQueue.enqueue(params)
  }
}

// DSL for creating text documents using extension methods for String
object TextDocumentSyntax {
  implicit class StringOps(val content: String) extends AnyVal {
    def textDocument(version: Int): TextDocumentItem =
      new TextDocumentItem("file://test.effekt", "effekt", version, content.stripMargin)

    def textDocument: TextDocumentItem =
      new TextDocumentItem("file://test.effekt", "effekt", 0, content.stripMargin)

    def textDocumentAndPosition: (TextDocumentItem, Position) = {
      val (textDocument, positions) = content.textDocumentAndPositions

      if (positions.length != 1)
        throw new IllegalArgumentException("Exactly one marker line (with '" + "↑" + "') is required.")

      (textDocument, positions.head)
    }

    def textDocumentAndRange: (TextDocumentItem, Range) = {
      val (textDocument, positions) = content.textDocumentAndPositions
      if (positions.length != 2)
        throw new IllegalArgumentException("Exactly two marker lines (with '" + "↑" + "') are required.")
      val start = positions(0)
      val end = positions(1)
      // The end of the range is exclusive, so we need to increment the character position.
      val range = new Range(start, new Position(end.getLine, end.getCharacter + 1))
      (textDocument, range)
    }

    /** Every run of markers is a range, here `foo`:
     *    def foo() = 1
     *        ↑↑↑
     */
    def textDocumentAndRanges: (TextDocumentItem, List[Range]) = {
      val (textDocument, positions) = content.textDocumentAndPositions
      val starts = positions.filterNot { p => positions.contains(new Position(p.getLine, p.getCharacter - 1)) }
      val ranges = starts.map { start =>
        val end = Iterator.from(start.getCharacter).find { c => !positions.contains(new Position(start.getLine, c)) }.get
        new Range(start, new Position(start.getLine, end))
      }
      (textDocument, ranges.toList)
    }

    def textDocumentAndPositions: (TextDocumentItem, Seq[Position]) = {
      val lines = content.stripMargin.split("\n").toBuffer
      val positions = scala.collection.mutable.ArrayBuffer[Position]()
      var lineIdx = 0
      while (lineIdx < lines.length) {
        val line = lines(lineIdx)
        if (line.contains("↑")) {
          if (lineIdx == 0)
            throw new IllegalArgumentException("Marker on first line cannot refer to a previous line.")
          // There may be multiple markers on the same line, so we need to record all of them.
          for (i <- line.indices if line(i) == '↑') {
            positions += new Position(lineIdx - 1, i)
          }
          lines.remove(lineIdx)
          // adjust index because of removal
          lineIdx -= 1
        }
        lineIdx += 1
      }
      val newContent = lines.mkString("\n")
      (newContent.textDocument, positions.toList)
    }
  }

  implicit class TextDocumentOps(val textDocument: TextDocumentItem) extends AnyVal {
    /** The inverse of [[textDocumentAndRanges]] for ranges within a line, so that tests fail with a readable diff */
    def withMarkers(ranges: List[Range]): String =
      textDocument.getText.linesIterator.zipWithIndex.flatMap { (line, number) =>
        val marked = ranges.filter { r => r.getStart.getLine == number }.flatMap { r => r.getStart.getCharacter until r.getEnd.getCharacter }.toSet
        line :: Option.when(marked.nonEmpty) { (0 to marked.max).map { c => if marked(c) then '↑' else ' ' }.mkString }.toList
      }.mkString("\n")

    def changeTo(newContent: String): (TextDocumentItem, TextDocumentContentChangeEvent) = {
      val newDoc = new TextDocumentItem(textDocument.getUri, textDocument.getLanguageId, textDocument.getVersion + 1, newContent.stripMargin)
      val changeEvent = new TextDocumentContentChangeEvent(newDoc.getText)
      (newDoc, changeEvent)
    }

    /** Applies edits like a client does. */
    def applyEdits(edits: Seq[TextEdit]): String = {
      val text = textDocument.getText
      def offset(p: Position) = text.linesWithSeparators.take(p.getLine).map(_.length).sum + p.getCharacter
      edits.sortBy { e => offset(e.getRange.getStart) }.foldRight(text) { (e, text) =>
        text.patch(offset(e.getRange.getStart), e.getNewText, offset(e.getRange.getEnd) - offset(e.getRange.getStart))
      }
    }

    def versionedTextDocumentIdentifier: VersionedTextDocumentIdentifier =
      new VersionedTextDocumentIdentifier(textDocument.getUri, textDocument.getVersion)
  }
}
