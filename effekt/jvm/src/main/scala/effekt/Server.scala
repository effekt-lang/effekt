package effekt

import com.google.gson.{JsonElement, JsonObject}
import effekt.Intelligence.CaptureInfo
import effekt.context.Context
import effekt.source.Def.FunDef
import effekt.source.Term.Hole
import effekt.source.{Span, Tree}
import effekt.symbols.Binder.{ValBinder, VarBinder}
import effekt.symbols.BlockTypeConstructor.{ExternInterface, Interface}
import effekt.symbols.TypeConstructor.{DataType, ExternType}
import effekt.symbols.{Anon, Binder, Callable, Effects, ErrorMessageInterpolator, Module, Param, Symbol, TypeAlias, TypePrinter, UserFunction, ValueType, isSynthetic}
import effekt.util.messages.{Diagnostic as EffektDiagnostic, Severity, Style, Subdiagnostic, lspSource}
import effekt.util.{Drawing, PrettyPrinter, contentWithSubdiagnostics}
import kiama.util.Collections.{mapToJavaMap, seqToJavaList}
import kiama.util.Convert.*
import kiama.util.{Collections, Convert, Position, Source}
import org.eclipse.lsp4j.adapters.{CodeActionResponseAdapter, DocumentSymbolResponseAdapter, LocationLinkListAdapter}
import org.eclipse.lsp4j.jsonrpc.json.ResponseJsonAdapter
import org.eclipse.lsp4j.jsonrpc.services.{JsonNotification, JsonRequest}
import org.eclipse.lsp4j.jsonrpc.{Launcher, messages}
import org.eclipse.lsp4j.launch.LSPLauncher
import org.eclipse.lsp4j.services.*
import org.eclipse.lsp4j.{CodeAction, CodeActionKind, CodeActionParams, Command, DefinitionParams, Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, DidChangeConfigurationParams, DidChangeTextDocumentParams, DidChangeWatchedFilesParams, DidCloseTextDocumentParams, DidOpenTextDocumentParams, DidSaveTextDocumentParams, DocumentSymbol, DocumentSymbolParams, Hover, HoverParams, InitializeParams, InitializeResult, InitializedParams, InlayHint, InlayHintKind, InlayHintParams, Location, LocationLink, MarkupContent, MessageParams, MessageType, PublishDiagnosticsParams, ReferenceParams, SaveOptions, ServerCapabilities, SetTraceParams, SymbolInformation, SymbolKind, TextDocumentClientCapabilities, TextDocumentSyncKind, TextDocumentSyncOptions, TextEdit, WorkspaceEdit, Position as LSPPosition, Range as LSPRange}

import java.io.{InputStream, OutputStream, PrintWriter}
import java.net.ServerSocket
import java.nio.file.Paths
import java.util
import java.util.concurrent.{CompletableFuture, ExecutorService, Executors}
import kiama.util.Range
import scala.jdk.CollectionConverters.*

/**
 * Effekt Language Server
 *
 * @param compileOnChange Whether to compile on `didChange` events
 *                        Currently disabled because references are erased when there are any compiler errors.
 *                        Therefore, we currently only update on `didSave` until we have working caching for references.
 *
 * We deliberately do not implement LSP4J's `LanguageServer`, `TextDocumentService` and `WorkspaceService`
 * interfaces, but instead declare the JSON-RPC surface explicitly to avoid Scala weirdness.
 */
class Server(config: EffektConfig, compileOnChange: Boolean=false) extends Driver with Intelligence {
  private var client: EffektLanguageClient = scala.compiletime.uninitialized
  private val textDocumentService = this
  private val workspaceService = this

  // Track whether shutdown has been requested
  private var shutdownRequested: Boolean = false
  // Configuration sent by the language client
  var settings: Option[JsonObject] = None

  val getDriver: Driver = this
  val getConfig: EffektConfig = config

  object lspStyle extends Style { val escape = Style.plain }

  private var relatedInformation: Boolean = false

  // Whether the client follows definition links, otherwise a definition is the location of its name.
  private var linkSupport: Boolean = false

  private type DocumentUri = String

  // The documents that we compiled just as the client has them, so an edit removes a document from here
  private case class CompiledDocument(fixes: List[CodeAction])
  private var compiledDocuments: Map[DocumentUri, CompiledDocument] = Map.empty

  // LSP Lifecycle
  //
  //

  @JsonRequest("initialize")
  def initialize(params: InitializeParams): CompletableFuture[InitializeResult] = {
    val capabilities = new ServerCapabilities()
    capabilities.setTextDocumentSync(TextDocumentSyncKind.Full)
    capabilities.setHoverProvider(true)
    capabilities.setDefinitionProvider(true)
    capabilities.setReferencesProvider(true)
    capabilities.setDocumentSymbolProvider(true)
    capabilities.setCodeActionProvider(true)
    capabilities.setInlayHintProvider(true)

    // We need to explicitly ask the client to include the text on save events.
    // Otherwise, when not listening to `didChange`, we have no way to get the text of the file,
    // when the client decides not to include the text in the `didSave` event.
    val saveOptions = new SaveOptions()
    saveOptions.setIncludeText(true)

    val syncOptions = new TextDocumentSyncOptions();
    syncOptions.setOpenClose(true);
    syncOptions.setChange(TextDocumentSyncKind.Full);
    syncOptions.setSave(saveOptions);
    capabilities.setTextDocumentSync(syncOptions);

    // Load the initial settings from client-sent `initializationOptions` (if any)
    // This is not part of the LSP standard, but seems to be the most reliable way to have the correct initial settings
    // on first compile.
    // There is a `workspace/didChangeConfiguration` notification and a `workspace/configuration` request, but we cannot
    // guarantee that the client will send these before the file is first compiled, leading to either duplicate work
    // or a bad user experience.
    if (params.getInitializationOptions != null)
      workspaceService.didChangeConfiguration(new DidChangeConfigurationParams(params.getInitializationOptions))

    def supports[C](capability: TextDocumentClientCapabilities => C)(flag: C => java.lang.Boolean): Boolean =
      Option(params.getCapabilities)
        .flatMap { c => Option(c.getTextDocument) }
        .flatMap { t => Option(capability(t)) }
        .flatMap { c => Option(flag(c)) }
        .exists { f => f.booleanValue }

    relatedInformation = supports(_.getPublishDiagnostics)(_.getRelatedInformation)
    linkSupport = supports(_.getDefinition)(_.getLinkSupport)

    val result = new InitializeResult(capabilities)
    CompletableFuture.completedFuture(result)
  }

  @JsonNotification("initialized")
  def initialized(params: InitializedParams): Unit = {
    // Do nothing
  }

  @JsonRequest("shutdown")
  def shutdown(): CompletableFuture[Object] = {
    shutdownRequested = true
    CompletableFuture.completedFuture(null)
  }

  @JsonNotification("exit")
  def exit(): Unit = {
    System.exit(if (shutdownRequested) 0 else 1)
  }

  @JsonNotification("$/setTrace")
  def setTrace(params: SetTraceParams): Unit = {
    // Do nothing
  }

  // LSP Diagnostics
  //
  //

  def clearDiagnostics(name: String): Unit = {
    publishDiagnostics(name, Vector())
  }

  def publishDiagnostics(name: String, diagnostics: Vector[Diagnostic]): Unit = {
    val params = new PublishDiagnosticsParams(Convert.toURI(name), Collections.seqToJavaList(diagnostics))
    client.publishDiagnostics(params)
  }

  // Custom Effekt extensions
  //
  //

  /**
   * Publish Effekt IR for a given source file
   *
   * @param source The Kiama source file
   * @param config The Effekt configuration
   * @param C The compiler context
   */
  def publishIR(source: Source, config: EffektConfig)(implicit C: Context): Unit = {
    // Publish Effekt IR
    val showIR = workspaceService.settingString("showIR").getOrElse("none")
    val showTree = workspaceService.settingBool("showTree").getOrElse(false)

    if (showIR == "none") {
      return;
    }

    if (showIR == "source") {
      val tree = C.compiler.getAST(source)
      if (tree.isEmpty) return
      client.publishIR(EffektPublishIRParams(
        basename(source.name) + ".scala",
        PrettyPrinter.format(tree.get).layout
      ))
      return;
    }

    def unsupported =
      throw new RuntimeException(s"Combination of '${showIR}' and showTree=${showTree} not supported by backend ${C.config.backend().name}")

    val stage = showIR match {
      case "core" => Stage.Core
      case "machine" => Stage.Machine
      case "target" => Stage.Target
      case _ => unsupported
    }

    if (showTree) {
      client.publishIR(EffektPublishIRParams(
        basename(source.name) + ".scala",
        PrettyPrinter.format(C.compiler.treeIR(source, stage).getOrElse(unsupported)).layout
      ))
    } else if (showIR == "target") {
      client.publishIR(EffektPublishIRParams(
        basename(source.name) + "." + C.runner.extension,
        C.compiler.prettyIR(source, Stage.Target).getOrElse(unsupported).layout
      ))
    } else {
      client.publishIR(EffektPublishIRParams(
        basename(source.name) + ".ir",
        C.compiler.prettyIR(source, stage).getOrElse(unsupported).layout
      ))
    }
  }

  /**
   * Publish holes in the given source file
   */
  def publishHoles(source: Source, config: EffektConfig)(implicit C: Context): Unit = {
    val showHoles = workspaceService.settingBool("showHoles").getOrElse(false)
    if (!showHoles) {
      return
    }

    val holes = getHoles(source)
    client.publishHoles(EffektPublishHolesParams(source.name, holes.map(EffektHoleInfo.fromHoleInfo)))
  }

  // Driver methods
  //
  //

  def toLSP(diagnostic: EffektDiagnostic): Diagnostic = {
    val drawing = Drawing(diagnostic)
    val range = diagnostic.range.map(convertRange).getOrElse(emptyRange)
    // related information cannot nest, so the message keeps the whole tree
    val content = contentWithSubdiagnostics(drawing, lspStyle)
    val lspDiagnostic = new Diagnostic(range, content, toLSP(diagnostic.severity), lspSource(diagnostic))
    val related = diagnostic.range.toList.flatMap { r => this.related(drawing.body, r) }
    if (relatedInformation && related.nonEmpty) lspDiagnostic.setRelatedInformation(Collections.seqToJavaList(related))
    lspDiagnostic
  }

  def related(body: Drawing.Body, range: Range): List[DiagnosticRelatedInformation] = body.blocks.flatMap {
    case Drawing.Block.Candidate(m, places, errors) =>
      val candidate = lspStyle.message(m)
      val declaration = place(places)
      declaration.map { r => at(r, s"candidate: ${candidate}") }.toList ++ errors.flatMap { error =>
        place(error.excerpts).orElse(declaration).map { r => at(r, s"${candidate}: ${lspStyle.message(error.claim)}") }
      }
    case Drawing.Block.Fix(_) => Nil
    case Drawing.Block.Item(kind, m, places, _) =>
      List(at(place(places).getOrElse(range), kind.word + lspStyle.message(m)))
    case Drawing.Block.Nested(claim, places, _) =>
      place(places).map { r => at(r, lspStyle.message(claim)) }.toList
  }

  // only fixes in the document itself, others could have had changed
  private def quickFixes(uri: DocumentUri, message: EffektDiagnostic, diagnostic: Diagnostic): List[CodeAction] = message.subdiagnostics.collect {
    case Subdiagnostic.Help(text, edits) if edits.nonEmpty && edits.forall { e => e.at.source.name == uri } =>
      val action = new CodeAction(lspStyle.message(text))
      val textEdits = edits.map { e => new TextEdit(convertRange(e.at.range), e.text) }
      action.setKind(CodeActionKind.QuickFix)
      action.setDiagnostics(util.List.of(diagnostic))
      action.setEdit(new WorkspaceEdit(util.Map.of(uri, textEdits.asJava)))
      action
  }

  private def place(excerpts: List[Drawing.Excerpt]): Option[Range] =
    excerpts.flatMap(_.labels).headOption.map(_.span.range)

  private def at(range: Range, text: String) =
    new DiagnosticRelatedInformation(new Location(Convert.toURI(range.from.source.name), convertRange(range)), text)

  def toLSP(severity: Severity): DiagnosticSeverity = severity match {
    case Severity.Error   => DiagnosticSeverity.Error
    case Severity.Warning => DiagnosticSeverity.Warning
    case Severity.Info    => DiagnosticSeverity.Information
    case Severity.Hint    => DiagnosticSeverity.Hint
  }

  override def afterCompilation(source: Source, config: EffektConfig)(implicit C: Context): Unit = {
    // Publish LSP diagnostics
    val messages = C.messaging.buffer
    val groups = messages.groupBy(msg => msg.range.map(_.from.source.name).getOrElse(""))
    for ((name, msgs) <- groups) {
      val distinct = msgs.distinctBy { msg => (msg.range, msg.reason, msg.severity) } // deduplicate equivalent
      val diagnostics = distinct.map(toLSP)
      if (isUpToDate(name)) {
        val fixes = distinct.zip(diagnostics).toList.flatMap { (msg, diagnostic) => quickFixes(name, msg, diagnostic) }
        compiledDocuments += name -> CompiledDocument(fixes)
      }
      publishDiagnostics(name, diagnostics)
    }
    try {
      publishIR(source, config)
    } catch {
      case e => client.logMessage(new MessageParams(MessageType.Error, e.toString + ":" + e.getMessage))
    }
    try {
      publishHoles(source, config)
    } catch {
      case e => client.logMessage(new MessageParams(MessageType.Error, e.toString + ":" + e.getMessage))
    }
  }

  // Other methods
  //
  //

  def basename(filename: String): String = {
    val name = Paths.get(filename).getFileName.toString
    val dotIndex = name.lastIndexOf('.')
    if (dotIndex > 0) name.substring(0, dotIndex) else name
  }

  def connect(client: EffektLanguageClient): Unit = {
    this.client = client
  }

  // LSP Document Lifecycle
  //
  //

  private def compile(uri: DocumentUri, text: String): Unit = {
    compiledDocuments += uri -> CompiledDocument(Nil)
    clearDiagnostics(uri)
    getDriver.compileString(uri, text, getConfig)
  }

  // Otherwise positions in the tree are not positions in the client's text
  private def isUpToDate(uri: DocumentUri): Boolean =
    compiledDocuments.contains(uri)

  @JsonNotification("textDocument/didChange")
  def didChange(params: DidChangeTextDocumentParams): Unit = {
    val uri = params.getTextDocument.getUri
    compiledDocuments -= uri
    if (compileOnChange) compile(uri, params.getContentChanges.get(0).getText)
  }

  @JsonNotification("textDocument/didClose")
  def didClose(params: DidCloseTextDocumentParams): Unit = {
    val uri = params.getTextDocument.getUri
    compiledDocuments -= uri
    clearDiagnostics(uri)
  }

  @JsonNotification("textDocument/didOpen")
  def didOpen(params: DidOpenTextDocumentParams): Unit = {
    val document = params.getTextDocument
    compile(document.getUri, document.getText)
  }

  @JsonNotification("textDocument/didSave")
  def didSave(params: DidSaveTextDocumentParams): Unit =
    Option(params.getText).foreach { text => compile(params.getTextDocument.getUri, text) }

  // LSP Hover
  //
  //

  @JsonRequest("textDocument/hover")
  def hover(params: HoverParams): CompletableFuture[Hover] = {
    val position = sources.get(params.getTextDocument.getUri).map { source =>
      Convert.fromLSPPosition(params.getPosition, source)
    }
    val showExplanations = settingBool("showExplanations").getOrElse(false)
    position match
      case Some(position) => {
        val hover = getSymbolHover(position, showExplanations)(using context) orElse getHoleHover(position)(using context)
        val markup = new MarkupContent("markdown", hover.getOrElse(""))
        val result = new Hover(markup, new LSPRange(params.getPosition, params.getPosition))
        CompletableFuture.completedFuture(result)
      }
      case None => CompletableFuture.completedFuture(new Hover())
  }

  // LSP Document Symbols
  //
  //

  @JsonRequest("textDocument/documentSymbol")
  @ResponseJsonAdapter(classOf[DocumentSymbolResponseAdapter])
  def documentSymbol(params: DocumentSymbolParams): CompletableFuture[util.List[messages.Either[SymbolInformation, DocumentSymbol]]] = {
    val source = sources.get(params.getTextDocument.getUri)
    if (source.isEmpty) return CompletableFuture.completedFuture(Collections.seqToJavaList(Vector()))

    context.compiler.runFrontend(source.get)(using context)

    val documentSymbols = for {
      sym <- context.sourceSymbolsFor(source.get).toVector
      if !sym.isSynthetic
      id <- context.definitionTreeOption(sym)
      decl <- getSourceTreeFor(sym)
      kind <- getSymbolKind(sym)
      detail <- getInfoOf(sym)(using context)
      if !decl.span.isMissing
      declRange = convertRange(decl.span.range)
      idRange = convertRange(id.span.range)
    } yield new DocumentSymbol(sym.name.name, kind, declRange, idRange, detail.header)
    val result = Collections.seqToJavaList(
      documentSymbols.map(sym => messages.Either.forRight[SymbolInformation, DocumentSymbol](sym))
    )
    CompletableFuture.completedFuture(result)
  }

  def getSourceTreeFor(sym: effekt.symbols.Symbol): Option[Tree] = sym match {
    case a: Anon => Some(a.decl)
    case f: UserFunction => Some(f.decl)
    case b: Binder => Some(b.decl)
    case _ => context.definitionTreeOption(sym)
  }

  def getSymbolKind(sym: Symbol): Option[SymbolKind] =
    sym match {
      case _: Module =>
        Some(SymbolKind.Module)
      case _: Interface | _: ExternInterface =>
        Some(SymbolKind.Interface)
      case _: DataType | _: ExternType | _: TypeAlias =>
        Some(SymbolKind.Enum)
      case _: Callable =>
        Some(SymbolKind.Method)
      case _: Param | _: ValBinder | _: VarBinder =>
        Some(SymbolKind.Variable)
      case _ =>
        None
    }

  // LSP Go To Definition
  //
  //

  type Definitions = messages.Either[util.List[? <: Location], util.List[? <: LocationLink]]

  @JsonRequest("textDocument/definition")
  @ResponseJsonAdapter(classOf[LocationLinkListAdapter])
  def definition(params: DefinitionParams): CompletableFuture[Definitions] = {
    val definition = for {
      position <- sources.get(params.getTextDocument.getUri).map { source =>
        fromLSPPosition(params.getPosition, source)
      };
      definition <- getDefinitionAt(position)(using context)
    } yield definition

    // a link spans the whole declaration and selects its name, like a document symbol
    val result: Definitions = definition match {
      case Some((reference, decl, name)) if linkSupport =>
        val link = new LocationLink(Convert.toURI(decl.span.source.name),
          convertRange(decl.span.range), convertRange(name.span.range), convertRange(reference.span.range))
        messages.Either.forRight(Collections.seqToJavaList(List(link)))
      case found =>
        messages.Either.forLeft(Collections.seqToJavaList(found.toList.map { (_, _, name) => rangeToLocation(name.span.range) }))
    }

    CompletableFuture.completedFuture(result)
  }

  // LSP References
  //
  //

  @JsonRequest("textDocument/references")
  def references(params: ReferenceParams): CompletableFuture[util.List[? <: Location]] = {
    val position = sources.get(params.getTextDocument.getUri).map { source =>
      fromLSPPosition(params.getPosition, source)
    }
    if (position.isEmpty)
      return CompletableFuture.completedFuture(Collections.seqToJavaList(Vector()))

    val locations = for {
      (tree, sym) <- getSymbolAt(position.get)(using context)
      refs = context.distinctReferencesTo(sym)
      // getContext may be null!
      includeDeclaration = Option(params.getContext).exists(_.isIncludeDeclaration)
      allRefs = if (includeDeclaration) tree :: refs else refs
      locations = allRefs.map(ref => rangeToLocation(ref.span.range))
    } yield locations

    CompletableFuture.completedFuture(Collections.seqToJavaList(locations.getOrElse(Seq[Location]())))
  }

  // LSP Inlay Hints
  //
  //

  @JsonRequest("textDocument/inlayHint")
  def inlayHint(params: InlayHintParams): CompletableFuture[util.List[InlayHint]] = {

    // Inlay Hint Setting Json Object
    val inlayHintSetting = settingObject("inlayHints")

    val showCaptureHints = inlayHintSetting.flatMap(ref => settingBool(ref, "captures"))
      .getOrElse(true) // Default to true (as specified in the VSCode extension)
    val showReturnTypeHints = inlayHintSetting.flatMap(ref => settingBool(ref, "returnTypes"))
      .getOrElse(true) // Default to true (as specified in the VSCode extension)


    val hints = for {
      source <- sources.get(params.getTextDocument.getUri)
      hints = {
        val range = fromLSPRange(params.getRange, source)
        val captures = if !showCaptureHints then List() else
          getInferredCaptures(range)(using context).map {
            case CaptureInfo(p, c) =>
              val prettyCaptures = TypePrinter.show(c)
              val codeEdit = s"at ${prettyCaptures}"
              val inlayHint = new InlayHint(convertPosition(p), messages.Either.forLeft(codeEdit))
              inlayHint.setKind(InlayHintKind.Type)
              val markup = new MarkupContent()
              markup.setValue(s"captures: `${prettyCaptures}`")
              markup.setKind("markdown")
              inlayHint.setTooltip(markup)
              inlayHint.setPaddingLeft(true)
              val textEdit = new TextEdit(convertRange(Range(p, p)), s" $codeEdit")
              inlayHint.setTextEdits(Collections.seqToJavaList(List(textEdit)))
              inlayHint
          }.toVector

        val unannotated = if !showReturnTypeHints then Vector() else
          getTreesInRange(range)(using context).map { trees =>
            trees.collect {
              // Functions without an annotated type:
              case fun: FunDef if fun.ret.isEmpty => for {
                sym <- context.symbolOption(fun.id)
                tpe <- context.functionTypeOption(sym)
                pos = fun.ret.span.range.from
              } yield {
                val prettyType = pp": ${tpe.result} / ${tpe.effects}"
                val inlayHint = new InlayHint(convertPosition(pos), messages.Either.forLeft(prettyType))
                inlayHint.setKind(InlayHintKind.Type)
                val markup = new MarkupContent()
                markup.setValue(s"return type${prettyType}")
                markup.setKind("markdown")
                inlayHint.setTooltip(markup)
                inlayHint.setPaddingLeft(true)
                val textEdit = new TextEdit(convertRange(fun.ret.span.range), prettyType)
                inlayHint.setTextEdits(Collections.seqToJavaList(List(textEdit)))
                inlayHint
              }
            }.flatten
          }.getOrElse(Vector())

        captures ++ unannotated
      }
    } yield hints

    CompletableFuture.completedFuture(Collections.seqToJavaList(hints.getOrElse(Vector())))
  }

  // LSP Code Actions
  //
  //

  @JsonRequest("textDocument/codeAction")
  @ResponseJsonAdapter(classOf[CodeActionResponseAdapter])
  def codeAction(params: CodeActionParams): CompletableFuture[util.List[messages.Either[Command, CodeAction]]] = {
    val uri = params.getTextDocument.getUri
    val quickFixes = for {
      document <- compiledDocuments.get(uri).toList
      fix <- document.fixes
      if fix.getDiagnostics.asScala.exists { d => overlap(d.getRange, params.getRange) }
    } yield fix

    val codeActions = for {
      source <- sources.get(uri)
      if isUpToDate(uri)
      position = fromLSPPosition(params.getRange.getStart, source)
      codeActions = for {
        trees <- getTreesAt(position)(using context).toVector
        actions <- trees.flatMap { t => action(t)(using context) }
      } yield actions
    } yield codeActions.toList

    val result = (quickFixes ++ codeActions.getOrElse(List[CodeAction]())).map(messages.Either.forRight[Command, CodeAction])
    CompletableFuture.completedFuture(Collections.seqToJavaList(result))
  }

  // also if they only touch, like a cursor at the end of a word
  private def overlap(a: LSPRange, b: LSPRange): Boolean = {
    def before(p: LSPPosition, q: LSPPosition) = p.getLine < q.getLine || (p.getLine == q.getLine && p.getCharacter <= q.getCharacter)
    before(a.getStart, b.getEnd) && before(b.getStart, a.getEnd)
  }

  def action(tree: Tree)(using C: Context): Option[CodeAction] = tree match {
    case f: FunDef => inferEffectsAction(f)
    case h: Hole => closeHoleAction(h)
    case _ => None
  }

  def EffektCodeAction(description: String, span: Span, newText: String): CodeAction = {
    val textEdit = new TextEdit(convertRange(span.range), newText)
    val changes = Map(span.source.name -> seqToJavaList(List(textEdit)))
    val workspaceEdit = new WorkspaceEdit(mapToJavaMap(changes))
    val action = new CodeAction(description)
    action.setKind(CodeActionKind.Refactor)
    action.setEdit(workspaceEdit)
    action
  }

  def inferEffectsAction(fun: FunDef)(using C: Context): Option[CodeAction] = for {
    (tpe, eff) <- C.inferredTypeAndEffectOption(fun)
    ann = for {
      result <- fun.symbol.annotatedResult
      effects <- fun.symbol.annotatedEffects
    } yield (result, effects)
    if ann.map(needsUpdate(_, (tpe, eff))).getOrElse(true)
  } yield {
    val newText = if (eff.effects.nonEmpty)
      s": ${TypePrinter.show(tpe)} / ${TypePrinter.show(eff)}"
    else
      s": ${TypePrinter.show(tpe)}"
    EffektCodeAction("Update return type with inferred effects", fun.ret.span, newText)
  }

  def closeHoleAction(hole: Hole)(using C: Context): Option[CodeAction] = {
    val Template(strings, stmts) = hole.body
    if (stmts.length != 1) return None
    val stmt = stmts.head
    for {
      holeTpe <- C.inferredTypeOption(hole)
      contentTpe <- C.inferredTypeOption(stmt)
      if holeTpe == contentTpe
      res <- stmt match {
        case source.Return(exp, _) => for {
          text <- exp.span.text
        } yield EffektCodeAction("Close hole", hole.span, text)

        // <{ ${s1 ; s2; ...} }>
        case _ => for {
          text <- stmt.span.text
        } yield EffektCodeAction("Close hole", hole.span, s"locally { ${text} }")
      }
    } yield res
  }

  def needsUpdate(annotated: (ValueType, Effects), inferred: (ValueType, Effects))(using Context): Boolean = {
    val (tpe1, effs1) = annotated
    val (tpe2, effs2) = inferred
    tpe1 != tpe2 || effs1 != effs2
  }

  // LSP methods
  //
  //

  @JsonNotification("workspace/didChangeConfiguration")
  def didChangeConfiguration(params: DidChangeConfigurationParams): Unit = {
    // The configuration arrives as a JSON object nested under the "effekt" key
    // `{ "effekt": { "showIR": "core", ... } }`
    val newSettings = params.getSettings.asInstanceOf[JsonElement]
    // When the settings come via `initializationOptions`, they can be null as per the LSP spec.
    if (newSettings.isJsonNull) {
      this.settings = None
      return
    }

    val newSettingsObj = newSettings.getAsJsonObject
    val effektSection = newSettingsObj.get("effekt")
    if (effektSection != null) {
      this.settings = if effektSection.isJsonObject
      then Some(effektSection.getAsJsonObject)
      else None
    }
  }

  @JsonNotification("workspace/didChangeWatchedFiles")
  def didChangeWatchedFiles(params: DidChangeWatchedFilesParams): Unit = {}

  // Settings
  //
  //

  private def settingObject(name: String): Option[JsonObject] = {
    settings.flatMap(s => {
      val value = s.get(name)
      if value != null
      then Some(value.getAsJsonObject)
      else None
    })
  }

  private def settingBool(jsonObject: JsonObject, name: String): Option[Boolean] = {
    val value = jsonObject.get(name)
    if value != null
    then Some(value.getAsBoolean)
    else None
  }

  private def settingBool(name: String): Option[Boolean] = {
    settings.flatMap(s => settingBool(s, name))
  }

  private def settingString(name: String): Option[String] = {
    settings.flatMap(s => {
      val value = s.get(name)
      if value != null
      then Some(value.getAsString)
      else None
    })
  }

  /**
   * Launch a language server using provided input/output streams.
   * This allows tests to connect via in-memory pipes.
   */
  def launch(getClient: Launcher[EffektLanguageClient] => EffektLanguageClient, in: InputStream, out: OutputStream, trace: Boolean = false): Launcher[EffektLanguageClient] = {
    // Create a single-threaded executor to serialize all requests.
    val executor: ExecutorService = Executors.newSingleThreadExecutor()

    val builder =
      new LSPLauncher.Builder()
        .setLocalService(this)
        .setRemoteInterface(classOf[EffektLanguageClient])
        .setInput(in)
        .setOutput(out)
        .setExecutorService(executor)
        // This line makes sure that the List and Option Scala types serialize correctly
        .configureGson(_.withScalaSupport)

    if (trace) {
      builder.traceMessages(new PrintWriter(System.err, true))
    }

    val launcher = builder.create()
    this.connect(getClient(launcher))
    launcher.startListening()
    launcher
  }

  /**
   * Launch a language server with a given `ServerConfig`
   */
  def launch(config: ServerConfig): Unit = {
    // Create a single-threaded executor to serialize all requests.
    val executor: ExecutorService = Executors.newSingleThreadExecutor()

    if (config.debug) {
      val serverSocket = new ServerSocket(config.debugPort)
      System.err.println(s"Starting language server in debug mode on port ${config.debugPort}")
      val socket = serverSocket.accept()
      launch(_.getRemoteProxy, socket.getInputStream, socket.getOutputStream, trace = true)
    } else {
      launch(_.getRemoteProxy, System.in, System.out)
    }
  }
}

case class ServerConfig(debug: Boolean = false, debugPort: Int = 5000)

trait EffektLanguageClient extends LanguageClient {
  /**
   * Custom LSP notification to publish Effekt IR
   *
   * @param params The parameters for the notification
   */
  @JsonNotification("$/effekt/publishIR")
  def publishIR(params: EffektPublishIRParams): Unit

  @JsonNotification("$/effekt/publishHoles")
  def publishHoles(params: EffektPublishHolesParams): Unit
}

/**
 * Custom LSP notification to publish Effekt IR
 *
 * @param filename The filename of the resulting IR file
 * @param content The IR content
 */
case class EffektPublishIRParams(filename: String,
                                 content: String
)

/**
 * Custom LSP notification to publish Effekt holes
 *
 * @param uri The URI of the source file
 * @param holes The holes in the source file
 */
case class EffektPublishHolesParams(uri: String, holes: List[EffektHoleInfo])

/**
 * Information about a typed hole
 *
 * The difference to Intelligence.HoleInfo is that it uses the appropriate LSP type for the range
 */
case class EffektHoleInfo(
  id: String,
  range: LSPRange,
  uri: String,
  innerType: Option[String],
  expectedType: Option[String],
  scope: Intelligence.ScopeInfo,
  body: List[Intelligence.HoleItem],
)

object EffektHoleInfo {
  def fromHoleInfo(info: Intelligence.HoleInfo): EffektHoleInfo = {
    EffektHoleInfo(
      info.id,
      convertRange(info.span.range),
      Convert.toURI(info.span.source.name),
      info.innerType,
      info.expectedType,
      info.scope,
      info.body
    )
  }
}
