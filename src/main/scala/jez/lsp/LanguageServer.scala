package jez.lsp

import java.io.{InputStream, OutputStream}
import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit.MILLISECONDS

import scala.collection.mutable
import scala.language.implicitConversions
import scala.util.control.NonFatal

import jez.Project
import jez.lsp.Json.{obj, of, given}
import jez.syntax.{Definition, Formatter, Lines, Names, Source, SourceError, Span, Statement}
import jez.typed.{Descriptions, Notes, ObjectField, Variable}

/** Answers the questions of an editor about jez code, with the Language Server
  * Protocol. One thread reads the messages, and another one answers them in
  * their order. Files are checked again once nobody has typed for a moment.
  */
final class LanguageServer(input: InputStream, output: OutputStream, pause: Int = 80):
  import LanguageServer.*

  private val waiting = LinkedBlockingQueue[Json]()
  private val workspace = Workspace()

  /** The last check, and the file that it was for. It counts until a text changes. */
  private var last: Option[(Path, Analysis)] = None

  /** The file that changed last, if its errors are not shown yet. */
  private var changed: Option[Path] = None

  /** The files that the editor shows errors for, by the file whose check found them. */
  private val shown = mutable.Map.empty[Path, Set[Path]]
  private var hasStopped = false

  /** Runs until the editor ends it, and returns the exit status. */
  def run(): Int =
    val reader = Thread(() => readAll(), "messages")
    reader.setDaemon(true)
    reader.start()
    var isOpen = true
    while isOpen do
      val message = if changed.isDefined then waiting.poll(pause, MILLISECONDS) else waiting.take()
      if message == null then
        guarded(())(showErrors())
        changed = None
      else if message("method").text.contains("exit") then isOpen = false
      else handle(message)
    if hasStopped then 0 else 1

  private def readAll(): Unit =
    val end = obj("method" -> "exit")
    try
      var message = readMessage()
      while message.isDefined do
        waiting.put(message.get)
        message = readMessage()
      waiting.put(end)
    catch case NonFatal(_) => waiting.put(end)

  private def readMessage(): Option[Json] =
    var length = -1
    var line = readLine()
    while line.exists(_.nonEmpty) do
      val Array(name, value) = line.get.split(":", 2).padTo(2, "")
      if name.equalsIgnoreCase("Content-Length") then length = value.trim.toInt
      line = readLine()
    if line.isEmpty || length < 0 then None
    else
      val bytes = input.readNBytes(length)
      if bytes.length < length then None else Some(Json.parse(String(bytes, UTF_8)))

  private def readLine(): Option[String] =
    val line = StringBuilder()
    var next = input.read()
    while next >= 0 && next != '\n' do
      if next != '\r' then line += next.toChar
      next = input.read()
    Option.when(next >= 0)(line.result())

  private def send(fields: (String, Json)*): Unit =
    val bytes = obj(("jsonrpc" -> Json.Text("2.0")) +: fields*).show.getBytes(UTF_8)
    output.write(s"Content-Length: ${bytes.length}\r\n\r\n".getBytes(UTF_8))
    output.write(bytes)
    output.flush()

  /** A mistake of the server must not end it, because the next key can already help. */
  private def guarded[T](other: => T)(body: => T): T =
    try body
    catch
      case problem: Problem => throw problem
      case NonFatal(error) =>
        send("method" -> "window/logMessage", "params" -> obj("type" -> 1, "message" -> s"jez lsp: $error\n${error.getStackTrace.take(12).mkString("\n")}"))
        other
      case _: StackOverflowError => other

  private def handle(message: Json): Unit =
    val params = message("params")
    val isInLibrary = fileOf(params("textDocument")).exists(_.startsWith(libraryFolder))
    message("method").text match
      case None => ()
      // The copies of the library are only for reading.
      case Some(_) if isInLibrary => if message("id") != Json.Null then send("id" -> message("id"), "result" -> Json.Null)
      case Some(method) if message("id") == Json.Null => guarded(())(notified(method, params))
      case Some(method) =>
        try send("id" -> message("id"), "result" -> guarded(Json.Null)(answer(method, params)))
        catch case problem: Problem => send("id" -> message("id"), "error" -> obj("code" -> problem.code, "message" -> problem.getMessage))

  private def notified(method: String, params: Json): Unit = method match
    case "textDocument/didOpen" =>
      for file <- fileOf(params("textDocument")) do change(file, params("textDocument")("text").text.getOrElse(""))
    case "textDocument/didChange" =>
      for file <- fileOf(params("textDocument")); text <- params("contentChanges").items.lastOption.flatMap(_("text").text) do change(file, text)
    case "textDocument/didClose" =>
      for file <- fileOf(params("textDocument")) do
        workspace.opened -= file
        last = None
        if workspace.projectOf(file).isEmpty then
          for other <- shown.remove(file).getOrElse(Set.empty) do publish(other, Nil)
        else changed = Some(file)
    case "textDocument/didSave" | "workspace/didChangeWatchedFiles" =>
      last = None
      changed = changed.orElse(workspace.opened.keys.lastOption)
    case _ => ()

  private def change(file: Path, text: String): Unit =
    workspace.opened(file) = text
    last = None
    changed = Some(file)

  private def answer(method: String, params: Json): Json =
    def file = fileOf(params("textDocument")).getOrElse(throw Problem("this file isn't on this computer"))
    method match
      case "initialize" => obj("capabilities" -> capabilities, "serverInfo" -> obj("name" -> "jez"))
      case "shutdown" =>
        hasStopped = true
        Json.Null
      case "textDocument/hover" =>
        val shown = at(file, params)(hover)
        if shown == Json.Null then hoverOfWord(file, params) else shown
      case "textDocument/definition"        => at(file, params)(definition)
      case "textDocument/implementation"    => at(file, params)((analysis, one) => of(analysis.implementationsOf(one).map(location(analysis, _))))
      case "textDocument/documentHighlight" => at(file, params)((analysis, one) => of(referencesIn(analysis, one, Some(file)).map(r => obj("range" -> rangeOf(analysis, r.place)))))
      case "textDocument/references" =>
        val withDefinition = params("context")("includeDeclaration").bool.getOrElse(true)
        at(file, params)((analysis, one) => of(referencesIn(analysis, one, None).filter(r => withDefinition || !r.isDefinition).map(r => location(analysis, r.place))))
      case "textDocument/documentSymbol"    => symbols(file)
      case "workspace/symbol"               => symbolsWith(params("query").text.getOrElse(""))
      case "textDocument/completion"        => completion(file, params)
      case "textDocument/signatureHelp"     => signatureHelp(file, params)
      case "textDocument/prepareRename" =>
        at(file, params) { (analysis, one) =>
          Renaming.check(analysis, one).foreach(problem => throw Problem(problem))
          rangeOf(analysis, one.place)
        }
      case "textDocument/rename" =>
        at(file, params)((analysis, one) => Renaming(workspace, file, analysis, one, params("newName").text.getOrElse("")).edits.fold(problem => throw Problem(problem), edited(analysis, _)))
      case "textDocument/formatting" =>
        val text = workspace.read(file)
        // A file with a mistake stays as it is.
        Formatter.format(text).toOption.filter(_ != text).fold(of(Nil))(formatted => of(List(obj("range" -> rangeIn(Source("", text, 0), Span(0, text.length)), "newText" -> formatted))))
      case "textDocument/codeAction"          => fixes(file, params)
      case "textDocument/inlayHint"           => hints(file, params)
      case "textDocument/semanticTokens/full" => colors(file)
      case _                                  => throw Problem(s"the server has no '$method'", -32601)

  private def capabilities: Json = obj(
    "textDocumentSync" -> obj("openClose" -> true, "change" -> 1, "save" -> true),
    "hoverProvider" -> true,
    "definitionProvider" -> true,
    "implementationProvider" -> true,
    "referencesProvider" -> true,
    "documentHighlightProvider" -> true,
    "documentSymbolProvider" -> true,
    "workspaceSymbolProvider" -> true,
    "completionProvider" -> obj("triggerCharacters" -> of(List(".", "@"))),
    "signatureHelpProvider" -> obj("triggerCharacters" -> of(List("(", ","))),
    "renameProvider" -> obj("prepareProvider" -> true),
    "inlayHintProvider" -> true,
    "codeActionProvider" -> obj("codeActionKinds" -> of(List("quickfix"))),
    "documentFormattingProvider" -> true,
    "semanticTokensProvider" -> obj("legend" -> obj("tokenTypes" -> of(tokenTypes.map(Json.Text(_))), "tokenModifiers" -> of(tokenModifiers.map(Json.Text(_)))), "full" -> true)
  )

  // Files and places

  private def analysisOf(file: Path): Analysis = last match
    case Some((other, analysis)) if other == file || analysis.sources.exists(source => Workspace.isSame(source.name, file)) => analysis
    case _ =>
      val analysis = workspace.check(file)
      last = Some(file -> analysis)
      analysis

  private def sourceOf(analysis: Analysis, file: Path): Option[Source] = analysis.sources.find(source => Workspace.isSame(source.name, file))

  private val lines = java.util.WeakHashMap[String, Lines]()
  private def linesOf(source: Source): Lines = lines.computeIfAbsent(source.text, Lines(_))

  private def rangeIn(source: Source, span: Span): Json =
    val found = linesOf(source)
    def position(offset: Int) =
      val (line, column) = found.position((offset - source.start).max(0).min(source.text.length))
      obj("line" -> (line - 1), "character" -> (column - 1))
    obj("start" -> position(span.start), "end" -> position(span.end))

  private def rangeOf(analysis: Analysis, span: Span): Json = rangeIn(analysis.sourceAt(span.start), span)

  private def location(analysis: Analysis, span: Span): Json = obj("uri" -> uriOf(analysis.sourceAt(span.start).name), "range" -> rangeOf(analysis, span))

  private def offsetIn(text: String, position: Json): Int = LanguageServer.offsetIn(text, position("line").int.getOrElse(0), position("character").int.getOrElse(0))

  /** Answers a question about the name at a position. */
  private def at(file: Path, params: Json)(use: (Analysis, Reference) => Json): Json =
    val analysis = analysisOf(file)
    val found = sourceOf(analysis, file).flatMap(source => analysis.at(source.start + offsetIn(source.text, params("position"))))
    found.fold(Json.Null)(use(analysis, _))

  // Errors

  private def showErrors(): Unit = for file <- changed do
    if file.getFileName.toString == Project.fileName then
      publish(file, workspace.problemOf(file.getParent).toList.map(diagnostic(Source(file.toString, workspace.read(file), 0), _)))
      for other <- workspace.opened.keys.find(other => workspace.projectOf(other).contains(file.getParent)) do showErrors(other)
    else if file.toString.endsWith(".jez") then showErrors(file)

  private def showErrors(file: Path): Unit = if Files.exists(file) then
    val analysis = analysisOf(file)
    // A project has one list of errors, whichever of its files changed.
    val project = workspace.projectOf(file)
    val owner = project.getOrElse(file)
    val found = analysis.errors.groupBy(error => analysis.sourceAt(error.span.start))
    val files = found.map((source, errors) => absolute(source.name) -> errors.map(diagnostic(source, _)))
      ++ project.flatMap(folder => workspace.problemOf(folder).map(error => folder.resolve(Project.fileName) -> List(diagnostic(Source("", workspace.read(folder.resolve(Project.fileName)), 0), error))))
    for old <- shown.getOrElse(owner, Set.empty) -- files.keySet do publish(old, Nil)
    for (other, errors) <- files do publish(other, errors)
    if files.get(file).isEmpty then publish(file, Nil)
    shown(owner) = files.keySet

  private def diagnostic(source: Source, error: SourceError): Json =
    obj("range" -> rangeIn(source, error.span), "severity" -> 1, "source" -> "jez", "message" -> jez.Dependencies.shown(error.message))

  private def publish(file: Path, errors: List[Json]): Unit =
    send("method" -> "textDocument/publishDiagnostics", "params" -> obj("uri" -> file.toUri.toString, "diagnostics" -> of(errors)))

  // Names

  private def hover(analysis: Analysis, one: Reference): Json =
    Descriptions.of(one.what, one.tpe).fold(Json.Null) { shown =>
      val comment = analysis.definitionOf(one.what).filter(_ => !one.what.isInstanceOf[Variable]).fold("")((source, _, whole, _) => Analysis.commentAbove(source, whole))
      val text = s"```jez\n${jez.Dependencies.shown(shown)}\n```" + (if comment.isEmpty then "" else s"\n\n$comment")
      obj("contents" -> obj("kind" -> "markdown", "value" -> text), "range" -> rangeOf(analysis, one.place))
    }

  /** What an annotation means, or what a call of `inject` creates. */
  private def hoverOfWord(file: Path, params: Json): Json =
    val analysis = analysisOf(file)
    val found = sourceOf(analysis, file).flatMap(source => analysis.wordAt(source, source.start + offsetIn(source.text, params("position"))))
    found.fold(Json.Null)((span, text) => obj("contents" -> obj("kind" -> "markdown", "value" -> text), "range" -> rangeOf(analysis, span)))

  private def definition(analysis: Analysis, one: Reference): Json =
    analysis.definitionOf(one.what).fold(Json.Null) { (source, name, _, isLibrary) =>
      if isLibrary then obj("uri" -> libraryFile(source).toUri.toString, "range" -> rangeIn(source, name)) else location(analysis, name)
    }

  private lazy val libraryFolder = jez.llvm.ObjectCache.folder.getOrElse(Path.of(sys.props("java.io.tmpdir"), "jez")).resolve("library").toAbsolutePath.normalize

  /** The library is inside the compiler, so an editor needs a copy of it. */
  private def libraryFile(source: Source): Path =
    val file = libraryFolder.resolve(source.name)
    // A native package has files of its own.
    if !file.startsWith(libraryFolder) then ()
    else if !Files.exists(file) || Files.readString(file) != source.text then
      Files.createDirectories(file.getParent)
      if Files.exists(file) then file.toFile.setWritable(true): Unit
      Files.writeString(file, source.text)
      file.toFile.setReadOnly(): Unit
    file

  private def referencesIn(analysis: Analysis, one: Reference, file: Option[Path]): Vector[Reference] =
    one.key.fold(Vector.empty)(analysis.referencesTo).filter(r => file.forall(Workspace.isSame(analysis.sourceAt(r.place.start).name, _)))

  /** `edits` are the new texts for some places. */
  private def edited(analysis: Analysis, edits: List[(Span, String)]): Json =
    val byFile = edits.groupBy((span, _) => analysis.sourceAt(span.start))
    obj("changes" -> Json.Object(byFile.toVector.map((source, some) => uriOf(source.name) -> of(some.map((span, text) => obj("range" -> rangeIn(source, span), "newText" -> text))))))

  /** The definitions of the project whose names have the letters of `query`, in their order. */
  private def symbolsWith(query: String): Json =
    val wanted = query.toLowerCase
    def fits(name: String) =
      val rest = name.toLowerCase.iterator
      wanted.forall(letter => rest.contains(letter))
    def all(file: Path, some: Seq[Json], around: Option[String]): Seq[Json] = some.flatMap { one =>
      val name = one("name").text.getOrElse("")
      val own = obj(Seq[(String, Json)]("name" -> name, "kind" -> one("kind"), "location" -> obj("uri" -> file.toUri.toString, "range" -> one("selectionRange"))) ++ around.map("containerName" -> Json.Text(_))*)
      (if fits(name) then Seq(own) else Nil) ++ all(file, one("children").items, Some(name))
    }
    workspace.opened.keys.filter(_.toString.endsWith(".jez")).lastOption.fold(of(Nil)) { file =>
      of(analysisOf(file).sources.toList.map(source => absolute(source.name)).filter(Files.exists(_)).flatMap(file => all(file, symbols(file).items.toList, None)))
    }

  private def symbols(file: Path): Json =
    val analysis = analysisOf(file)
    val source = sourceOf(analysis, file)
    val tree = source.flatMap(source => analysis.file(source.name)).map(_.tree)
    def made(name: String, kind: Int, span: Span, inside: List[Statement]): Option[Json] = source.map { source =>
      val place = Names.in(source.text.substring(span.start - source.start, span.end - source.start), span.start).find(one => one.name == name && !one.isAnnotation).fold(Span(span.start, span.start))(_.span)
      obj("name" -> (if name.isEmpty then "?" else name), "kind" -> kind, "range" -> rangeIn(source, span), "selectionRange" -> rangeIn(source, place), "children" -> of(all(inside)))
    }
    def all(statements: List[Statement]): List[Json] = statements.flatMap {
      case one @ Definition.Function(_, name, _, _, _, _, _)   => made(name, 12, one.span, Nil)
      case one @ Definition.Record(_, name, _, _, _, inside, _) => made(name, 23, one.span, inside)
      case one @ Definition.Class(_, name, _, _, _, inside, _)  => made(name, 5, one.span, inside)
      case one @ Definition.Trait(_, name, _, _, inside)       => made(name, 11, one.span, inside)
      case one @ Definition.Enum(_, name, _, _, inside, _)     => made(name, 10, one.span, inside)
      case one @ Definition.EnumCase(name, _, _)               => made(name, 22, one.span, Nil)
      case one @ Definition.Object(_, name, _, inside, _)      => made(name, 2, one.span, inside)
      case one @ Definition.Alias(_, name, _, _)               => made(name, 26, one.span, Nil)
      case one: Definition.Extension                           => made(one.target.name, 3, one.span, one.members)
      case Definition.Companion(inside)                        => all(inside)
      case one: Definition.Value                               => one.target.names.flatMap(made(_, 14, one.span, Nil))
      case _                                                   => Nil
    }
    of(tree.fold(Nil)(tree => all(tree.statements)))

  // Completion

  private def completion(file: Path, params: Json): Json =
    val text = workspace.read(file)
    val offset = offsetIn(text, params("position"))
    val found = workspace.candidates(file, offset)
    of(found.map { one =>
      val kind = one.kind match
        case Notes.Kind.Variable => 6
        case Notes.Kind.Field    => 5
        case Notes.Kind.Value    => 21
        case Notes.Kind.Function => 3
        case Notes.Kind.Method   => 2
        case Notes.Kind.Type     => 7
        case Notes.Kind.Case     => 20
        case Notes.Kind.Package  => 9
        case Notes.Kind.Word     => 14
      // The closest names come first.
      val order = one.kind match
        case Notes.Kind.Variable | Notes.Kind.Field => "0"
        case Notes.Kind.Case | Notes.Kind.Value     => "1"
        case Notes.Kind.Word                        => "3"
        case _                                      => "2"
      val written = if Names.isName(one.name) || one.kind == Notes.Kind.Word then one.name else s"`${one.name}`"
      obj("label" -> one.name, "kind" -> kind, "detail" -> one.detail, "sortText" -> s"$order${one.name}", "insertText" -> written)
    })

  private def signatureHelp(file: Path, params: Json): Json =
    val text = workspace.read(file)
    val offset = offsetIn(text, params("position"))
    // Without a value behind the comma, there is no argument yet.
    val before = text.take(offset).reverseIterator.find(!_.isWhitespace)
    val needsValue = before.exists("(,".contains(_))
    def find(analysis: Analysis) = sourceOf(analysis, file).flatMap { source =>
      val at = source.start + offset
      analysis.notes.calls.filter { call =>
        // A call that somebody is still writing has no closing parenthesis.
        val isClosed = source.text.lift(call.span.end - source.start - 1).exists(")}".contains(_))
        call.span.start < at && (at < call.span.end || at == call.span.end && !isClosed) && parenthesisIn(source, call).exists(_ < at)
      }.minByOption(call => call.span.end - call.span.start).map(_ -> at)
    }
    val found = if needsValue then workspace.withText(file, text.patch(offset, Workspace.marker, 0))(find(workspace.check(file))) else find(analysisOf(file))
    found.fold(Json.Null) { (call, at) =>
      val shown = Descriptions.parameters(call.params, call.types)
      val index = call.args.indexWhere((_, span) => at <= span.end) match
        case -1    => call.args.length
        case found => found
      val active = call.args.lift(index).flatMap(_._1).map(name => call.params.indexWhere(_.name == name)).getOrElse(index.min(call.params.length - 1))
      obj(
        "signatures" -> of(List(obj("label" -> s"${call.name}${shown.mkString("(", ", ", ")")}", "parameters" -> of(shown.map(one => obj("label" -> one)))))),
        "activeSignature" -> 0,
        "activeParameter" -> active.max(0)
      )
    }

  /** Where the arguments of a call start. */
  private def parenthesisIn(source: Source, call: Notes.Called): Option[Int] =
    val text = source.text
    val from = call.args.headOption.fold(call.span.end)((_, span) => span.start) - source.start
    val at = text.lastIndexWhere(c => c == '(' || c == '{', (if call.args.isEmpty then from - 1 else from).min(text.length - 1))
    Option.when(at >= call.span.start - source.start)(at + source.start)

  // Fixes

  private def fixes(file: Path, params: Json): Json =
    val analysis = analysisOf(file)
    of(sourceOf(analysis, file).toList.flatMap { source =>
      val from = source.start + offsetIn(source.text, params("range")("start"))
      val to = source.start + offsetIn(source.text, params("range")("end"))
      val found = Fixes(workspace, file, analysis, source).all.filter(fix => fix.span.start <= to && from <= fix.span.end)
      found.map { fix =>
        val solved = params("context")("diagnostics").items.filter(_("range") == rangeIn(source, fix.span))
        obj("title" -> fix.title, "kind" -> "quickfix", "diagnostics" -> of(solved), "isPreferred" -> (found.length == 1), "edit" -> edited(analysis, fix.edits))
      }
    })

  // Hints and colors

  private def hints(file: Path, params: Json): Json =
    val analysis = analysisOf(file)
    of(sourceOf(analysis, file).toList.flatMap { source =>
      val range = params("range")
      val from = source.start + offsetIn(source.text, range("start"))
      val to = source.start + offsetIn(source.text, range("end"))
      def isShown(offset: Int) = from <= offset && offset <= to
      def position(offset: Int) = rangeIn(source, Span(offset, offset))("start")
      val types = for
        span <- analysis.withoutType(source.name) if isShown(span.end)
        one  <- analysis.references.find(one => one.isDefinition && one.place.start == span.start)
        tpe  <- typeOf(one.what)
        shown = tpe.show if tpe.known != jez.typed.Type.Unknown && shown != "_"
      yield obj("position" -> position(one.place.end), "label" -> s": ${if shown.length > 50 then shown.take(49) + "…" else shown}", "kind" -> 1)
      val copies = analysis.notes.copies.toList.filter((span, _) => isShown(span.end) && analysis.sourceAt(span.start) == source).distinctBy(_._1).map { (span, tpe) =>
        obj("position" -> position(span.end), "label" -> "copy", "paddingLeft" -> true, "tooltip" -> s"This makes a copy, to use the value as ${tpe.show}")
      }
      types ++ copies
    })

  private def typeOf(what: AnyRef): Option[jez.typed.Type] = what match
    case variable: Variable => Some(variable.tpe)
    case field: ObjectField => field.tpe
    case value: jez.typed.FileValue => value.tpe
    case _                  => None

  private def colors(file: Path): Json =
    val analysis = analysisOf(file)
    val data = mutable.ArrayBuffer.empty[Json]
    for source <- sourceOf(analysis, file) do
      var (line, column) = (0, 0)
      for one <- analysis.references if analysis.sourceAt(one.place.start) == source do
        val (nextLine, nextColumn) = linesOf(source).position(one.place.start - source.start)
        val (sort, isMutable) = analysis.sortOf(one.what)
        val tokenType = tokenTypes.indexOf(sort match
          case analysis.Sort.Class         => "class"
          case analysis.Sort.Enum          => "enum"
          case analysis.Sort.Trait         => "interface"
          case analysis.Sort.Case          => "enumMember"
          case analysis.Sort.TypeName      => "type"
          case analysis.Sort.TypeParameter => "typeParameter"
          case analysis.Sort.Parameter     => "parameter"
          case analysis.Sort.Variable      => "variable"
          case analysis.Sort.Field         => "property"
          case analysis.Sort.Function      => "function"
          case analysis.Sort.Method        => "method"
        )
        val modifiers = List(one.isDefinition, isMutable, one.key.exists(_.isLibrary)).zipWithIndex.collect { case (true, bit) => 1 << bit }.sum
        val lineStep = nextLine - 1 - line
        data ++= List[Json](lineStep, if lineStep == 0 then nextColumn - 1 - column else nextColumn - 1, one.place.end - one.place.start, tokenType, modifiers)
        line = nextLine - 1
        column = nextColumn - 1
    obj("data" -> of(data))

object LanguageServer:

  /** What the editor gets instead of an answer. */
  final class Problem(message: String, val code: Int = -32803) extends Exception(message)

  private val tokenTypes = List("type", "class", "enum", "interface", "typeParameter", "parameter", "variable", "property", "enumMember", "function", "method")
  private val tokenModifiers = List("declaration", "mutable", "defaultLibrary")

  private def absolute(name: String): Path = Path.of(name).toAbsolutePath.normalize
  private def uriOf(name: String): String = absolute(name).toUri.toString

  private def fileOf(document: Json): Option[Path] = document("uri").text.flatMap { uri =>
    try Some(Path.of(URI(uri)).toAbsolutePath.normalize)
    catch case NonFatal(_) => None
  }

  /** Lines and characters count from 0. */
  private[lsp] def offsetIn(text: String, line: Int, character: Int): Int =
    var start = 0
    var left = line
    while left > 0 && start >= 0 do
      start = text.indexOf('\n', start) + 1
      if start == 0 then start = -1
      left -= 1
    if start < 0 then text.length
    else
      val end = text.indexOf('\n', start) match
        case -1  => text.length
        case end => end
      (start + character).min(end)
