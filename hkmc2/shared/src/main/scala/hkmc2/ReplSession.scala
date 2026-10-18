package hkmc2

import scala.collection.mutable

import hkmc2.utils.*, shorthands.*
import hkmc2.Message.MessageContext
import hkmc2.semantics.*
import hkmc2.semantics.Elaborator.{State, Ctx}
import hkmc2.codegen.*
import hkmc2.codegen.js.JSBuilder
import hkmc2.syntax.Tree


/** Compiles a notebook document into a graph of reactive nodes, for hosts that run each node
  * separately and re-run it when its inputs change (as in an Observable-style runtime).
  *
  * The document is divided into blocks separated by blank lines, as in diff tests.
  * Each block is elaborated in the context left by the previous ones, so a block can only refer to
  * definitions of the blocks above it. On `update`, the session keeps the blocks preceding the first one
  * whose text or position changed, and elaborates again from that block.
  *
  * Each top-level definition group of a block becomes one node. A group consists of the statements
  * that define the same symbol (such as a class and its companion module, or a `let` declaration and
  * its initialization) or that depend on each other (such as mutually recursive functions).
  * A node is lowered and optimized on its own, and its JavaScript code is an async function body that
  * receives its inputs as parameters (see `Node.params`) and returns an object of its outputs.
  *
  * JavaScript names are allocated in one scope per block, nested in the scope of the previous block,
  * so that compiling an unchanged block in the same context reproduces the same names and code.
  *
  * The session-wide `echo` function is provided by the host as an input of every node.
  * The host's `recho` object (the Recho standard library) is an input of the nodes that refer to it.
  * The runtime helpers referred to by generated code and the modules the notebook imports are
  * listed in `Result.requiredImports`: the host must bind them, under the given names, around every node body.
  *
  * Imports of `std/X.mls` designate the standard library: the file `X.mls` next to `predefFile`, whose
  * import is then static, or else a module that the host provides (`X.mls` is in `hostStdModules`).
  *
  * TODO: Assignments to a `let` variable of another node are not supported: the assigning node
  *   receives the variable as a parameter, so the assignment is not seen by other nodes.
  */
class ReplSession
    (paths: MLsCompiler.Paths, file: io.Path, predefFile: Opt[io.Path], hostStdModules: Set[Str] = Set.empty)
    (using cctx: CompilerCtx):
  import ReplSession.*

  private given State = new State

  private val tl: TL = new TraceLogger:
    override def doTrace: Bool = false
  private given TL = tl

  private given SymbolPrinter = new SymbolPrinter(Scope.empty(Scope.Cfg.default.copy(
    escapeChars = false,
    useSuperscripts = true,
    includeZero = true,
  )))

  /** Notebooks use the latest language version, with the new resolution. */
  private val baseConfig: Config =
    cctx.rootConfig.copy(language = Config.Language.latest)

  /** Diagnostics reported while setting up the session, which are not specific to any block. */
  private val setupDiagnostics = mutable.Buffer.empty[Diagnostic]

  private lazy val prelude: Ctx =
    given Raise = setupDiagnostics += _
    val ctx = cctx.getPrelude(paths.preludeFile).ctx
    State.initRuntimeSymbolsFromFile(paths.runtimeSourceFile, ctx)(using tl, summon, cctx)
    ctx

  /** The symbol of the `echo` function the host provides to every node. */
  private val echoSymbol = new VarSymbol(Tree.Ident(echoName), erasedType = N)

  /** The symbol of the `recho` object the host provides to the nodes that refer to it.
    * It is treated like a top-level definition preceding the document, which later blocks can shadow.
    * Like the default import of a JavaScript module, its members are accessed dynamically. */
  private val rechoSymbol =
    val sym = new VarSymbol(Tree.Ident(rechoName), erasedType = N)
    given ResolutionContext = summon[State].newResolverState.context
    sym.currentShapes.add(DynShape())
    sym

  /** The state after the session setup, preceding the first block of the document. */
  private lazy val initialState: BlockState =
    given Raise = setupDiagnostics += _
    val scope = Scope.empty(Scope.Cfg.default)
    scope.addToBindings(State.importSymbol, "import", shadow = false)
    def helper(sym: Symbol, source: ImportSource) = RequiredImport(scope.allocateName(sym), source)
    val helpers =
      bindImport(scope, State.runtimeSymbol, paths.runtimeFile.toString).get
      :: helper(State.definitionMetadataSymbol, ImportSource.GlobalSymbol("mlscript.definitionMetadata"))
      :: helper(State.prettyPrintSymbol, ImportSource.GlobalSymbol("mlscript.prettyPrint"))
      :: Nil
    val echoNme = scope.allocateName(echoSymbol)
    assert(echoNme === echoName, echoNme)
    val rechoNme = scope.allocateName(rechoSymbol)
    assert(rechoNme === rechoName, rechoNme)
    val ctx = prelude.nestLocal("notebook") + (echoName -> echoSymbol) + (rechoName -> rechoSymbol)
    val empty = BlockState(SourceBlock("", 0, 0), ctx, identity, scope, Nil, helpers,
      Set[ScopedSymbol](rechoSymbol), Map[Symbol, Str](rechoSymbol -> rechoName), Map.empty)
    predefFile match
    case N => empty
    case S(predef) =>
      // * Like diff tests, make the standard library available by default.
      import Tree.*
      val trees =
        PrefixApp(Keywrd(syntax.Keyword.`import`), StrLit(predef.toString))
        :: Open(Ident("Predef"))
        :: Nil
      given Config = baseConfig
      val blk = new Tree.Block(trees)
      val (elaborated, newCtx) = elaborate(blk, ctx.nestLocal("predef"), prelude)
      val scp = scope.nest
      val imports = elaborated.stats.flatMap:
        case imp: Import => bindImport(scp, imp.sym, imp.str)
        case _ => N
      empty.copy(ctx = newCtx, scope = scp, imports = helpers ::: imports)

  /** Binds the default import of a module, which the host is to provide.
    * Returns `N` if another import of the same module is already bound, as the symbol then shares its name. */
  private def bindImport(scope: Scope, sym: Symbol, path: Str)(using Raise): Opt[RequiredImport] =
    Option.when(scope.bindDefaultImport(sym, path)):
      RequiredImport(scope.lookup(sym).get, ImportSource.Module(path, N))

  /** Resolves the imports of `std/X.mls` to the file `X.mls` of the standard library (the directory of
    * `predefFile`), so that the import is static and its definitions can be used in patterns; if there is
    * no such file, the import is left to the host, provided that it has the module (see `hostStdModules`).
    * Imports of `.mls` files that do not exist are reported and removed: otherwise, the elaborator would
    * crash on a missing relative file, and a missing standard library module would become an import that
    * the host cannot load, which would make every node fail. */
  private def checkImports(trees: Ls[Tree])(using Raise): Ls[Tree] =
    import Tree.*, syntax.Keyword
    def missing(lit: Tree, msg: Message): N.type =
      raise(ErrorReport(msg -> lit.toLoc :: Nil, source = Diagnostic.Source.Compilation))
      N
    def resolve(arg: Tree): Opt[Tree] = arg match
      case lit @ StrLit(path) if path.startsWith("std/") && path.endsWith(".mls") =>
        predefFile.map(_.up / io.RelPath(path.stripPrefix("std/"))).filter(cctx.fs.exists) match
        case S(file) => S(StrLit(file.toString).withLocOf(lit))
        case N if hostStdModules.contains(path.stripPrefix("std/")) => S(arg)
        case N => missing(lit,
          msg"There is no standard library module `${path.stripPrefix("std/").stripSuffix(".mls")}`.")
      case lit @ StrLit(path) if path.endsWith(".mls") && (path.startsWith(".") || path.startsWith("/")) =>
        val target = if path.startsWith("/") then io.Path(path) else file.up / io.RelPath(path)
        if cctx.fs.exists(target) then S(arg) else missing(lit, msg"Cannot find module `${path}`.")
      case app @ InfixApp(path, as @ Keywrd(Keyword.`as`), alias) =>
        resolve(path).map: resolved =>
          if resolved is path then arg else InfixApp(resolved, as, alias).withLocOf(app)
      case _ => S(arg)
    trees.flatMap:
      case imp @ PrefixApp(kw @ Keywrd(Keyword.`import`), arg) =>
        resolve(arg).map: resolved =>
          if resolved is arg then imp else PrefixApp(kw, resolved).withLocOf(imp)
      case tree => S(tree)

  private def elaborate(blk: Tree.Block, ctx: Ctx, prelude: Ctx)(using Config, Raise): (Term.Blk, Ctx) =
    val elaborationConfig = Config.elaborationConfig(blk)
    elaborationConfig.givenIn:
      Elaborator(tl, file.up, prelude).topLevel(blk)(using ctx)

  private var blocks: Vector[BlockState] = Vector.empty

  def update(document: Str): Result =
    try
      val sources = splitBlocks(document)
      val reused = blocks.iterator.zip(sources).takeWhile((b, s) => b.source === s).size
      blocks = blocks.take(reused)
      sources.drop(reused).foreach: src =>
        blocks :+= compileBlock(blocks.size, src, blocks.lastOption.getOrElse(initialState))
      val last = blocks.lastOption.getOrElse(initialState)
      Result(
        blocks.iterator.flatMap(_.nodes).toList,
        last.imports,
        setupDiagnostics.iterator.map(d => polishSetup(toDiag(d, N))).toList,
        reused,
      )
    catch case err: Throwable if recoverable(err) =>
      // * Only a failure to set up the session (such as a broken standard library) gets here,
      // * as `compileBlock` turns the failures of a block into a failed node.
      // * The blocks compiled so far are kept, and the next update tries the setup again.
      Result(Nil, Nil,
        setupDiagnostics.iterator.map(d => polishSetup(toDiag(d, N))).toList
          ::: crashDiag(err, N, Diagnostic.Source.Compilation, "notebook session setup") :: Nil,
        0)

  private def toDiag(d: Diagnostic, src: Opt[(SourceBlock, Origin)]): Diag =
    def range(loc: Loc): Opt[Range] = src.collect:
      case (blk, origin) if loc.origin is origin =>
        Range(blk.startOffset + loc.spanStart, blk.startOffset + loc.spanEnd)
    Diag(d.kind, d.source, d.theMsg, d.allMsgs.map((msg, loc) => (msg.show, loc.flatMap(range))))

  private def isError(d: Diagnostic): Bool = d.kind isnt Diagnostic.Kind.Warning

  /** Compiles a block. Nothing that goes wrong while compiling it escapes: a crash becomes a failed node
    * with a diagnostic located at the block. */
  private def compileBlock(index: Int, src: SourceBlock, prev: BlockState): BlockState =
    try compileBlockImpl(index, src, prev)
    catch case err: Throwable if recoverable(err) =>
      val range = Range(src.startOffset, src.startOffset + src.text.length)
      val (key, anonCounts) = anonKey(prev.anonCounts, src.text)
      val node = failedNode(key, range, Nil, echoName :: Nil,
        crashDiag(err, S(range), Diagnostic.Source.Compilation, "block") :: Nil)
      prev.copy(source = src, scope = prev.scope.nest, nodes = node :: Nil, anonCounts = anonCounts)

  private def compileBlockImpl(index: Int, src: SourceBlock, prev: BlockState): BlockState =
    val origin = Origin(file, src.startLine, new FastParseHelpers(src.text))
    val blockRange = Range(src.startOffset, src.startOffset + src.text.length)
    val diags = mutable.Buffer.empty[Diagnostic]
    given Raise = diags += _
    val config0 = prev.configModify(baseConfig)
    val scope = prev.scope.nest

    def rangeOf(stats: Iterable[Statement]): Range =
      val locs = stats.iterator.flatMap(_.toLoc).filter(_.origin is origin).toList
      if locs.isEmpty then blockRange
      else Range(src.startOffset + locs.map(_.spanStart).min, src.startOffset + locs.map(_.spanEnd).max)

    def textOf(range: Range): Str =
      src.text.substring(range.start - src.startOffset, range.end - src.startOffset)

    var anonCounts = prev.anonCounts
    def keyFor(outputs: Ls[Str], range: Range): Str =
      if outputs.nonEmpty then outputs.mkString(",")
      else
        val (key, counts) = anonKey(anonCounts, textOf(range))
        anonCounts = counts
        key

    /** The diagnostics as the host is to show them, with `range` as the fallback location. */
    def polished(diagnostics: Iterable[Diagnostic], range: Range): Ls[Diag] =
      polish(diagnostics.iterator.map(toDiag(_, S(src, origin))).toList, src, range)

    def failed(outputs: Ls[Str], inputs: Ls[Str], range: Range, diagnostics: Iterable[Diagnostic], extra: Ls[Diag] = Nil): Node =
      failedNode(keyFor(outputs, range), range, outputs, inputs, polished(diagnostics, range) ::: extra)

    // * Which phase a crash during elaboration happened in, for its diagnostic.
    var phase = Diagnostic.Source.Parsing

    def failedBlock(err: Throwable): BlockState =
      val node = failed(Nil, echoName :: Nil, blockRange, diags.toList, crashDiag(err, S(blockRange), phase, "block") :: Nil)
      prev.copy(source = src, scope = scope, nodes = node :: Nil, anonCounts = anonCounts)

    val elaborated =
      try
        given Config = config0
        val parser = new syntax.Parser(origin, new syntax.Lexer(origin, dbg = false).bracketedTokens,
            syntax.ParseRules(), summon[Raise], dbg = false):
          def doPrintDbg(msg: => Str): Unit = ()
        val trees = parser.parseAll(parser.block(allowNewlines = true))
        phase = Diagnostic.Source.Typing
        Right(elaborate(new Tree.Block(checkImports(trees)), prev.ctx.nestLocal(s"block:${index + 1}"), prelude)(using config0))
      catch case err: Throwable if recoverable(err) => Left(err)

    val (blk, newCtx) = elaborated match
      case Left(err) => return failedBlock(err)
      case Right(res) => res
    
    val configModify = blk.stats.foldLeft(prev.configModify):
      case (modify, sc: SetConfig) => cfg => sc.modify(modify(cfg))
      case (modify, _) => modify
    given config: Config = Config.extractConfigFromStats(blk)(using config0)
    given Ctx = newCtx

    val imports = blk.stats.flatMap:
      case imp: Import => bindImport(scope, imp.sym, imp.str)
      case _ => N

    val res = blk.res match
      case Term.Lit(Tree.UnitLit(false)) => Nil
      case res => res :: Nil
    val stats = blk.stats.filter:
      case _: Import | _: SetConfig => false
      case _ => true
    ::: res

    // * The symbols defined by the statements of this block, in order of definition.
    val defined = stats.flatMap(definedBy).distinct
    defined.foreach: sym =>
      if scope.lookup(sym).isEmpty then scope.allocateName(sym)
    def nme(sym: Symbol): Str = scope.lookup(sym).getOrElse(lastWords(s"no name for ${sym}"))

    if diags.exists(isError) then
      // * Later blocks may refer to the definitions of this block, whose erased types must then be set.
      // * An Erasure crash should not hide the diagnostics of the block.
      try Erasure(blk)
      catch case err: Throwable if recoverable(err) => ()
      val outputs = defined.map(nme)
      val node = failed(outputs, inputsOf(stats, defined, prev.topLevel, prev.outputs), blockRange, diags.toList)
      return BlockState(src, newCtx, configModify, scope, node :: Nil, prev.imports ::: imports,
        prev.topLevel ++ defined, prev.outputs ++ defined.map(s => s -> nme(s)), anonCounts)

    val topLevel: Set[ScopedSymbol] = prev.topLevel ++ defined
    var outputs = prev.outputs ++ defined.map(s => s -> nme(s))

    // * Statements that define the same symbol or that depend on each other are lowered together.
    val definers: Map[ScopedSymbol, Ls[Statement]] =
      stats.flatMap(st => definedBy(st).map(_ -> st)).groupMap(_._1)(_._2)
    def succs(st: Statement): Ls[Statement] =
      (definedBy(st).flatMap(definers) ++ refsOf(st, topLevel).flatMap(definers.getOrElse(_, Nil)))
        .filterNot(_ is st)
    val groups = SccAnalysis.sccsFrom(succs, stats)
      .map(g => stats.filter(st => g.exists(_ is st))) // * keep source order inside a group
      .sortBy(g => stats.indexWhere(_ is g.head))

    val blockDiags = diags.toList
    diags.clear()

    val nodes = groups.map: group =>
      val groupDefined = group.flatMap(definedBy).distinct
      val range = rangeOf(group)
      def failedGroup(extra: Ls[Diag]) =
        failed(groupDefined.map(nme), inputsOf(group, groupDefined, topLevel, outputs), range, diags.toList, extra)
      try
        val (node, hidden) = compileNode(group, groupDefined, topLevel, outputs, scope, range)
        if diags.exists(isError) then failedGroup(Nil)
        else
          outputs ++= hidden
          node.copy(key = keyFor(node.outputs, range), diagnostics = polished(diags, range))
      catch case err: Throwable if recoverable(err) =>
        failedGroup(crashDiag(err, S(range), Diagnostic.Source.Compilation, "definition") :: Nil)
      finally diags.clear()

    // * Diagnostics of the block as a whole go to the node they are located in, or to the first node.
    val nodesWithDiags =
      if blockDiags.isEmpty then nodes
      else
        val withCarrier =
          if nodes.nonEmpty then nodes
          else Node(keyFor(Nil, blockRange), blockRange, Nil, Nil, echoName :: Nil, Nil, "return {};", Nil) :: Nil
        val byNode = blockDiags.groupBy: d =>
          val start = toDiag(d, S(src, origin)).locations.iterator.flatMap(_._2).nextOption().map(_.start)
          withCarrier.indexWhere(n => start.exists(s => s >= n.range.start && s <= n.range.end)) max 0
        withCarrier.zipWithIndex.map: (n, i) =>
          n.copy(diagnostics = polished(byNode.getOrElse(i, Nil), n.range) ::: n.diagnostics)

    BlockState(src, newCtx, configModify, scope, nodesWithDiags, prev.imports ::: imports,
      topLevel, outputs, anonCounts)
  end compileBlockImpl

  /** Lowers a definition group and generates its JavaScript code.
    * Returns the node (whose key is to be determined) and its hidden outputs. */
  private def compileNode
      (group: Ls[Statement], defined: Ls[ScopedSymbol], topLevel: Set[ScopedSymbol],
        outputs: Map[Symbol, Str], scope: Scope, range: Range)
      (using Config, Ctx, Raise)
      : (Node, Ls[(Symbol, Str)]) =
    val preserve: Set[ScopedSymbol] = topLevel ++ outputs.keysIterator.collect:
      case s: BlockMemberSymbol => s
    val runtimeImport = Import(State.runtimeSymbol, paths.runtimeFile.toString, paths.runtimeFile)(N)
    val blk = new Term.Blk(runtimeImport :: group, Term.Lit(Tree.UnitLit(false)))
    given Erasure = Erasure(blk)
    val lowered = new Lowering().program(blk, preserve)
    // * Definitions that the optimizer introduces at the top level (such as the function into which
    // * `TailRecOpt` merges mutually recursive functions) may be referred to by the code of later nodes,
    // * into which the optimizer can inline the code of this one. So they become hidden outputs.
    var internal: Set[BlockMemberSymbol] = Set.empty
    val pipeline = new CompilationPipeline:
      override def extraSymbolsToPreserveFrom(prog: Program): Set[ScopedSymbol] =
        internal = prog.main match
          case Scoped(syms, _) => syms.iterator.collect { case b: BlockMemberSymbol => b }.toSet
          case _ => Set.empty
        internal.toSet
    val prog = pipeline.run(lowered, _.showAsTree, preserve, tl)
    val hidden = internal.toList.filterNot(defined.contains).sortBy(_.uid)
    val hiddenNames = hidden.map(s => s -> scope.allocateName(s))
    val discardResult: Return => Block =
      case Return(res) => Assign(NoSymbol, res, End())
    val main = prog.main match
      case Scoped(syms, body) => Scoped(syms.filterNot(hidden.contains), body.mapReturn(discardResult))
      case body => body.mapReturn(discardResult)
    val jsb = new JSBuilder
    val (imports, decls, body) = scope.nest.givenIn(jsb.hostedWorksheet(prog.copy(main = main)))
    def nme(sym: Symbol): Str = scope.lookup(sym).getOrElse(lastWords(s"no name for ${sym}"))
    val userOutputs = defined.map(nme)
    val allOutputs = userOutputs ::: hiddenNames.map(_._2)
    // * The dependencies are read off the elaborated statements, as the optimizer may have inlined
    // * a dependency away; but cross-node inlining may also introduce references to other nodes.
    val deps =
      (group.flatMap(refsOf(_, topLevel)) ++ prog.main.freeVars.iterator.filter(outputs.contains))
        .filterNot(s => defined.contains(s) || hidden.contains(s))
    val inputs = inputNames(deps, outputs)
    val code = Ls(
      if allOutputs.isEmpty then "" else allOutputs.mkString("let ", ", ", ";"),
      decls.stripBreaks.mkString(100).trim,
      body.stripBreaks.mkString(100).trim,
      if allOutputs.isEmpty then "return {};" else allOutputs.mkString("return { ", ", ", " };"),
    ).filter(_.nonEmpty).mkString("\n")
    val node = Node("", range, userOutputs, hiddenNames.map(_._2), inputs,
      imports.map(i => RequiredImport(i.name, ImportSource.Module(i.path, i.member))), code, Nil)
    (node, hiddenNames)

end ReplSession


object ReplSession:

  /** The name under which every node receives the host's `echo` function. */
  val echoName = "echo"

  /** The name under which the nodes that refer to it receive the host's `recho` object. */
  val rechoName = "recho"

  /** A range of offsets in the document (`end` exclusive). */
  case class Range(start: Int, end: Int)

  /** A diagnostic, with each of its messages located in the document when possible.
    * The diagnostics of nodes are polished (see `polish`): they are worded for end users, and every
    * location has a range. `kind` is `Internal` only for compiler bugs (crashes and failed assertions).
    * @param detail the raw text of the compiler's diagnostics (or of the crash, with its stack trace)
    *   from which this one was made, for bug reports. */
  case class Diag(
    kind: Diagnostic.Kind,
    source: Diagnostic.Source,
    message: Str,
    locations: Ls[(Str, Opt[Range])],
    detail: Opt[Str] = N,
  ):
    def isError: Bool = kind isnt Diagnostic.Kind.Warning

  enum ImportSource:
    /** The default export of a module (or the module itself, if it has none) when `member` is `N`,
      * and the export named `member` otherwise. */
    case Module(path: Str, member: Opt[Str])
    /** The value of `globalThis.Symbol.for(key)`. */
    case GlobalSymbol(key: Str)

  case class RequiredImport(name: Str, source: ImportSource)

  /** A node of the reactive graph.
    * @param key identifies the node across updates: an unchanged node keeps its key.
    * @param outputs the user-visible names the node defines.
    * @param hiddenOutputs the internal names the node defines, which other nodes may also use.
    * @param inputs the names the node uses, `echo` first, then `recho` if the node refers to it,
    *   then outputs of earlier nodes in alphabetical order.
    * @param imports modules the node itself needs bound to the given names, besides the session's.
    * @param body the body of an async function with parameters `params`, which returns an object
    *   of the node's outputs and hidden outputs; if the node failed to compile, it throws an error. */
  case class Node(
    key: Str,
    range: Range,
    outputs: Ls[Str],
    hiddenOutputs: Ls[Str],
    inputs: Ls[Str],
    imports: Ls[RequiredImport],
    body: Str,
    diagnostics: Ls[Diag],
  ):
    def params: Ls[Str] = inputs ::: imports.map(_.name)

  /** @param nodes the nodes of the document, in an order compatible with their dependencies.
    * @param requiredImports the names that the host must bind around every node body.
    * @param firstRecompiledBlock the index of the first block that this update compiled anew. */
  case class Result(
    nodes: Ls[Node],
    requiredImports: Ls[RequiredImport],
    diagnostics: Ls[Diag],
    firstRecompiledBlock: Int,
  )

  private[hkmc2] case class SourceBlock(text: Str, startOffset: Int, startLine: Int)

  /** Whether a failure while compiling is to be reported rather than propagated.
    * Stack overflows are included: they are caught as `RangeError`s in JavaScript, and
    * on the JVM, a `StackOverflowError` unwinds the stack, which leaves the session usable. */
  private[hkmc2] def recoverable(err: Throwable): Bool =
    scala.util.control.NonFatal(err) || err.isInstanceOf[StackOverflowError]

  private def causes(err: Throwable): Iterator[Throwable] =
    Iterator.iterate(err)(_.getCause).takeWhile(_ isnt null).take(16)

  private def isStackOverflow(err: Throwable): Bool = causes(err).exists: e =>
    e.isInstanceOf[StackOverflowError] || {
      val msg = String.valueOf(e.getMessage)
      msg.contains("Maximum call stack size exceeded") || msg.contains("too much recursion")
    }

  /** The raw description of a crash, with the start of its stack trace. */
  private def crashDetail(err: Throwable): Str =
    val frames = err.getStackTrace.iterator.take(40).map(f => s"  at $f").toList
    (err.toString :: frames).mkString("\n")

  /** The diagnostic of a crash while compiling `what` (such as `"block"` or `"definition"`). */
  private[hkmc2] def crashDiag(err: Throwable, range: Opt[Range], source: Diagnostic.Source, what: Str): Diag =
    val fileNotFound = causes(err).collectFirst:
      case e: io.FileSystem.FileNotFoundException => e.getMessage.stripPrefix("File not found: ")
    val (kind, msg) =
      if isStackOverflow(err) then Diagnostic.Kind.Error ->
        s"This $what is too large or too deeply nested for the compiler. Try splitting it into smaller definitions."
      else fileNotFound match
        case S(path) => Diagnostic.Kind.Error -> s"Cannot find the file `$path`."
        case N => Diagnostic.Kind.Internal -> s"The compiler hit an internal error on this $what."
    Diag(kind, source, msg, (msg, range) :: Nil, S(crashDetail(err)))

  /** A node that failed to compile: its body throws the messages of its errors. */
  private def failedNode(key: Str, range: Range, outputs: Ls[Str], inputs: Ls[Str], diagnostics: Ls[Diag]): Node =
    val msg = diagnostics.filter(_.isError).map(_.message).distinct match
      case Nil => "This code failed to compile."
      case msgs => msgs.mkString("\n")
    Node(key, range, outputs, Nil, inputs, Nil,
      s"throw new globalThis.Error(${JSBuilder.makeStringLiteral(msg)});", diagnostics)

  /** The key of an anonymous node of the given text, made unique with the counts of the keys so far. */
  private def anonKey(counts: Map[Str, Int], text: Str): (Str, Map[Str, Int]) =
    val base = s"#${hash(text)}"
    val count = counts.getOrElse(base, 0)
    (if count === 0 then base else s"$base~$count", counts + (base -> (count + 1)))

  /** The raw text of a diagnostic, for bug reports. */
  private def rawText(d: Diag): Str =
    val lines = d.locations match
      case Nil => d.message :: Nil
      case locs => locs.map: (msg, range) =>
        range.fold(msg)(r => s"$msg [${r.start}-${r.end}]")
    (s"${d.kind}/${d.source}: ${lines.head}" :: lines.tail.map("  " + _)).mkString("\n")

  /** Polishes the session setup diagnostics, which have no location in the document. */
  private def polishSetup(d: Diag): Diag =
    val msg = if d.kind is Diagnostic.Kind.Internal
      then "The notebook session hit an internal error while loading the standard library."
      else normalizeMessage(d.message)
    Diag(d.kind, d.source, msg, (msg, N) :: Nil, d.detail.orElse(S(rawText(d))))

  /** Backquotes quoted names, capitalizes the message, and ends it with a period. */
  private def normalizeMessage(msg: Str): Str =
    val quoted = "'([^'\\s]+)'".r.replaceAllIn(msg.trim, m => java.util.regex.Matcher.quoteReplacement(s"`${m.group(1)}`"))
    val cap = if quoted.nonEmpty && quoted.head.isLower then s"${quoted.head.toUpper}${quoted.tail}" else quoted
    if cap.isEmpty || cap.endsWith(".") || cap.endsWith("?") || cap.endsWith("!") then cap else cap + "."

  private def article(desc: Str): Str =
    if desc.nonEmpty && "aeiouAEIOU".contains(desc.head) then s"an $desc" else s"a $desc"

  /** Describes a value from the compiler's description of the literal it comes from, or of the
    * definition it refers to (such as "Function 'f'", whose name keeps its case). */
  private def describeValue(desc: Str): Str =
    val (kind, name) = desc.span(_ =/= ' ')
    (kind.toLowerCase + name).stripSuffix(" literal") match
    case "null" => "`null`"
    case "undefined" => "`undefined`"
    case "unit" => "`()`"
    case "decimal" => "a number"
    case "boolean" | "bool" => "a Boolean"
    case d => article(d)

  private val UnexpectedChar = "unexpected character '(.*)'".r
  private val UnmatchedOpening = "Unmatched opening (.*)".r
  private val MismatchedClosing = "Mis(?:t)?matched closing (.*)".r
  private val UnexpectedClosing = "Unexpected closing (.*)".r
  private val ExpectedAfterLet = "Expected expression after 'let' binding keyword; found .* instead".r
  private val ExpectedExprStart = "Expected start of expression in this position; found .* instead".r
  private val ExpectedAfterDecl = "Expected expression after type declaration keyword; found .* instead".r
  private val ExpectedFunBody = "Expected expression or block after 'fun' binding equals sign; found .* instead".r
  private val ExpectedFound = "Expected (.*); found (.*) instead".r
  private val UnexpectedInfixKeyword = "Unexpected infix use of keyword '(.*)' here".r
  private val UnexpectedHere = "Unexpected (.*) here".r
  private val UnrecognizedTermSplit = "Unrecognized term split \\((.*)\\)\\.?".r
  private val UnrecognizedPatternSplit = "Unrecognized pattern split \\((.*)\\)\\.?".r
  private val NameNotFound = "Name not found(?: in wildcard opens)?: (.*)".r
  private val UnknownName = "Unknown name '(.*)' \\(not defined in scope nor in any opened module\\)".r
  private val InvalidClassExpr = "Invalid class expression: (.*)".r
  private val ModuleMember = "Module '(.*)' does not contain member '(.*)'".r
  private val PatternArity = ".*'(.+)' expected (\\d+) pattern (arguments?), but got (\\d+)".r
  private val Arity = ".*'(.+)' expected (\\d+) (arguments?), but got (\\d+)".r
  private val NullMember = "Null literal does not contain member '(.*)'".r
  private val NoMember = "(.*) literal does not contain member '(.*)'".r
  private val NotCallable = "(.*) cannot be called like a function\\.?".r
  private val NotConstructor = "(.*) cannot be used as a constructor pattern\\.?".r
  private val MultipleDefs = "Multiple definitions of symbol '(.*)'".r
  private val Unsupported = "Compiler reached an unsupported state: (.*)".r
  private val NotYetSupported = "(.*) not yet supported".r
  private val NoResolvedTarget = "This selection of member '(.*)' has no resolved target".r

  /** Rewords the compiler's diagnostics of a block for end users, keeping the raw text in `detail`:
    *  - the specific message of a resolution error becomes the main message;
    *  - every location gets a range: `fallback` (the range of the node or block) when the compiler
    *    gave none, and the token before an empty range (such as the end of the input);
    *  - errors that follow from an earlier one (such as parse errors that mention the erroneous
    *    tokens of a lexing error) are dropped, and their raw text goes to the `detail` of the first error;
    *  - cryptic messages are reworded. */
  private[hkmc2] def polish(diags: Ls[Diag], src: SourceBlock, fallback: Range): Ls[Diag] =
    val text = src.text
    val off = src.startOffset
    val end = off + text.length
    def clamp(i: Int): Int = (i max off) min end
    def at(r: Range): Str = text.substring(clamp(r.start) - off, clamp(r.end) - off)
    def char(i: Int): Char = text.charAt(i - off)
    def isWordChar(c: Char): Bool = c.isLetterOrDigit || c === '_' || c === '$'
    /** The token that ends before offset `i`, skipping whitespace. */
    def tokenBefore(i: Int): Opt[Range] =
      var e = clamp(i)
      while e > off && char(e - 1).isWhitespace do e -= 1
      Option.when(e > off):
        val word = isWordChar(char(e - 1))
        var s = e - 1
        while s > off && !char(s - 1).isWhitespace && isWordChar(char(s - 1)) === word do s -= 1
        Range(s, e)
    def lineStart(i: Int): Int =
      var s = clamp(i)
      while s > off && char(s - 1) =/= '\n' do s -= 1
      s
    def isFirstOnLine(i: Int): Bool = at(Range(lineStart(i), i)).trim.isEmpty
    def bracketLike(s: Str): Bool = s.nonEmpty && s.length <= 2 && s.trim === s
    /** A non-empty range inside the block. */
    def widen(r: Range): Range =
      val (s, e) = (clamp(r.start), clamp(r.end))
      if s < e then Range(s, e)
      else tokenBefore(s).getOrElse(Range(s min (end - 1) max off, (s min (end - 1) max off) + (if text.isEmpty then 0 else 1)))

    case class Polished(diag: Diag, raw: Str, rawMsg: Str)

    def polishOne(d: Diag): Polished =
      val raw = rawText(d)
      val locs0 = if d.locations.isEmpty then (d.message, N) :: Nil else d.locations
      // * Hoist the specific message of a resolution error.
      val (msg0, locs1) =
        if d.message.startsWith("Resolution error in ") && locs0.size >= 2 then
          val (main, sub) = (locs0.head, locs0(1))
          val related = (main._2, sub._2) match
            case (S(m), S(s)) if m =/= s =>
              val note = if Arity.matches(sub._1) || PatternArity.matches(sub._1) then "Defined here." else "The value comes from here."
              (note, sub._2) :: Nil
            case _ => Nil
          (sub._1, (sub._1, main._2.orElse(sub._2)) :: related ::: locs0.drop(2))
        else (d.message, locs0)
      val orig = locs1.head._2.orElse(locs1.tail.flatMap(_._2).lastOption).getOrElse(fallback)
      val mainRange = widen(orig)
      val mainText = at(mainRange)
      var kind = d.kind
      var range = mainRange
      var related = locs1.tail
      def tokenBeforeOrig = tokenBefore(orig.start)
      val msg = msg0 match
        case UnexpectedChar(c) =>
          if c === "\\t" || c === "\t" then "Tabs cannot be used for indentation; use spaces."
          else s"Unexpected character `$c`."
        case "unclosed quotation mark" =>
          val ls = lineStart(orig.start)
          val quote = at(Range(ls, orig.start)).lastIndexOf('"')
          if quote >= 0 then range = Range(ls + quote, orig.start max (ls + quote + 1))
          "This string is missing its closing quote `\"`."
        case "Found invalid escape character" =>
          if orig.start > off && char(orig.start - 1) === '\\' then range = Range(orig.start - 1, mainRange.end)
          s"Invalid escape sequence `${at(range)}` in this string."
        case UnmatchedOpening(k) =>
          if bracketLike(mainText) then s"This `$mainText` is never closed." else s"This opening $k is never closed."
        case MismatchedClosing(k) =>
          val other = locs1.lift(1).flatMap(_._2).map(at)
          other match
            case S(o) if bracketLike(mainText) && bracketLike(o) =>
              related = (s"The `$o` is opened here.", locs1(1)._2) :: locs1.drop(2)
              s"This `$mainText` does not match the opening `$o`."
            case _ => s"This closing $k does not match the opening bracket."
        case NoResolvedTarget(m) =>
          if mainText.endsWith("." + m) then s"`${mainText.stripSuffix("." + m).trim}` has no member `$m`."
          else s"There is no member `$m` here."
        case UnexpectedClosing(k) =>
          if bracketLike(mainText) then s"This `$mainText` has no matching opening bracket."
          else s"This closing $k has no matching opening bracket."
        case ExpectedAfterLet() => "Expected a name after `let`."
        case ExpectedExprStart() =>
          tokenBeforeOrig match
            case S(tok) =>
              range = tok
              if at(tok) === "is" then "Expected cases after `is`."
              else s"An expression is missing after `${at(tok)}`."
            case N => "An expression is missing here."
        case ExpectedAfterDecl() =>
          tokenBeforeOrig match
            case S(kw) =>
              range = kw
              val before = tokenBefore(kw.start).map(at)
              if before.exists(Set("let", "fun", "val", "mut", "var", "type")) then
                s"`${at(kw)}` is a keyword and cannot be used as a name."
              else s"Expected a name after `${at(kw)}`."
            case N => "Expected a name here."
        case ExpectedFunBody() =>
          tokenBeforeOrig.foreach(range = _)
          "Expected a body after `=`."
        case ExpectedFound(a, b) => s"Expected $a here, but found $b."
        case UnexpectedInfixKeyword("then") => "`then` can only follow a condition in an `if`."
        case UnexpectedInfixKeyword(k) => s"Unexpected keyword `$k` here."
        case UnexpectedHere(x) =>
          if isFirstOnLine(orig.start) then "Unexpected indentation: this line does not continue the previous one."
          else s"Unexpected $x here."
        case UnrecognizedTermSplit(_) => "Expected `then` after the condition of `if`."
        case UnrecognizedPatternSplit("juxtaposition") =>
          "Unexpected juxtaposition in this pattern: write each case on its own line, as `pattern then expression`."
        case UnrecognizedPatternSplit(x) => s"Unrecognized pattern ($x)."
        case NameNotFound(x) => s"Unknown name `$x`."
        case UnknownName(x) => s"Unknown name `$x`."
        case "Unsupported let binding shape" =>
          if mainText.contains(':') then "Type annotations are not supported on `let` bindings: write `let x = …`."
          else "Unsupported `let` binding: expected `let name = value`."
        case InvalidClassExpr(x) => s"`new` needs a class, not ${article(x)}."
        case ModuleMember(m, n) => s"Module `$m` has no member `$n`."
        case PatternArity(p, n, args, m) => s"`$p` takes $n $args in a pattern, but got $m."
        case Arity(f, n, args, m) => s"`$f` expects $n $args but got $m."
        case NullMember(m) => s"This value is `null`, which has no member `$m`."
        case NoMember(x, m) => s"This value is ${describeValue(x)}, which has no member `$m`."
        case NotCallable(x) => s"This value is ${describeValue(x)} and cannot be called."
        case NotConstructor(x) => s"This value is ${describeValue(x)}, not a class, so it cannot be used as a constructor pattern."
        case "An annotation's main symbol must be uniquely known when the annotation is elaborated." if mainText.startsWith("@") =>
          s"Unknown annotation `$mainText`."
        case MultipleDefs(x) => s"`$x` is defined more than once in this block."
        case Unsupported(what) =>
          // * A known limitation rather than a bug.
          kind = Diagnostic.Kind.Error
          related = Nil
          what match
            case "trait not yet supported" => "Traits are not supported yet."
            case NotYetSupported(x) => s"${x.capitalize} is not supported yet."
            case x => s"This is not supported yet: $x."
        case "Pure expression in statement position" => "This value is computed and then discarded."
        case "Unsupported handle binding shape" =>
          "Unsupported `handle` binding: write it as a statement, `handle h = Effect with …`, followed by the code that uses `h`."
        case "Expected string literal after 'import' keyword" =>
          "Expected a string literal after `import`, as in `import \"std/Option.mls\"`."
        case _ if d.kind is Diagnostic.Kind.Internal =>
          // * A failed internal assertion of the compiler.
          related = Nil
          "The compiler hit an internal error on this code."
        case m => m
      val finalMsg = normalizeMessage(msg)
      val locs = (finalMsg, S(range)) :: related.map: (m, r) =>
        (normalizeMessage(m), S(r.fold(range)(widen)))
      Polished(Diag(kind, d.source, finalMsg, locs, d.detail.orElse(S(raw))), raw, d.message)

    val all = diags.map(polishOne)
    val errors = all.filter(_.diag.isError)
    def isCascade(p: Polished): Bool =
      p.rawMsg.contains("found error instead") || p.rawMsg.startsWith("Expected end of input;")
        || p.rawMsg.contains("‹erroneous syntax›")
    val hasPrimary = errors.exists(p => !isCascade(p))
    val hasLexingError = errors.exists(_.diag.source is Diagnostic.Source.Lexing)
    val hasParsingError = errors.exists(_.diag.source is Diagnostic.Source.Parsing)
    // * An unbalanced bracket makes the parser misread the rest of the block.
    def isBracketError(p: Polished): Bool = p.rawMsg match
      case UnmatchedOpening(_) | MismatchedClosing(_) | UnexpectedClosing(_) => true
      case _ => false
    val hasBracketError = errors.exists(isBracketError)
    def isDropped(p: Polished): Bool = p.diag.isError && (
      hasPrimary && isCascade(p)
      || hasLexingError && (p.diag.source is Diagnostic.Source.Parsing)
      || hasBracketError && !isBracketError(p) && (p.diag.source is Diagnostic.Source.Parsing)
      || hasParsingError && p.rawMsg === "Unsupported let binding shape")
    val (dropped, kept0) = all.partition(isDropped)
    // * Drop duplicates, which the compiler can report for the same code.
    val kept = kept0.foldLeft(List.empty[Polished]): (acc, p) =>
      if acc.exists(q => q.diag.kind === p.diag.kind && q.diag.message === p.diag.message
        && q.diag.locations.headOption.map(_._2) === p.diag.locations.headOption.map(_._2)) then acc
      else p :: acc
    .reverse
    val droppedRaw = (dropped ::: kept0.filterNot(p => kept.exists(_ is p))).map(_.raw)
    val firstError = kept.indexWhere(_.diag.isError)
    kept.zipWithIndex.map: (p, i) =>
      if i === firstError && droppedRaw.nonEmpty then
        p.diag.copy(detail = S((p.diag.detail.toList ::: "Follow-on diagnostics:" :: droppedRaw).mkString("\n")))
      else p.diag

  private case class BlockState(
    source: SourceBlock,
    ctx: Ctx,
    configModify: Config => Config,
    scope: Scope,
    nodes: Ls[Node],
    imports: Ls[RequiredImport],
    topLevel: Set[ScopedSymbol],
    outputs: Map[Symbol, Str],
    anonCounts: Map[Str, Int],
  )

  /** Splits a document into blocks separated by blank lines; line numbers start at 1. */
  private[hkmc2] def splitBlocks(document: Str): Ls[SourceBlock] =
    val blocks = mutable.ListBuffer.empty[SourceBlock]
    var start = -1
    var startLine = 0
    var end = 0
    var offset = 0
    var line = 1
    def flush() =
      if start >= 0 then blocks += SourceBlock(document.substring(start, end), start, startLine)
      start = -1
    while offset <= document.length do
      val nl = document.indexOf('\n', offset) match
        case -1 => document.length
        case i => i
      val text = document.substring(offset, nl)
      if text.trim.isEmpty then flush()
      else
        if start < 0 then
          start = offset
          startLine = line
        end = if text.endsWith("\r") then nl - 1 else nl
      offset = nl + 1
      line += 1
    flush()
    blocks.toList

  /** What an elaborated top-level statement binds. */
  private def definedBy(stat: Statement): Ls[ScopedSymbol] = stat match
    case DefineVar(sym: ScopedSymbol, _) => sym :: Nil
    case LetDecl(sym: ScopedSymbol, _) => sym :: Nil
    case d: Definition => d.bsym :: Nil
    case _ => Nil

  private def inputNames(deps: IterableOnce[Symbol], outputs: Map[Symbol, Str]): Ls[Str] =
    val (recho, others) = deps.iterator.flatMap(outputs.get).toList.distinct.partition(_ === rechoName)
    echoName :: recho ::: others.sorted
  
  /** The names of the outputs of other nodes that statements refer to. */
  private def inputsOf
      (stats: Ls[Statement], defined: Ls[ScopedSymbol], topLevel: Set[ScopedSymbol], outputs: Map[Symbol, Str])
      : Ls[Str] =
    inputNames(stats.iterator.flatMap(refsOf(_, topLevel)).filterNot(defined.contains), outputs)
  
  /** The top-level symbols that a statement refers to. */
  private def refsOf(stat: Statement, topLevel: Set[ScopedSymbol]): Ls[ScopedSymbol] =
    val acc = mutable.LinkedHashSet.empty[ScopedSymbol]
    def note(sym: Symbol): Unit = sym match
      case s: ScopedSymbol if topLevel.contains(s) => acc += s
      case d: DefinitionSymbol[?] => acc ++= d.bms.filter(topLevel.contains)
      case _ =>
    def go(s: Statement): Unit =
      s match
        case Term.SimpleRef(sym) => note(sym)
        case Term.MemberRef(sym) => note(sym)
        case Term.Ref(sym) => note(sym)
        case Term.Resolved(_, sym) => note(sym)
        // * `subTerms` omits the parent clause of classes.
        case cd: ClassLikeDef => cd.ext.foreach(go)
        case _ =>
      s.subTerms.foreach(go)
    go(stat)
    acc.toList

  /** A 64-bit FNV-1a hash, which is stable across platforms and runs. */
  private def hash(str: Str): Str =
    var h = 0xcbf29ce484222325L
    str.foreach: c =>
      h = (h ^ c.toLong) * 0x100000001b3L
    java.lang.Long.toHexString(h)

end ReplSession
