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
  * TODO: Assignments to a `let` variable of another node are not supported: the assigning node
  *   receives the variable as a parameter, so the assignment is not seen by other nodes.
  */
class ReplSession(paths: MLsCompiler.Paths, file: io.Path, predefFile: Opt[io.Path])(using cctx: CompilerCtx):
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
    * `predefFile`), if it exists. The import is then static, so that its definitions can be used in patterns. */
  private def resolveStdImports(trees: Ls[Tree]): Ls[Tree] =
    import Tree.*, syntax.Keyword
    def resolve(arg: Tree): Tree = arg match
      case lit @ StrLit(path) if path.startsWith("std/") && path.endsWith(".mls") =>
        predefFile.map(_.up / io.RelPath(path.stripPrefix("std/"))).filter(cctx.fs.exists) match
        case S(file) => StrLit(file.toString).withLocOf(lit)
        case N => arg
      case app @ InfixApp(path, as @ Keywrd(Keyword.`as`), alias) =>
        val resolved = resolve(path)
        if resolved is path then arg else InfixApp(resolved, as, alias).withLocOf(app)
      case _ => arg
    trees.map:
      case imp @ PrefixApp(kw @ Keywrd(Keyword.`import`), arg) =>
        val resolved = resolve(arg)
        if resolved is arg then imp else PrefixApp(kw, resolved).withLocOf(imp)
      case tree => tree

  private def elaborate(blk: Tree.Block, ctx: Ctx, prelude: Ctx)(using Config, Raise): (Term.Blk, Ctx) =
    val elaborationConfig = Config.elaborationConfig(blk)
    elaborationConfig.givenIn:
      Elaborator(tl, file.up, prelude).topLevel(blk)(using ctx)

  private var blocks: Vector[BlockState] = Vector.empty

  def update(document: Str): Result =
    val sources = splitBlocks(document)
    val reused = blocks.iterator.zip(sources).takeWhile((b, s) => b.source === s).size
    blocks = blocks.take(reused)
    sources.drop(reused).foreach: src =>
      blocks :+= compileBlock(blocks.size, src, blocks.lastOption.getOrElse(initialState))
    val last = blocks.lastOption.getOrElse(initialState)
    Result(
      blocks.iterator.flatMap(_.nodes).toList,
      last.imports,
      setupDiagnostics.iterator.map(toDiag(_, N)).toList,
      reused,
    )

  private def toDiag(d: Diagnostic, src: Opt[(SourceBlock, Origin)]): Diag =
    def range(loc: Loc): Opt[Range] = src.collect:
      case (blk, origin) if loc.origin is origin =>
        Range(blk.startOffset + loc.spanStart, blk.startOffset + loc.spanEnd)
    Diag(d.kind, d.source, d.theMsg, d.allMsgs.map((msg, loc) => (msg.show, loc.flatMap(range))))

  private def isError(d: Diagnostic): Bool = d.kind isnt Diagnostic.Kind.Warning

  private def compileBlock(index: Int, src: SourceBlock, prev: BlockState): BlockState =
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
        val base = s"#${hash(textOf(range))}"
        val count = anonCounts.getOrElse(base, 0)
        anonCounts += base -> (count + 1)
        if count === 0 then base else s"$base~$count"

    def failedNode(outputs: Ls[Str], inputs: Ls[Str], range: Range, diagnostics: Ls[Diagnostic], msg: Str): Node =
      Node(keyFor(outputs, range), range, outputs, Nil, inputs, Nil,
        s"throw new globalThis.Error(${JSBuilder.makeStringLiteral(msg)});",
        diagnostics.map(toDiag(_, S(src, origin))))

    def errorMessage(diagnostics: Iterable[Diagnostic]): Str =
      diagnostics.filter(isError).map(_.theMsg).mkString("\n")

    def failedBlock(err: Throwable): BlockState =
      val msg = s"Internal compiler error: ${err.getMessage}"
      val node = failedNode(Nil, echoName :: Nil, blockRange, diags.toList, msg)
      prev.copy(source = src, scope = scope, nodes = node :: Nil, anonCounts = anonCounts)

    val elaborated =
      try
        given Config = config0
        val parser = new syntax.Parser(origin, new syntax.Lexer(origin, dbg = false).bracketedTokens,
            syntax.ParseRules(), summon[Raise], dbg = false):
          def doPrintDbg(msg: => Str): Unit = ()
        val trees = parser.parseAll(parser.block(allowNewlines = true))
        Right(elaborate(new Tree.Block(resolveStdImports(trees)), prev.ctx.nestLocal(s"block:${index + 1}"), prelude)(using config0))
      catch case err: Throwable if scala.util.control.NonFatal(err) => Left(err)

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
      catch case err: Throwable if scala.util.control.NonFatal(err) => ()
      val outputs = defined.map(nme)
      val node = failedNode(outputs, inputsOf(stats, defined, prev.topLevel, prev.outputs), blockRange,
        diags.toList, errorMessage(diags))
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
      def failed = failedNode(groupDefined.map(nme), inputsOf(group, groupDefined, topLevel, outputs), range,
        diags.toList, errorMessage(diags))
      try
        val (node, hidden) = compileNode(group, groupDefined, topLevel, outputs, scope, range)
        if diags.exists(isError) then failed
        else
          outputs ++= hidden
          node.copy(key = keyFor(node.outputs, range), diagnostics = diags.iterator.map(toDiag(_, S(src, origin))).toList)
      catch case err: Throwable if scala.util.control.NonFatal(err) =>
        diags += InternalError(msg"Internal compiler error: ${err.toString}" -> N :: Nil)
        failed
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
          n.copy(diagnostics = byNode.getOrElse(i, Nil).map(toDiag(_, S(src, origin))) ::: n.diagnostics)

    BlockState(src, newCtx, configModify, scope, nodesWithDiags, prev.imports ::: imports,
      topLevel, outputs, anonCounts)
  end compileBlock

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

  /** A diagnostic, with each of its messages located in the document when possible. */
  case class Diag(kind: Diagnostic.Kind, source: Diagnostic.Source, message: Str, locations: Ls[(Str, Opt[Range])])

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
