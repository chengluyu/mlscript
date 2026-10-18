package hkmc2

import org.scalatest.funsuite.AnyFunSuite

import hkmc2.utils.*, shorthands.*
import hkmc2.semantics.*
import hkmc2.semantics.Elaborator.State
import hkmc2.codegen.*
import hkmc2.syntax.Tree


/** SPIKE (not for merging): elaborate a whole file, then lower each top-level statement
  * separately, emit one JS function per statement whose parameters are the statement's free
  * top-level variables, and run them in order with node. */
class PerDefLoweringSpike extends AnyFunSuite:

  val source = """#lang(0.3.x)
    |
    |class Point(val x: Int, val y: Int) with
    |  fun norm1 = x + y
    |
    |let p = Point(1, 2)
    |
    |let s = p.x + p.norm1
    |
    |fun isOrigin(q) = if q is Point(0, 0) then true else false
    |
    |data class Pair(a, b)
    |
    |let pr = Pair(3, 4)
    |
    |let g = if pr is Pair(a, b) then a + b else 0
    |
    |class Foo(x: Int) with
    |  val y = x
    |  fun getX = x
    |
    |let foo = Foo(5)
    |
    |let fy = foo.y + foo.getX
    |
    |class C(val v)
    |
    |module C with
    |  fun make(n) = new C(n)
    |
    |let c = C.make(7)
    |
    |module M with
    |  fun twice(n) = n * 2
    |
    |let t = M.twice(s)
    |
    |fun even(n) = if n == 0 then true else odd(n - 1)
    |
    |fun odd(n) = if n == 0 then false else even(n - 1)
    |
    |let e = even(10)
    |
    |console.log([s, isOrigin(p), g, fy, c.v, t, e])
    |""".stripMargin

  test("lower each top-level statement separately"):
    val wd = os.pwd
    val tmp = os.temp.dir()
    val file = tmp / "Spike.mls"
    os.write(file, source)
    val paths = TestFolders.compilerPaths(wd)
    given cctx: CompilerCtx = TestFolders.compilerCtx(wd)
    given Raise = d => println(s"[diag] ${d.kind} ${d.theMsg}")
    given TL = new TraceLogger:
      override def doTrace = false
    import io.PlatformPath.given
    given SymbolPrinter = new SymbolPrinter(utils.Scope.empty(utils.Scope.Cfg.default)(using new State))
    val preludeCtx = cctx.getPrelude(paths.preludeFile).ctx
    val art = cctx.getElaboratedBlock(io.Path(file.toString), preludeCtx)

    given State = art.state
    given Config = art.config
    given Elaborator.Ctx = art.ctx

    // * Each node defines what the elaborated statement binds: `let` (LetDecl + DefineVar) or a definition.
    def definedBy(stat: Statement): Ls[ScopedSymbol] = stat match
      case DefineVar(sym: ScopedSymbol, _) => sym :: Nil
      case d: Definition => d.bsym :: Nil
      case _ => Nil
    val stats = art.term.stats.filter:
      case _: Import | _: SetConfig | _: LetDecl => false
      case _ => true
    val preserve: Set[ScopedSymbol] = stats.flatMap(definedBy).toSet
    val baseScp = utils.Scope.empty(utils.Scope.Cfg.default)
    baseScp.addToBindings(State.importSymbol, "import", shadow = false)
    val dmNme = baseScp.allocateName(State.definitionMetadataSymbol)
    val ppNme = baseScp.allocateName(State.prettyPrintSymbol)
    // * Pre-allocate every top-level name, as node bodies refer to symbols of other nodes.
    preserve.foreach(s => baseScp.allocateName(s))
    val runtimeImport = Import(State.runtimeSymbol, paths.runtimeFile.toString, paths.runtimeFile)(N)
    
    // * Dependencies are read off the elaborated statement, not the optimized IR,
    // * as the optimizer may inline a dependency away (eg `M.twice(s)` becoming `s * 2`).
    def topLevel(sym: Symbol): Opt[ScopedSymbol] = sym match
      case s: ScopedSymbol if preserve.contains(s) => S(s)
      case d: DefinitionSymbol[?] => d.bms.filter(preserve.contains)
      case _ => N
    def refsOf(stat: Statement): Set[ScopedSymbol] =
      val acc = collection.mutable.Set.empty[ScopedSymbol]
      def go(s: Statement): Unit =
        s match
          case Term.SimpleRef(sym) => acc ++= topLevel(sym)
          case Term.MemberRef(sym) => acc ++= topLevel(sym)
          case Term.Ref(sym) => acc ++= topLevel(sym)
          case Term.Resolved(_, sym) => acc ++= topLevel(sym)
          // * `subTerms` omits the extends clause of classes.
          case cd: ClassLikeDef => cd.ext.foreach(go)
          case _ =>
        s.subTerms.foreach(go)
      go(stat)
      acc.toSet
    
    // * Statements that define the same symbol (eg a class and its companion module)
    // * or that depend on each other (eg mutually recursive functions) are lowered together.
    val definers: Map[ScopedSymbol, Ls[Statement]] =
      stats.flatMap(st => definedBy(st).map(_ -> st)).groupMap(_._1)(_._2)
    def succs(st: Statement): Ls[Statement] =
      (definedBy(st).flatMap(definers) ++ refsOf(st).toList.flatMap(definers.getOrElse(_, Nil)))
        .filterNot(_ is st)
    val groups = utils.SccAnalysis.sccsFrom(succs, stats)
      .map(g => stats.filter(st => g.exists(_ is st))) // * keep source order inside a group
      .sortBy(g => stats.indexWhere(_ is g.head))
    
    // * Symbols each earlier node exports, including internal ones like TailRecOpt's `even_odd`
    // * that cross-node inlining may expose to later nodes.
    val exported = collection.mutable.LinkedHashSet.empty[Symbol]
    val nodes = groups.map: group =>
        val defined = group.flatMap(definedBy).distinct
        val blk = new Term.Blk(runtimeImport :: group, Term.Lit(Tree.UnitLit(false)))
        given Erasure = Erasure(blk)
        val low = new Lowering()
        val lowered = low.program(blk, preserve)
        var internal: Ls[ScopedSymbol] = Nil
        val pipeline = new CompilationPipeline:
          override def extraSymbolsToPreserveFrom(prog: Program): Set[ScopedSymbol] =
            internal = prog.main match
              case Scoped(syms, _) => syms.iterator.collect { case b: BlockMemberSymbol => b }.toList
              case _ => Nil
            internal.toSet
        val prog = pipeline.run(lowered, _.showAsTree, preserve, summon[TL])
        val jsb = new js.JSBuilder
        val (pre, body) = baseScp.givenIn(jsb.worksheet(prog))
        val irFreeSyms = prog.main.freeVars.iterator.filter(exported.contains).toList
        val deps = (group.flatMap(refsOf) ++ irFreeSyms).distinct.filterNot(defined.contains)
        def nme(s: Symbol) = baseScp.lookup(s).getOrElse(s"<?${s.nme}>")
        val ins = deps.map(nme)
        val outSyms = (defined ++ internal.filterNot(defined.contains)).distinct
        exported ++= outSyms
        val outs = outSyms.map(nme)
        val irFree = prog.main.freeVars.iterator.collect:
          case s: ScopedSymbol if preserve.contains(s) && !defined.contains(s) => nme(s)
        .toList.distinct
        println(s"node ${outs.mkString(",")}: deps=${ins.mkString(",")}  irFree=${irFree.mkString(",")}")
        val code = s"${if defined.isEmpty then "" else defined.map(nme).mkString("let ", ", ", ";")}\n${pre.stripBreaks.mkString(200)}\n${body.stripBreaks.mkString(200)}"
        s"""  { ins: ${ins.map("\"" + _ + "\"").mkString("[", ",", "]")}, outs: ${outs.map("\"" + _ + "\"").mkString("[", ",", "]")},
           |    fn: async (${ins.mkString(", ")}) => {\n$code\n      return { ${outs.mkString(", ")} } } }""".stripMargin
    
    val runner =
      s"""const $dmNme = Symbol.for("mlscript.definitionMetadata"), $ppNme = Symbol.for("mlscript.prettyPrint");
         |const nodes = [
         |${nodes.mkString(",\n")}
         |];
         |const env = {};
         |for (const [i, n] of nodes.entries()) {
         |  try { Object.assign(env, await n.fn(...n.ins.map(k => env[k]))); }
         |  catch (e) { console.log(`node $${i} failed:`, e.message); }
         |}
         |""".stripMargin
    val out = os.Path("/private/tmp/claude-501/-Users-chengluyu-Developer-mlscript/1d4858b0-8d0b-432d-b18e-5a07ac671952/scratchpad/spike.mjs")
    os.write.over(out, runner)
    println(s"wrote $out")
