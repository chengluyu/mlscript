package hkmc2

import org.scalatest.funsuite.AnyFunSuite

import hkmc2.utils.*, shorthands.*
import ReplSession.*


class ReplSessionTest extends AnyFunSuite:

  import io.PlatformPath.given

  private val wd = os.pwd
  private val paths = TestFolders.compilerPaths(wd)
  private given CompilerCtx = TestFolders.compilerCtx(wd)

  private def newSession() =
    ReplSession(paths, TestFolders.diffTestDir(wd)/"Notebook.mls", S(TestFolders.compileTestDir(wd)/"Predef.mls"))

  /** Runs the nodes in Node.js, in order, and returns the lines it prints:
    * the arguments of each `echo` call and the rendered `results`. */
  private def run(res: Result, results: Ls[Str]): Ls[Str] =
    def lit(s: Str) = codegen.js.JSBuilder.makeStringLiteral(s)
    val imports = res.requiredImports.map: imp =>
      imp.source match
      case ImportSource.Module(path, N) => s"(await import(${lit(path)}).then(m => m.default ?? m))"
      case ImportSource.Module(path, S(member)) => s"(await import(${lit(path)}).then(m => m.$member))"
      case ImportSource.GlobalSymbol(key) => s"globalThis.Symbol.for(${lit(key)})"
    val nodes = res.nodes.map: n =>
      val nodeImports = n.imports.map:
        case RequiredImport(_, ImportSource.Module(path, member)) =>
          s"(await import(${lit(path)}).then(m => m.${member.getOrElse("default")}))"
        case RequiredImport(_, ImportSource.GlobalSymbol(key)) => s"globalThis.Symbol.for(${lit(key)})"
      s"""{ key: ${lit(n.key)}, inputs: [${n.inputs.map(lit).mkString(", ")}], imports: [${nodeImports.mkString(", ")}],
         |  fn: new AsyncFunction(${(res.requiredImports.map(_.name) ::: n.params).map(lit).mkString(", ")}, ${lit(n.body)}) }""".stripMargin
    val runtime = res.requiredImports.find(_.name === "runtime").get.name
    val script =
      s"""const AsyncFunction = (async () => {}).constructor;
         |const imports = [${imports.mkString(", ")}];
         |const [${res.requiredImports.map(_.name).mkString(", ")}] = imports;
         |const env = { echo: (...xs) => console.log("echo: " + xs.map(x => $runtime.render(x)).join(" ")) };
         |env.recho = { interval: n => n * 2, number: (n, opts) => n + (opts?.max ?? 0) };
         |const nodes = [
         |${nodes.mkString(",\n")}
         |];
         |for (const n of nodes) {
         |  try { Object.assign(env, await n.fn(...imports, ...n.inputs.map(k => env[k]), ...n.imports)); }
         |  catch (e) { console.log(`error in $${n.key}: $${e.message}`); }
         |}
         |${results.map(r => s"console.log(${lit(r + " = ")} + $runtime.render(env[${lit(r)}]));").mkString("\n")}
         |""".stripMargin
    val tmp = os.temp(script, suffix = ".mjs")
    val out = os.proc("node", tmp).call(check = false, mergeErrIntoOut = true)
    out.out.lines().toList

  /** The shape of a node, with anonymous keys (which are content hashes) elided. */
  private def show(n: Node) =
    s"${if n.key.startsWith("#") then "#" else n.key}: ${n.inputs.mkString(",")} -> ${n.outputs.mkString(",")}" +
      (if n.hiddenOutputs.isEmpty then "" else s" +${n.hiddenOutputs.mkString(",")}")
  
  private def blocks(bs: Str*) = bs.map(_.stripMargin).mkString("\n\n") + "\n"
  
  private val pointBlk = """class Point(val x: Int, val y: Int) with
    |  fun norm1 = x + y"""
  private val pairBlk = "data class Pair(a, b)"
  private val prBlk = "let pr = Pair(3, 4)"
  private def notebook(pr: Str = prBlk) = blocks(
    pointBlk,
    "let p = Point(1, 2)",
    "let s = p.x + p.norm1",
    pairBlk,
    pr,
    "let g = if pr is Pair(a, b) then a + b else 0",
    """class C(val v)
    |module C with
    |  fun make(n) = new C(n)""",
    "let c = C.make(7)",
    """fun even(n) = if n == 0 then true else odd(n - 1)
    |fun odd(n) = if n == 0 then false else even(n - 1)""",
    "let e = even(10)",
    "let x = 1",
    "let x = x + 10",
    "echo(s, g, c.v, e, x)",
  )
  
  test("node graph and evaluation"):
    val res = newSession().update(notebook())
    assert(res.diagnostics.isEmpty)
    assert(res.nodes.flatMap(_.diagnostics).isEmpty)
    assert(res.nodes.map(show) === Ls(
      "Point: echo -> Point",
      "p: echo,Point -> p",
      "s: echo,p -> s",
      "Pair: echo -> Pair",
      "pr: echo,Pair -> pr",
      "g: echo,Pair,pr -> g",
      "C: echo -> C",
      "c: echo,C -> c",
      // * `TailRecOpt` merges the two functions into `even_odd`, which `e` uses after inlining `even`.
      "even,odd: echo -> even,odd +even_odd",
      "e: echo,even,even_odd -> e",
      "x: echo -> x",
      "x1: echo,x -> x1",
      "#: echo,c,e,g,s,x1 -> ",
    ))
    assert(res.requiredImports.map(_.name) === Ls("runtime", "definitionMetadata", "prettyPrint", "Predef"))
    // * Each node is located at its definition group.
    val doc = notebook()
    val evenOdd = res.nodes.find(_.key === "even,odd").get
    assert(doc.substring(evenOdd.range.start, evenOdd.range.end).startsWith("fun even(n)"))
    assert(doc.substring(evenOdd.range.start, evenOdd.range.end).endsWith("even(n - 1)"))
    assert(run(res, Ls("s", "g", "x1")) === Ls(
      "echo: 4 7 7 true 11",
      "s = 4",
      "g = 7",
      "x1 = 11",
    ))
  
  test("echo is the bare input of every node"):
    val res = newSession().update(notebook())
    val echoNode = res.nodes.last
    assert(echoNode.body.contains("echo(s, g, c.v, e, x1)"), echoNode.body)
    assert(!echoNode.body.contains("globalThis.echo"))
    assert(res.nodes.forall(_.params.headOption === S("echo")))
  
  private def sameNode(a: Node, b: Node) = a.key === b.key && a.body === b.body && a.inputs === b.inputs
  
  test("editing a middle block recompiles from that block only"):
    val session = newSession()
    val before = session.update(notebook())
    val prIndex = before.nodes.indexWhere(_.key === "pr")
    // * An edit that keeps the line count, so the blocks below stay at the same positions.
    val after = session.update(notebook(pr = "let pr = Pair(5, 4)"))
    assert(after.firstRecompiledBlock === 4)
    assert(after.nodes.size === before.nodes.size)
    before.nodes.zip(after.nodes).zipWithIndex.foreach:
      case ((b, a), i) =>
        if i === prIndex then
          assert(a.key === b.key)
          assert(a.body =/= b.body)
        else assert(sameNode(a, b), s"\nbefore:\n${b.body}\nafter:\n${a.body}")
    assert(run(after, Ls("g")) === Ls("echo: 4 9 7 true 11", "g = 9"))
    // * An edit that moves the blocks below: they are elaborated again, into the same code.
    val moved = session.update(notebook(pr = "let pr =\n  Pair(5, 4)"))
    assert(moved.firstRecompiledBlock === 4)
    after.nodes.zip(moved.nodes).zipWithIndex.foreach:
      case ((b, a), i) =>
        if i === prIndex then assert(a.key === b.key && a.body === b.body)
        else assert(sameNode(a, b))
        if i > prIndex then assert(a.range.start === b.range.start + 2)
    // * Updating with an unchanged document recompiles nothing.
    assert(session.update(notebook(pr = "let pr =\n  Pair(5, 4)")).firstRecompiledBlock === 13)
  
  test("errors in a block do not prevent compiling the next ones"):
    val doc = blocks(
      "let a = 1",
      "let bad = a + undefinedThing",
      "let b = a + (",
      "let ok = a + 1",
      "echo(ok)",
    )
    val res = newSession().update(doc)
    assert(res.nodes.map(show) === Ls(
      "a: echo -> a",
      "bad: echo,a -> bad",
      "b: echo,a -> b",
      "ok: echo,a -> ok",
      "#: echo,ok -> ",
    ))
    val bad = res.nodes(1)
    assert(bad.body.startsWith("throw "), bad.body)
    assert(bad.diagnostics.nonEmpty)
    // * Diagnostics are located in the document.
    val badLoc = bad.diagnostics.head.locations.flatMap(_._2).head
    assert(doc.substring(badLoc.start, badLoc.end) === "undefinedThing")
    val parseError = res.nodes(2)
    assert(parseError.body.startsWith("throw "), parseError.body)
    assert(parseError.diagnostics.exists(_.kind === Diagnostic.Kind.Error))
    val out = run(res, Nil)
    assert(out.exists(_.startsWith("error in bad: ")), out)
    assert(out.contains("echo: 2"), out)
  
  test("recho is an input of the nodes that refer to it, and can be shadowed"):
    val res = newSession().update(blocks(
      "val t = recho.interval(100)",
      "val n = recho.number(5, min: 0, max: 10)",
      "echo(t, n)",
      "val recho = 1",
      "echo(recho, t)",
    ))
    assert(res.nodes.flatMap(_.diagnostics).isEmpty, res.nodes.flatMap(_.diagnostics))
    assert(res.nodes.map(show) === Ls(
      "t: echo,recho -> t",
      "n: echo,recho -> n",
      "#: echo,n,t -> ",
      "recho1: echo -> recho1",
      "#: echo,recho1,t -> ",
    ))
    assert(!res.nodes.exists(_.body.contains("globalThis.recho")))
    assert(run(res, Ls("t")) === Ls("echo: 200 15", "echo: 1 200", "t = 200"))

  test("definitions of a block with errors can be used by later blocks"):
    val res = newSession().update(blocks(
      "fun f(x) = if x is recho.Some(v) then v",
      "echo(f(1))",
    ))
    assert(res.nodes.head.diagnostics.nonEmpty)
    val use = res.nodes.last
    assert(use.diagnostics.isEmpty, use.diagnostics)
    assert(use.inputs.contains("f"), use.inputs)
  
  test("imports of the standard library are static"):
    val res = newSession().update(blocks(
      "import \"std/Option.mls\"",
      "fun f(x) = if x is Option.Some(v) then v else 0",
      "echo(f(Option.Some(1)), f(Option.None))",
    ))
    assert(res.nodes.flatMap(_.diagnostics).isEmpty, res.nodes.flatMap(_.diagnostics))
    assert(run(res, Nil) === Ls("echo: 1 0"))

  // * TODO: Assigning a top-level `let` of another node only updates the assigning node's copy.
  test("mutation of a top-level let across nodes"):
    val res = newSession().update(blocks(
      "let counter = 0",
      "set counter = counter + 1",
      "echo(counter)",
    ))
    pendingUntilFixed:
      assert(run(res, Nil) === Ls("echo: 1"))
