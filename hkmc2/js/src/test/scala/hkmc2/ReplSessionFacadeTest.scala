package hkmc2

import org.scalatest.funsuite.AnyFunSuite
import scala.scalajs.js

import io.node
import hkmc2.utils.*, shorthands.*


/** Tests the JavaScript facade of `ReplSession`: that it runs on the minimal set of standard library
  * sources that the npm package ships, and that its results are plain JavaScript objects of the shape
  * declared in `npm/recho/index.d.ts`. The compilation itself is covered by `ReplSessionTest`. */
class ReplSessionFacadeTest extends AnyFunSuite:

  /** The standard library sources the npm package ships (see `npm/recho/scripts/build.mjs`). */
  private def stdFiles: js.Dictionary[Str] =
    val root = node.process.cwd()
    val compileDir = node.path.join(root, "hkmc2", "shared", "src", "test", "mlscript-compile")
    def read(path: Str) = node.fs.readFileSync(path, "utf-8")
    js.Dictionary(
      "Prelude.mls" -> read(node.path.join(root, "hkmc2", "shared", "src", "test", "mlscript", "decls", "Prelude.mls")),
      "Runtime.mls" -> read(node.path.join(compileDir, "Runtime.mls")),
      "Predef.mls" -> read(node.path.join(compileDir, "Predef.mls")),
    )

  private def newSession() = new ReplSessionFacade("/std", stdFiles)

  private def strs(x: js.Dynamic): Ls[Str] = x.asInstanceOf[js.Array[Str]].toList
  private def arr(x: js.Dynamic): Ls[js.Dynamic] = x.asInstanceOf[js.Array[js.Dynamic]].toList

  private val doc = Ls(
    "class Point(val x: Int, val y: Int)",
    "let p = Point(1, 2)",
    "let s = p.x + undefinedThing",
    "echo(p.x)",
  ).mkString("", "\n\n", "\n")

  test("results are plain JavaScript objects"):
    val res = newSession().update(doc).asInstanceOf[js.Dynamic]
    assert(arr(res.diagnostics).isEmpty)
    assert(res.firstRecompiledBlock.asInstanceOf[Int] === 0)
    val imports = arr(res.requiredImports)
    assert(imports.map(_.name.asInstanceOf[Str]) === Ls("runtime", "definitionMetadata", "prettyPrint", "Predef"))
    def source(i: js.Dynamic) = js.JSON.stringify(i.source)
    assert(imports.map(source) === Ls(
      """{"kind":"module","path":"/std/Runtime.mjs","member":null}""",
      """{"kind":"globalSymbol","key":"mlscript.definitionMetadata"}""",
      """{"kind":"globalSymbol","key":"mlscript.prettyPrint"}""",
      """{"kind":"module","path":"/std/Predef.mjs","member":null}""",
    ))
    val nodes = arr(res.nodes)
    assert(nodes.map(_.key.asInstanceOf[Str]).take(3) === Ls("Point", "p", "s"))
    nodes.foreach: n =>
      assert(js.Array.isArray(n.outputs) && js.Array.isArray(n.hiddenOutputs))
      assert(strs(n.params) === strs(n.inputs) ::: arr(n.imports).map(_.name.asInstanceOf[Str]))
      assert(strs(n.params).headOption === S("echo"))
      assert(doc.substring(n.start.asInstanceOf[Int], n.end.asInstanceOf[Int]).nonEmpty)
    val p = nodes(1)
    assert(strs(p.inputs) === Ls("echo", "Point"))
    assert(strs(p.outputs) === Ls("p"))
    assert(p.body.asInstanceOf[Str].endsWith("return { p };"))
    // * A failed node throws, and its diagnostics are located in the document.
    val s = nodes(2)
    assert(s.body.asInstanceOf[Str].startsWith("throw "))
    val diag = arr(s.diagnostics).head
    assert(diag.kind.asInstanceOf[Str] === "error")
    val range = arr(diag.locations).head.range
    assert(doc.substring(range.start.asInstanceOf[Int], range.end.asInstanceOf[Int]) === "undefinedThing")

  test("updates are incremental"):
    val session = newSession()
    session.update(doc)
    val res = session.update(doc.replace("Point(1, 2)", "Point(3, 4)")).asInstanceOf[js.Dynamic]
    assert(res.firstRecompiledBlock.asInstanceOf[Int] === 1)
    assert(arr(res.nodes).size === 4)
