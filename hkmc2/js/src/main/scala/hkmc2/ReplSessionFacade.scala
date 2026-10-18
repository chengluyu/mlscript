package hkmc2

import scala.scalajs.js, js.JSConverters.*
import scala.scalajs.js.annotation.*

import hkmc2.utils.*, shorthands.*
import ReplSession.*


/** A JavaScript-constructible `ReplSession`, whose results are plain JavaScript objects.
  *
  * The standard library sources needed for elaboration (the Prelude declarations, `Runtime.mls`,
  * `Predef.mls`, the modules that notebooks may import statically, such as `Option.mls`, and the
  * sources they import) are given by file name in `stdFiles`, and served from
  * an in-memory file system under the directory `stdRoot`. The modules that nodes import at run time
  * are then designated by absolute paths in that directory (such as `/std/Runtime.mjs`), which the host
  * resolves to the compiled standard library modules.
  *
  * The compiled standard library modules that the host provides are named in `stdModules` (such as
  * `Option.mjs`), so that a notebook can import those whose sources are not in `stdFiles`.
  *
  * See `npm/recho/index.d.ts` for the shape of the results. */
@JSExportTopLevel("ReplSessionFacade")
final class ReplSessionFacade(stdRoot: Str, stdFiles: js.Dictionary[Str], stdModules: js.UndefOr[js.Array[Str]]):
  def this(stdRoot: Str, stdFiles: js.Dictionary[Str]) = this(stdRoot, stdFiles, js.undefined)
  import ReplSessionFacade.*

  private val root = io.Path(stdRoot)

  private val session =
    val fs = new io.InMemoryFileSystem(stdFiles.iterator.map((name, src) => (root / io.RelPath(name)).toString -> src).toMap)
    val paths = new Paths(
      (root / io.RelPath("Prelude.mls")).toString,
      (root / io.RelPath("Runtime.mjs")).toString,
      (root / io.RelPath("Runtime.mls")).toString,
      (root / io.RelPath("Term.mjs")).toString)
    given CompilerCtx = CompilerCtx.fresh(fs, paths, Config.default(io.Path("/")))
    val hostStdModules = stdModules.fold(Set.empty[Str])(_.iterator.map(_.stripSuffix(".mjs") + ".mls").toSet)
    ReplSession(paths, io.Path(notebookFile), S(root / io.RelPath("Predef.mls")), hostStdModules)

  @JSExport
  def update(document: Str): js.Object = toJS(session.update(document))

object ReplSessionFacade:

  /** The path of the notebook, against which its relative imports are resolved. */
  val notebookFile = "/notebook/Notebook.mls"

  private def lit(fields: (Str, js.Any)*): js.Object = js.Dynamic.literal(fields*)

  private def toJS(res: Result): js.Object = lit(
    "nodes" -> res.nodes.map(toJS).toJSArray,
    "requiredImports" -> res.requiredImports.map(toJS).toJSArray,
    "diagnostics" -> res.diagnostics.map(toJS).toJSArray,
    "firstRecompiledBlock" -> res.firstRecompiledBlock,
  )

  private def toJS(n: Node): js.Object = lit(
    "key" -> n.key,
    "start" -> n.range.start,
    "end" -> n.range.end,
    "outputs" -> n.outputs.toJSArray,
    "hiddenOutputs" -> n.hiddenOutputs.toJSArray,
    "inputs" -> n.inputs.toJSArray,
    "imports" -> n.imports.map(toJS).toJSArray,
    "params" -> n.params.toJSArray,
    "body" -> n.body,
    "diagnostics" -> n.diagnostics.map(toJS).toJSArray,
  )

  private def toJS(imp: RequiredImport): js.Object = lit(
    "name" -> imp.name,
    "source" -> (imp.source match
      case ImportSource.Module(path, member) =>
        lit("kind" -> "module", "path" -> path, "member" -> member.orNull)
      case ImportSource.GlobalSymbol(key) =>
        lit("kind" -> "globalSymbol", "key" -> key)),
  )

  private def toJS(d: Diag): js.Object =
    val fields = Ls[(Str, js.Any)](
      "kind" -> d.kind.toString.toLowerCase,
      "source" -> d.source.toString.toLowerCase,
      "message" -> d.message,
      "locations" -> d.locations.map: (msg, range) =>
        lit("message" -> msg, "range" -> range.fold(null)(r => lit("start" -> r.start, "end" -> r.end)))
      .toJSArray,
    ) ::: d.detail.map(det => "detail" -> (det: js.Any)).toList
    lit(fields*)
