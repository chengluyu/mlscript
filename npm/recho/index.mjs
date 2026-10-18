import { ReplSessionFacade } from "./dist/MLscript.mjs";
import stdSources from "./dist/std-sources.mjs";
import stdModules from "./dist/std-modules.mjs";

/** The directory in which the session sees the standard library, and in which the paths of the
  * standard library modules that nodes import lie. */
const STD_ROOT = "/std";

/** Creates a session, which compiles successive versions of a notebook document. */
export function createReplSession() {
  const facade = new ReplSessionFacade(STD_ROOT, stdSources);
  return {
    update(document) {
      if (typeof document !== "string") throw new TypeError("update expects the document as a string");
      return facade.update(document);
    },
  };
}

/** Whether `path` designates a standard library module shipped with this package. */
export function isStdModule(path) {
  return path.startsWith(STD_ROOT + "/") && Object.hasOwn(stdModules, path.slice(STD_ROOT.length + 1));
}

function defaultResolve(path) {
  return import(/* @vite-ignore */ path);
}

/** Loads the module namespace designated by `path`. */
export function loadModule(path, resolve = defaultResolve) {
  if (isStdModule(path)) return stdModules[path.slice(STD_ROOT.length + 1)]();
  if (path.startsWith(STD_ROOT + "/"))
    return Promise.reject(new Error(`The standard library module ${path} is not included in this package`));
  return resolve(path);
}

async function loadImport(source, resolve) {
  switch (source.kind) {
    case "globalSymbol":
      return globalThis.Symbol.for(source.key);
    case "module": {
      const ns = await loadModule(source.path, resolve);
      return source.member === null ? (ns.default ?? ns) : ns[source.member];
    }
    default:
      throw new Error(`Unknown import source: ${JSON.stringify(source)}`);
  }
}

/** Loads imports (`requiredImports` of a result, or `imports` of a node) and returns their values by name. */
export async function loadImports(imports, options = {}) {
  const resolve = options.resolve ?? defaultResolve;
  const values = await Promise.all(imports.map((imp) => loadImport(imp.source, resolve)));
  return Object.fromEntries(imports.map((imp, i) => [imp.name, values[i]]));
}
