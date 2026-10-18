/** Where the host finds the value of an import. */
export type ImportSource =
  /** The default export of the module at `path` (or the module namespace itself, if it has no default
    * export) when `member` is `null`, and its export named `member` otherwise. Paths under `/std/`
    * or `std/` (such as `std/Option.mls`, as a notebook imports it; `.mls` stands for `.mjs`)
    * designate the standard library modules shipped with this package (see `loadModule`). */
  | { kind: "module"; path: string; member: string | null }
  /** The value of `Symbol.for(key)`. */
  | { kind: "globalSymbol"; key: string };

/** A value that the host binds to `name` when running node bodies. */
export interface RequiredImport {
  name: string;
  source: ImportSource;
}

/** A range of offsets in the document; `end` is exclusive. */
export interface Range {
  start: number;
  end: number;
}

export interface Diagnostic {
  kind: "error" | "warning" | "internal";
  source: "lexing" | "parsing" | "typing" | "compilation" | "runtime";
  /** The main message. */
  message: string;
  /** All the messages, each located in the document when possible. */
  locations: { message: string; range: Range | null }[];
}

/** A node of the reactive graph: one top-level definition group of the notebook. */
export interface Node {
  /** Identifies the node across updates: an unchanged node keeps its key. Named nodes are keyed by
    * their outputs; anonymous ones by a hash of their text, prefixed with `#`. */
  key: string;
  /** The offsets of the node's definition group in the document (`end` exclusive). */
  start: number;
  end: number;
  /** The user-visible names the node defines. */
  outputs: string[];
  /** Internal names the node defines, which later nodes may also take as inputs. */
  hiddenOutputs: string[];
  /** The names the node uses: `"echo"` first (the host's `echo` function, an input of every node),
    * then `"recho"` only if the node refers to it (the host's Recho standard library object, which
    * is not type-checked: its members are accessed dynamically), then outputs (or hidden outputs) of
    * earlier nodes in alphabetical order. A notebook definition named `recho` shadows the host's
    * object in later blocks, and is then an ordinary output under another JavaScript name. */
  inputs: string[];
  /** Modules the node itself needs, besides the session-wide `requiredImports`. */
  imports: RequiredImport[];
  /** The parameters of `body`: `inputs`, then the names of `imports`. */
  params: string[];
  /** The body of an async function with parameters `params` (and the names of `requiredImports` in
    * scope), which returns an object of the node's outputs and hidden outputs. If the node failed to
    * compile, the body throws an error. */
  body: string;
  diagnostics: Diagnostic[];
}

export interface UpdateResult {
  /** The nodes of the document, in an order compatible with their dependencies. */
  nodes: Node[];
  /** The names that the host must bind around every node body. */
  requiredImports: RequiredImport[];
  /** Diagnostics of the session setup, which are not specific to a node. */
  diagnostics: Diagnostic[];
  /** The index of the first block (blank-line-separated chunk) that this update compiled anew. */
  firstRecompiledBlock: number;
}

export interface ReplSession {
  /** Compiles the new version of the document, reusing the blocks before the first changed one. */
  update(document: string): UpdateResult;
}

/** Creates a session, which compiles successive versions of a notebook document. */
export function createReplSession(): ReplSession;

export interface LoadOptions {
  /** Loads a module that is not part of the standard library (by default, with `import(path)`). */
  resolve?: (path: string) => Promise<Record<string, unknown>>;
}

/** Loads imports (`requiredImports` of a result, or `imports` of a node) and returns their values by name. */
export function loadImports(imports: readonly RequiredImport[], options?: LoadOptions): Promise<Record<string, unknown>>;

/** Loads the module namespace designated by an import path. */
export function loadModule(path: string, resolve?: (path: string) => Promise<Record<string, unknown>>): Promise<Record<string, unknown>>;

/** Whether `path` designates a standard library module shipped with this package. */
export function isStdModule(path: string): boolean;
