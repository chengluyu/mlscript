# MLscript compiler for notebooks

This package contains the MLscript compiler (compiled with Scala.js) as a notebook session,
together with the parts of the standard library that notebooks need.
A session compiles a notebook document into a graph of reactive nodes, one per top-level
definition group, which a host (for example, an Observable-style runtime) runs separately
and re-runs when their inputs change.

It works in Node.js (18 or later) and in browsers through a bundler such as Vite.
It uses no Node.js built-in modules, except in `Term.codegen` of the standard library,
for which the `browser` field of `package.json` substitutes a stub.

## Compiling a notebook

```js
import { createReplSession } from "@mlscript/recho";

const session = createReplSession();
const { nodes, requiredImports, diagnostics } = session.update(documentText);
```

The document is divided into blocks separated by blank lines. Each block sees the
definitions of the blocks above it. Call `update` with each new version of the document:
the session reuses the blocks before the first changed one and compiles the rest again.

Each node has:

- `key`: identifies the node across updates (unchanged nodes keep their key);
- `start`, `end`: the offsets of its definition group in the document;
- `outputs`: the names it defines, and `hiddenOutputs`: internal names it defines, which later
  nodes may also take as inputs;
- `inputs`: the names it uses, `"echo"` first, then `"recho"` if the node refers to it, then outputs
  of earlier nodes;
- `imports`: modules the node itself needs, and `params`: `inputs` followed by the names of `imports`;
- `body`: the body of an async function that takes `params` and returns an object of the node's
  outputs and hidden outputs (if the node failed to compile, it throws an error);
- `diagnostics`: errors and warnings, with offsets in the document.

Diagnostics are worded for end users, and every location of a node's diagnostic has a range in
the document. When the compiler cannot compile a block at all (a crash, or a block too large or too
deeply nested for it), the block becomes one failed node with an error diagnostic located at the
block. A diagnostic of kind `"internal"` reports a compiler bug: a host can show its message (such as
"The compiler hit an internal error on this definition.") with a way to see its `detail`. Every
diagnostic has a `detail` with the compiler's raw text (or the crash and its stack trace), for bug
reports. The `diagnostics` of the result itself are document-wide (they have no range); they are
only reported when the session cannot load its standard library, which no document can cause.

`requiredImports` lists the runtime support that every node body refers to (the MLscript runtime,
two `Symbol.for` keys, and `Predef`) and the modules the notebook imports.
See `index.d.ts` for the exact types.

## Running the nodes

`loadImports` loads a list of imports and returns their values by name. Paths under `/std/` or `std/`
(such as `std/Option.mls`, as a notebook imports it) are the standard library modules of this package; other paths are loaded with `import(path)`, or with the
`resolve` option. A host binds the required imports, `echo` (an input of every node), `recho` (an
input of the nodes that refer to it, such as `val t = recho.interval(100)`; its members are not
checked at compile time), and the node's inputs and imports:

```js
import { loadImports } from "@mlscript/recho";

const AsyncFunction = (async () => {}).constructor;
const required = await loadImports(requiredImports);
const requiredNames = requiredImports.map((i) => i.name);

const env = {
  echo: (...values) => console.log(...values.map((v) => required.runtime.render(v))),
  recho, // * the host's Recho standard library object
};
for (const node of nodes) {
  const nodeImports = await loadImports(node.imports);
  const fn = new AsyncFunction(...requiredNames, ...node.params, node.body);
  const outputs = await fn(
    ...requiredNames.map((n) => required[n]),
    ...node.inputs.map((n) => env[n]),
    ...node.imports.map((i) => nodeImports[i.name]),
  );
  Object.assign(env, outputs);
}
```

In a reactive runtime, define one variable per node, named by `node.key`, whose dependencies are
`node.inputs` (with `echo` and `recho` provided by the host) and whose value is the object the body returns;
consumers pick their inputs from the outputs of the nodes that define them.

Limitation: assigning (`set`) a top-level `let` variable of another node only updates the assigning
node's copy.

## Building the package

From the repository root, run `sbt hkmc2JS/fullLinkJS ctest`, then `npm pack` in `npm/recho`
(its `prepack` script assembles `dist/`). `npm test` runs a smoke test with latency measurements, then `test/failures/check.mjs`, which
compiles the documents of `test/failures/corpus.mjs` (one process each) and checks their diagnostics.
