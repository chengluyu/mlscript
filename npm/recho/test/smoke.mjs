// Compiles sample notebooks with the package, evaluates their nodes as a host would, checks the
// results, and reports compilation latency.
// Usage: node test/smoke.mjs [package specifier]
// The specifier defaults to the name of this package, which resolves to the package itself.

import assert from "node:assert/strict";
import fs from "node:fs";
import { performance } from "node:perf_hooks";

const spec = process.argv[2]
  ?? JSON.parse(fs.readFileSync(new URL("../package.json", import.meta.url), "utf8")).name;

let t0 = performance.now();
const { createReplSession, loadImports, loadModule } = await import(spec);
const importMs = performance.now() - t0;

const AsyncFunction = (async () => {}).constructor;

/** Runs the nodes in order, as a host would, and returns what `echo` printed and the environment. */
async function run(result) {
  const required = await loadImports(result.requiredImports);
  const requiredNames = result.requiredImports.map((i) => i.name);
  const { render } = required.runtime;
  const echoed = [];
  const env = {
    echo: (...xs) => echoed.push(xs.map((x) => render(x)).join(" ")),
    recho: { interval: (n) => n, number: (n) => n + 1 },
  };
  const errors = [];
  for (const node of result.nodes) {
    const nodeImports = await loadImports(node.imports);
    const fn = new AsyncFunction(...requiredNames, ...node.params, node.body);
    try {
      Object.assign(env, await fn(
        ...requiredNames.map((n) => required[n]),
        ...node.inputs.map((n) => env[n]),
        ...node.imports.map((i) => nodeImports[i.name])));
    } catch (e) {
      errors.push(`${node.key}: ${e.message}`);
    }
  }
  return { echoed, env, errors, render };
}

const blocks = (...bs) => bs.join("\n\n") + "\n";

const sample = [
  "class Point(val x: Int, val y: Int) with\n  fun norm1 = x + y",
  "let p = Point(1, 2)",
  "let s = p.x + p.norm1",
  "data class Pair(a, b)",
  "let pr = Pair(3, 4)",
  "let g = if pr is Pair(a, b) then a + b else 0",
  "class C(val v)\nmodule C with\n  fun make(n) = new C(n)",
  "let c = C.make(7)",
  "fun even(n) = if n == 0 then true else odd(n - 1)\nfun odd(n) = if n == 0 then false else even(n - 1)",
  "let e = even(10)",
  "let x = 1",
  "let x = x + 10",
  "echo(s, g, c.v, e, x)",
];

// * Latency on a 20-block notebook, measured first so that the first update is cold.
{
  const extra = [
    "fun sq(n) = n * n",
    "let sqs = sq(3) + sq(4)",
    "data class Box(v)",
    "let bx = Box(sqs)",
    "fun fib(n) = if n < 2 then n else fib(n - 1) + fib(n - 2)",
    "let f10 = fib(10)",
    "echo(bx.v, f10, e)",
  ];
  const doc = (e) => blocks(...sample.slice(0, 9), `let e = even(${e})`, ...sample.slice(10), ...extra);
  assert.equal(sample.length + extra.length, 20);

  t0 = performance.now();
  const session = createReplSession();
  const cold = session.update(doc(10));
  const coldMs = performance.now() - t0;
  const { echoed } = await run(cold);
  assert.deepEqual(echoed, ["4 7 7 true 11", "25 55 true"]);

  const incremental = [];
  let last;
  for (let i = 1; i <= 10; i++) {
    t0 = performance.now();
    last = session.update(doc(10 + 2 * i));
    incremental.push(performance.now() - t0);
    assert.equal(last.firstRecompiledBlock, 9);
  }
  assert.deepEqual((await run(last)).echoed, ["4 7 7 true 11", "25 55 true"]);
  const sorted = [...incremental].sort((a, b) => a - b);
  const fmt = (ms) => `${ms.toFixed(0)} ms`;
  console.log(`latency: import ${fmt(importMs)}; cold first update (with std setup) ${fmt(coldMs)}; ` +
    `incremental update of block 10/20: first ${fmt(incremental[0])}, ` +
    `median ${fmt(sorted[sorted.length >> 1])}, min ${fmt(sorted[0])}`);
}

// * The sample notebook: classes, a companion module, mutual recursion, shadowing, and `echo`.
{
  const session = createReplSession();
  const result = session.update(blocks(...sample));
  assert.deepEqual(result.diagnostics, []);
  assert.deepEqual(result.nodes.flatMap((n) => n.diagnostics), []);
  assert.deepEqual(result.nodes.map((n) => n.key).slice(0, 12),
    ["Point", "p", "s", "Pair", "pr", "g", "C", "c", "even,odd", "e", "x", "x1"]);
  assert.ok(result.nodes.every((n) => n.params[0] === "echo"));
  const { echoed, env, errors, render } = await run(result);
  assert.deepEqual(errors, []);
  assert.deepEqual(echoed, ["4 7 7 true 11"]);
  assert.deepEqual(["s", "g", "x1"].map((k) => render(env[k])), ["4", "7", "11"]);

  // * An erroneous block yields a failing node, and does not prevent running the next ones.
  const withError = session.update(blocks(...sample.slice(0, 3), "let bad = s + nope", "echo(s)"));
  const bad = withError.nodes.find((n) => n.key === "bad");
  assert.ok(bad.diagnostics.some((d) => d.kind === "error"));
  const rerun = await run(withError);
  assert.equal(rerun.errors.length, 1);
  assert.deepEqual(rerun.echoed, ["4"]);
  console.log("sample notebook: ok");
}

// * The host's `recho` object is an input of the nodes that refer to it, until a definition shadows it.
{
  const result = createReplSession().update(blocks(
    "val t = recho.interval(100)", "val n = recho.number(5, min: 0, max: 10)", "echo(t, n)",
    "val recho = 1", "echo(recho, t)"));
  assert.deepEqual(result.nodes.flatMap((n) => n.diagnostics), []);
  assert.deepEqual(result.nodes.map((n) => n.inputs),
    [["echo", "recho"], ["echo", "recho"], ["echo", "n", "t"], ["echo"], ["echo", "recho1", "t"]]);
  const { echoed, errors } = await run(result);
  assert.deepEqual(errors, []);
  assert.deepEqual(echoed, ["100 6", "1 100"]);
  console.log("recho input: ok");
}

// * A notebook import of `std/X.mls` resolves to the bundled standard library module.
{
  assert.equal(await loadModule("std/Option.mls"), await loadModule("/std/Option.mjs"));
  assert.equal(await loadModule("std/Option.mjs"), await loadModule("/std/Option.mjs"));
  const result = createReplSession().update(blocks(
    'import "std/Option.mls"', "val o = Option.Some(1)", "echo(Option.getOrElse(o, 0))"));
  assert.deepEqual(result.nodes.flatMap((n) => n.diagnostics), []);
  const { echoed, errors } = await run(result);
  assert.deepEqual(errors, []);
  assert.deepEqual(echoed, ["1"]);
  console.log("std import: ok");
}

// * The classes of an imported standard library module can be used in patterns, as its import is static.
{
  const check = async (name, doc, expected) => {
    const result = createReplSession().update(doc);
    assert.deepEqual(result.diagnostics, [], name);
    assert.deepEqual(result.nodes.flatMap((n) => n.diagnostics), [], name);
    const { echoed, errors } = await run(result);
    assert.deepEqual(errors, [], name);
    assert.deepEqual(echoed, expected, name);
  };
  await check("open Option", blocks(
    'import "std/Option.mls"\nopen Option\nfun f(o) = if o is Some(x) then x else 0',
    "echo(f(Some(3)), f(None))"), ["3 0"]);
  await check("qualified", blocks(
    'import "std/Option.mls"\nfun f(o) = if o is\n  Option.Some(x) then x\n  Option.None then 0',
    "echo(f(Option.Some(3)), f(Option.None))"), ["3 0"]);
  await check("across blocks", blocks(
    'import "std/Option.mls"', "open Option",
    "fun f(o) = if o is\n  Some(x) then x\n  None then 0", "echo(f(Some(3)), f(None))"), ["3 0"]);
  await check("Stack", blocks(
    'import "std/Stack.mls"', "open Stack",
    "fun sum(s) = if s is\n  Cons(h, t) then h + sum(t)\n  Nil then 0",
    "echo(sum(1 :: 2 :: 3 :: Nil))"), ["6"]);
  console.log("std patterns: ok");
}
