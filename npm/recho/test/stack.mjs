// Checks that large but realistic definitions compile on Node's default stack, which is about as small
// as a browser's: long `if … else if` chains, long list literals, long operator chains and long function
// bodies. Each compilation runs in a fresh process, so the result does not depend on how warmed up the
// JIT is. Usage:
//   node test/stack.mjs [package specifier]            checks the sizes below
//   node test/stack.mjs --search [package specifier]   reports the largest size of each form that compiles

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import { fileURLToPath } from "node:url";

/** The forms of input, by name, as functions of their size. */
export const forms = {
  ifElse: (n) => "fun f(x) =\n  " + Array.from({ length: n }, (_, i) => `if x == ${i} then ${i} else `).join("") + "0",
  listLiteral: (n) => "let x = [" + Array(n).fill("1").join(", ") + "]",
  sum: (n) => "let x = " + Array(n).fill("1").join(" + "),
  statements: (n) => "fun f() =\n" + Array.from({ length: n }, (_, i) => `  let v${i} = ${i}`).join("\n") + "\n  0",
};

/** The sizes that must compile: a little below the largest ones that compiled when this check was written
  * (93, 420, 408 and 520 on Node 26), so that this guards against regressions. */
const sizes = { ifElse: 80, listLiteral: 360, sum: 350, statements: 440 };

const args = process.argv.slice(2);

if (args[0] === "--child") {
  // * Compiles one document and reports whether it compiled without an internal error.
  const [, spec, form, size] = args;
  const { createReplSession } = await import(spec);
  const result = createReplSession().update(forms[form](+size) + "\n");
  const failure = result.nodes.find((n) => /Internal compiler error|internal error|Maximum call stack|too large or too deeply nested/.test(n.body));
  process.stdout.write(failure ? "fail " + failure.body.slice(0, 200) : "ok");
} else {
  const search = args[0] === "--search";
  const spec = (search ? args[1] : args[0])
    ?? JSON.parse(fs.readFileSync(new URL("../package.json", import.meta.url), "utf8")).name;
  const self = fileURLToPath(import.meta.url);
  const compiles = (form, size) =>
    execFileSync(process.execPath, [self, "--child", spec, form, String(size)], { encoding: "utf8" }) === "ok";
  if (search) {
    for (const form of Object.keys(forms)) {
      let lo = 0, hi = 1;
      while (compiles(form, hi) && hi < 1 << 16) { lo = hi; hi *= 2; }
      while (hi - lo > Math.max(1, lo >> 6)) { const m = (lo + hi) >> 1; if (compiles(form, m)) lo = m; else hi = m; }
      console.log(`${form}: compiles at ${lo}, fails at ${hi}`);
    }
  } else {
    for (const [form, size] of Object.entries(sizes)) {
      assert.ok(compiles(form, size), `${form} of size ${size} does not compile on the default stack`);
      console.log(`ok ${form} ${size}`);
    }
  }
}
