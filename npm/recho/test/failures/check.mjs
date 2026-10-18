// Checks that every way a document of corpus.mjs fails comes out as a polished, located diagnostic.
// Each document is compiled in its own process by run.mjs (with Node's default stack size, so that
// stack overflows happen as they do for users). Usage: node test/failures/check.mjs [id...]
//
// For every case: `update` does not throw or hang, the session still works afterwards, every node that
// failed to compile has an error diagnostic, every diagnostic has a readable message, a range inside
// the document for each location, and the raw text in `detail`, and no import of a missing module is
// required. Then `expected` gives, for each case, the polished error it must produce (a pattern for
// the message and the text of the document at its range), or `clean` if it must compile without errors.

import { spawn } from "node:child_process";
import os from "node:os";
import { fileURLToPath } from "node:url";
import corpus from "./corpus.mjs";

const clean = { clean: true };
const err = (message, text) => ({ message, text });

const expected = {
  "lex-bad-char": err(/^Unexpected character `¤`\.$/, "¤"),
  "lex-bad-char-alone": err(/^Unexpected character `§`\.$/, "§"),
  "lex-unterminated-string": err(/missing its closing quote/, '"abc'),
  "lex-unterminated-string-multiline": err(/missing its closing quote/, '"abc'),
  "lex-unterminated-comment": err(/^This comment is never closed/, "/*"),
  "lex-bad-escape": clean, // * a warning
  "lex-tab-indent": err(/^Tabs cannot be used for indentation/, "\t"),
  "lex-unclosed-paren": err(/^This `\(` is never closed\.$/, "("),
  "lex-unclosed-paren-open-op": err(/^This `\(` is never closed\.$/, "("),
  "lex-mismatched-bracket": err(/^This `\)` does not match the opening `\[`\.$/, ")"),
  "lex-stray-close": err(/^This `\)` has no matching opening bracket\.$/, ")"),
  "parse-let-no-name": err(/^Expected a name after `let`\.$/, "="),
  "parse-trailing-op": err(/^An expression is missing after `\+`\.$/, "+"),
  "parse-class-alone": err(/^Expected a name after `class`\.$/, "class"),
  "parse-keyword-name": err(/^`class` is a keyword and cannot be used as a name\.$/, "class"),
  "parse-bad-indent": err(/^Unexpected indentation/, "2"),
  "parse-if-no-then": err(/^Expected `then` after the condition of `if`\.$/, "true"),
  "parse-empty-parens-op": clean,
  "parse-fun-no-body": err(/^Expected a body after `=`\.$/, "="),
  "parse-paren-section": err(/^Unexpected juxtaposition in this pattern/),
  "parse-junk-after": err(/^`then` can only follow a condition in an `if`\.$/, "1 then 2"),
  "elab-unresolved": err(/^Unknown name `undefinedVar`\.$/, "undefinedVar"),
  "elab-unresolved-type": err(/^Type annotations are not supported on `let` bindings/, "x: Foo = 1"),
  "elab-bad-new": err(/^`new` needs a class, not an integer literal\.$/, "new 42"),
  "elab-dup-class": err(/^`A` is defined more than once in this block\.$/, "class A"),
  "elab-member-missing": err(/^Module `M` has no member `nope`\.$/, "M.nope"),
  "elab-return-toplevel": err(/^Return statements are not allowed outside of functions\.$/, "return 1"),
  "elab-set-immutable": clean, // * TODO: silently has no effect across nodes
  "elab-this-toplevel": err(/^Cannot use `this` outside of an object scope\.$/, "this"),
  "elab-trait": err(/^Traits are not supported yet\.$/),
  "elab-using-missing": clean,
  "elab-instance-literal-type": clean,
  "elab-newline-sels": clean,
  "elab-arity-static": err(/^`f` expects 1 argument but got 2\.$/, "f(1, 2)"),
  "elab-ctor-arity": err(/^`P` expects 2 arguments but got 1\.$/, "P(1)"),
  "ucs-non-exhaustive": clean, // * fails at run time
  "ucs-bad-pattern": err(/^Cannot use this reference as a pattern\.$/, "1 + 2"),
  "ucs-non-class-ctor": err(/^This value is an integer, not a class/, "foo(1)"),
  "ucs-pattern-arity": err(/^`P` takes 2 arguments in a pattern, but got 1\.$/, "P(a)"),
  "ucs-dynamic-ctor-compile": err(/^The compiler hit an internal error on this definition\.$/),
  "ucs-dynamic-ctor": clean,
  "ucs-missing-else": clean, // * fails at run time
  "ucs-unreachable": clean, // * TODO: no warning
  "ucs-empty-is": err(/^Expected cases after `is`\.$/, "is"),
  "ir-spread-variance": err(/^Spread parameters must be the last in the parameter list\.$/, "...xs: Array[A]"),
  "ir-nested-module-inline": err(/^Unknown annotation `@inline`\.$/, "@inline"),
  "ir-handler": err(/^Unsupported `handle` binding/),
  "ir-return-in-lambda": err(/^Return statements are not allowed outside of functions\.$/, "return x"),
  "ir-break-outside": err(/^Unknown name `break`\.$/, "break"),
  "deep-parens-2000": err(/too large or too deeply nested for the compiler/),
  "deep-parens-20000": err(/too large or too deeply nested for the compiler/),
  "deep-lists-5000": err(/too large or too deeply nested for the compiler/),
  "long-sum-5000": err(/too large or too deeply nested for the compiler/),
  "long-sum-50000": err(/too large or too deeply nested for the compiler/),
  "deep-lambdas-2000": err(/too large or too deeply nested for the compiler/),
  "deep-if-else-2000": err(/too large or too deeply nested for the compiler/),
  "big-list-4000": err(/^This definition is too large or too deeply nested for the compiler/),
  "long-fun-4000": err(/^This definition is too large or too deeply nested for the compiler/),
  "ucs-wide-conj-12": clean,
  "import-missing-relative": err(/^Cannot find module `\.\/missing\.mls`\.$/, '"./missing.mls"'),
  "import-missing-std": err(/^There is no standard library module `Nope`\.$/, '"std/Nope.mls"'),
  "import-missing-std-used": err(/^There is no standard library module `Nope`\.$/, '"std/Nope.mls"'),
  "import-bad-arg": err(/^Expected a string literal after `import`/, "42"),
  "import-url": clean, // * loaded by the host
  "import-js-missing": clean, // * loaded by the host
  "import-std-ok-bad-member": err(/^Module `Option` has no member `Nope`\.$/, "Option.Nope"), // * the import is static
  "import-std-pattern-not-class": err(/^This value is a function `getOrElse`, not a class, so it cannot be used as a constructor pattern\.$/, "Option.getOrElse(x)"),
  "open-missing": clean, // * TODO: opening a missing module is not reported (see the elaborator's `Open` case)
  "xblock-error-def-used": err(/^Unknown name `undefinedName`\.$/, "undefinedName"),
  "xblock-parse-error-def-used": err(/^This `\(` is never closed\.$/, "("),
  "xblock-internal-error-def-used": clean,
  "warn-pure-stmt": clean,
  "warn-unused-value": clean,
  "rt-throw": clean,
  "rt-throw-nonerror": clean,
  "rt-match-fail": clean,
  "rt-not-a-function": err(/^This value is an integer and cannot be called\.$/, "(x => x)(1)(2)"),
  "rt-null-select": err(/^This value is `null`, which has no member `foo`\.$/, "o.foo"),
  "rt-stack-overflow": clean,
  "rt-dep-of-failed": clean,
};

/** Messages that leak the compiler's internals or are left unpolished. */
const CRYPTIC = /Internal compiler error|Exception|java\.|scala\.|\(of class|Resolution error in|wildcard opens|found error instead|erroneous syntax|Mistmatched|no resolved target|^[a-z]|^$/;

function check(c, r) {
  const problems = [];
  const fail = (msg) => problems.push(msg);
  if (r.threw) return [`update threw: ${r.threw.message}`];
  if (r.hung) return [`update hung: ${r.hung}`];
  if (r.processCrash) return [`process crashed: ${r.processCrash}`];
  if (r.probe !== "ok") fail(`session unusable after the update (probe): ${r.probe}`);
  if (r.fresh !== "ok") fail(`session unusable after the update (fresh document): ${r.fresh}`);
  for (const p of r.result.requiredImports)
    if (/Nope|missing\.mls/.test(p)) fail(`required import of a missing module: ${p}`);
  const diags = r.result.nodes.flatMap((n) => n.diagnostics);
  for (const n of r.result.nodes)
    if (n.failedBody && !n.diagnostics.some((d) => d.kind !== "warning"))
      fail(`node ${n.key} failed without an error diagnostic: ${n.failedBody}`);
  for (const d of diags) {
    if (CRYPTIC.test(d.message)) fail(`cryptic message: ${JSON.stringify(d.message)}`);
    if (typeof d.detail !== "string" || d.detail === "") fail(`no detail: ${d.message}`);
    if (d.locations.length === 0 || d.locations[0].message !== d.message) fail(`bad locations: ${d.message}`);
    for (const l of d.locations)
      if (!l.range || !(0 <= l.range.start && l.range.start < l.range.end && l.range.end <= c.doc.length))
        fail(`location without a range in the document: ${d.message} / ${l.message} ${JSON.stringify(l.range)}`);
      else if (CRYPTIC.test(l.message)) fail(`cryptic related message: ${JSON.stringify(l.message)}`);
  }
  const errors = diags.filter((d) => d.kind !== "warning");
  const exp = expected[c.id];
  if (!exp) fail("no expectation for this case in check.mjs");
  else if (exp.clean) {
    if (errors.length) fail(`unexpected errors: ${errors.map((d) => d.message).join(" | ")}`);
  } else if (!errors.some((d) => exp.message.test(d.message)
      && (exp.text === undefined || d.locations[0].text === exp.text)))
    fail(`expected an error matching ${exp.message}${exp.text === undefined ? "" : ` at ${JSON.stringify(exp.text)}`}; got: `
      + errors.map((d) => `${JSON.stringify(d.message)} at ${JSON.stringify(d.locations[0]?.text)}`).join(" | "));
  return problems;
}

const run = fileURLToPath(new URL("./run.mjs", import.meta.url));
function runCase(c) {
  return new Promise((resolve) => {
    const p = spawn(process.execPath, ["--stack-size=984", run, "--case", c.id], { stdio: ["ignore", "pipe", "pipe"] });
    let out = "", errOut = "";
    p.stdout.on("data", (d) => (out += d));
    p.stderr.on("data", (d) => (errOut += d));
    const timer = setTimeout(() => p.kill("SIGKILL"), 60_000);
    p.on("close", (code, signal) => {
      clearTimeout(timer);
      if (signal) return resolve({ hung: `killed (${signal})` });
      try { resolve(JSON.parse(out)); }
      catch { resolve({ processCrash: `exit ${code}: ${errOut.slice(-800)}` }); }
    });
  });
}

const ids = process.argv.slice(2);
const cases = corpus.filter((c) => ids.length === 0 || ids.includes(c.id));
const results = new Array(cases.length);
let next = 0;
const workers = Array.from({ length: Math.max(1, Math.min(8, os.cpus().length >> 1)) }, async () => {
  while (next < cases.length) {
    const i = next++;
    results[i] = check(cases[i], await runCase(cases[i]));
  }
});
await Promise.all(workers);
let failed = 0;
cases.forEach((c, i) => {
  if (results[i].length === 0) return;
  failed++;
  console.log(`FAIL ${c.id}`);
  for (const p of results[i]) console.log(`  ${p}`);
});
console.log(`failures: ${cases.length - failed}/${cases.length} cases pass`);
process.exit(failed === 0 ? 0 : 1);
