// Runs each document of corpus.mjs through `createReplSession().update` in its own process (to survive
// hangs and crashes) and records what comes out. Usage: node test/failures/run.mjs [id...]
// Writes results.json next to this script. `check.mjs` runs the same cases and checks the diagnostics.
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import { fileURLToPath } from "node:url";
import corpus from "./corpus.mjs";

const here = fileURLToPath(new URL(".", import.meta.url));
const TIMEOUT_MS = 60_000;

const errInfo = (e) => ({
  ctor: e?.constructor?.name ?? typeof e,
  message: String(e instanceof Error ? e.message : e).slice(0, 600),
  stack: e instanceof Error ? (e.stack ?? "").split("\n").slice(1, 4).map((l) => l.trim()) : [],
});

async function runCase(c) {
  const pkg = await import(new URL("../../index.mjs", import.meta.url));
  const session = pkg.createReplSession();
  const out = { id: c.id, cat: c.cat };
  const summarise = (res, doc) => ({
    setupDiagnostics: res.diagnostics,
    requiredImports: res.requiredImports.map((i) => i.source.path ?? i.source.key),
    nodes: res.nodes.map((n) => ({
      key: n.key, outputs: n.outputs, inputs: n.inputs,
      failedBody: n.body.startsWith("throw new globalThis.Error(") ? n.body : null,
      diagnostics: n.diagnostics.map((d) => ({
        kind: d.kind, source: d.source, message: d.message.slice(0, 600),
        detail: d.detail === undefined ? null : d.detail.slice(0, 600),
        locations: d.locations.map((l) => ({ message: l.message.slice(0, 300), range: l.range,
          text: l.range ? doc.slice(l.range.start, l.range.end).slice(0, 80) : null })),
      })),
    })),
  });
  let t0 = performance.now();
  let res;
  try {
    res = session.update(c.doc);
    out.result = summarise(res, c.doc);
  } catch (e) {
    out.threw = errInfo(e);
  }
  out.ms = Math.round(performance.now() - t0);
  // * Is the session still usable?
  const probe = c.doc + "\nlet okProbe = 40 + 2\n";
  try {
    const r2 = session.update(probe);
    const last = r2.nodes.at(-1);
    out.probe = last && last.outputs.includes("okProbe") && !last.failedBody && last.diagnostics.length === 0
      ? "ok" : `bad: ${JSON.stringify(last?.diagnostics ?? null).slice(0, 300)}`;
  } catch (e) {
    out.probe = `threw: ${errInfo(e).message.slice(0, 200)}`;
  }
  try {
    const r3 = session.update("let fresh = 1\n");
    out.fresh = r3.nodes.length === 1 && r3.nodes[0].diagnostics.length === 0 ? "ok" : `bad: ${JSON.stringify(r3.nodes).slice(0, 300)}`;
  } catch (e) {
    out.fresh = `threw: ${errInfo(e).message.slice(0, 200)}`;
  }
  if (c.run && res) {
    const required = await pkg.loadImports(res.requiredImports).catch((e) => ({ __err: e }));
    const requiredNames = res.requiredImports.map((i) => i.name);
    const AsyncFunction = (async () => {}).constructor;
    const env = { echo: () => {}, recho: {} };
    out.runtime = [];
    for (const node of res.nodes) {
      try {
        const nodeImports = await pkg.loadImports(node.imports);
        const fn = new AsyncFunction(...requiredNames, ...node.params, node.body);
        Object.assign(env, await fn(...requiredNames.map((n) => required[n]),
          ...node.inputs.map((n) => env[n]), ...node.imports.map((i) => nodeImports[i.name])));
        out.runtime.push({ key: node.key, ok: true });
      } catch (e) {
        out.runtime.push({ key: node.key, ok: false, error: errInfo(e) });
      }
    }
  }
  return out;
}

export { runCase };

if (process.argv[2] === "--case") {
  const c = corpus.find((c) => c.id === process.argv[3]);
  process.stdout.write(JSON.stringify(await runCase(c)));
} else if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const ids = process.argv.slice(2);
  const results = [];
  for (const c of corpus.filter((c) => ids.length === 0 || ids.includes(c.id))) {
    const t0 = Date.now();
    const p = spawnSync(process.execPath, ["--stack-size=984", fileURLToPath(import.meta.url), "--case", c.id],
      { timeout: TIMEOUT_MS, encoding: "utf8", maxBuffer: 64 << 20 });
    let r;
    if (p.error?.code === "ETIMEDOUT" || p.signal) r = { id: c.id, cat: c.cat, hung: `killed after ${Date.now() - t0} ms (${p.signal})` };
    else {
      try { r = JSON.parse(p.stdout); }
      catch { r = { id: c.id, cat: c.cat, processCrash: `exit ${p.status}: ${p.stderr.slice(-800)}` }; }
    }
    results.push(r);
    console.log(c.id, r.threw ? "THREW" : r.hung ? "HUNG" : r.processCrash ? "CRASH" : "ok", r.ms ?? "", r.probe ?? "");
  }
  fs.writeFileSync(here + "results.json", JSON.stringify(results, null, 2));
}
