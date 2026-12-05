#!/usr/bin/env node
// Keeps manifest.json honest without rebuilding it.
//
//   node ci/manifest.mjs fix      rewrite the file list and checksums to match the repo
//   node ci/manifest.mjs check    exit 1 if they do not match (what CI runs)
//   node ci/manifest.mjs compare <committed.json> <generated.json>
//                                 exit 1 if the package records really differ
//
// The files Connect publishes are the ones matched by APP_FILES in ci/app.conf.
// A checksum is the MD5 of the file's bytes as git stores them.
// If ci/app.conf sets PRE_FIX, `fix` runs that command first. Use it for an
// app that keeps another generated file (a release receipt or stamp) that is
// itself published, so one command brings everything up to date.

import { createHash } from "node:crypto";
import { execFileSync } from "node:child_process";
import { existsSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const manifestPath = join(root, "manifest.json");
const md5 = (buf) => createHash("md5").update(buf).digest("hex");
const byName = (a, b) => {
  const [x, y] = [a.toLowerCase(), b.toLowerCase()];
  return x < y ? -1 : x > y ? 1 : a < b ? -1 : a > b ? 1 : 0;
};

function readSettings() {
  const out = {};
  for (const line of readFileSync(join(root, "ci/app.conf"), "utf8").split(/\r?\n/)) {
    const m = line.match(/^([A-Z][A-Z0-9_]*)=(.*)$/);
    if (!m) continue;
    out[m[1]] = m[2].trim().replace(/^(["'])(.*)\1$/, "$2");
  }
  return out;
}

// Small glob: * matches within one folder, ** matches any depth. Names that
// start with a dot are skipped, as R's list.files() skips them.
function expand(patterns) {
  const found = new Set();
  const walk = (dir) => {
    const abs = join(root, dir);
    if (!existsSync(abs)) return [];
    return readdirSync(abs, { withFileTypes: true }).flatMap((ent) => {
      if (ent.name.startsWith(".")) return [];
      const rel = dir ? `${dir}/${ent.name}` : ent.name;
      return ent.isDirectory() ? walk(rel) : [rel];
    });
  };
  for (const pattern of patterns) {
    const fixed = pattern.split("/");
    while (fixed.length && /[*]/.test(fixed[fixed.length - 1])) fixed.pop();
    const literal = !pattern.includes("*");
    const re = new RegExp("^" + pattern.split("/").map((seg) =>
      seg === "**" ? ".*" : seg.replace(/[.+?^${}()|[\]\\]/g, "\\$&").replace(/\*/g, "[^/]*")).join("/") + "$");
    if (literal) { if (existsSync(join(root, pattern))) found.add(pattern); continue; }
    for (const f of walk(fixed.join("/"))) if (re.test(f)) found.add(f);
  }
  return [...found];
}

// Files git stores with LF but this checkout holds with CRLF (Windows with
// autocrlf): hash what git stores, because that is what Connect receives.
function crlfCheckouts(files) {
  try {
    const out = execFileSync("git", ["ls-files", "--eol", "--", ...files], { cwd: root, encoding: "utf8", maxBuffer: 1 << 26 });
    return new Set(out.split("\n").filter((l) => /^i\/lf\s+w\/crlf\s/.test(l)).map((l) => l.split("\t")[1]));
  } catch { return new Set(); }
}

function currentFiles() {
  const patterns = (readSettings().APP_FILES || "").split(/\s+/).filter(Boolean);
  if (!patterns.length) throw new Error("APP_FILES is not set in ci/app.conf");
  const files = expand(patterns).sort(byName);
  const crlf = crlfCheckouts(files);
  const map = {};
  for (const f of files) {
    let bytes = readFileSync(join(root, f));
    if (crlf.has(f)) bytes = Buffer.from(bytes.toString("latin1").replace(/\r\n/g, "\n"), "latin1");
    map[f] = md5(bytes);
  }
  return map;
}

function fileDiff(recorded, actual) {
  const lines = [];
  for (const f of Object.keys(actual)) {
    if (!(f in recorded)) lines.push(`  not in manifest.json: ${f}`);
    else if (recorded[f] !== actual[f]) lines.push(`  changed since manifest.json was written: ${f}`);
  }
  for (const f of Object.keys(recorded)) if (!(f in actual)) lines.push(`  in manifest.json but not in the repo: ${f}`);
  return lines;
}

const recordedFiles = (manifest) =>
  Object.fromEntries(Object.entries(manifest.files || {}).map(([f, v]) => [f, String(v.checksum || "").toLowerCase()]));

function fixOrCheck(write) {
  const preFix = readSettings().PRE_FIX;
  if (write && preFix) {
    console.log(`running PRE_FIX from ci/app.conf: ${preFix}`);
    execFileSync("bash", ["-c", preFix], { cwd: root, stdio: "inherit" });
  }
  const text = readFileSync(manifestPath, "utf8");
  const manifest = JSON.parse(text);
  const actual = currentFiles();
  const lines = fileDiff(recordedFiles(manifest), actual);
  if (!lines.length) { console.log(`manifest files ok: ${Object.keys(actual).length} files match`); return 0; }
  if (!write) {
    console.error("manifest.json does not match the app's files:");
    console.error(lines.slice(0, 40).join("\n"));
    if (lines.length > 40) console.error(`  ... and ${lines.length - 40} more`);
    console.error("\nFix: run `node ci/manifest.mjs fix`, then commit manifest.json.");
    return 1;
  }
  // Keep the existing order and put new files where they sort.
  const order = Object.keys(manifest.files || {}).filter((f) => f in actual);
  for (const f of Object.keys(actual)) {
    if (order.includes(f)) continue;
    const at = order.findIndex((g) => byName(g, f) > 0);
    order.splice(at < 0 ? order.length : at, 0, f);
  }
  manifest.files = Object.fromEntries(order.map((f) => [f, { checksum: actual[f] }]));
  const next = JSON.stringify(manifest, null, 2) + "\n";
  if (JSON.stringify(JSON.parse(text), null, 2) + "\n" !== text) {
    console.error("manifest.json is not in the layout this tool writes; not touching it. Regenerate it with the manifest writer instead.");
    return 1;
  }
  writeFileSync(manifestPath, next);
  console.log(`manifest.json updated (${lines.length} change${lines.length === 1 ? "" : "s"}):`);
  console.log(lines.slice(0, 40).join("\n"));
  console.log("Commit manifest.json with your change.");
  return 0;
}

// What Connect acts on for a package: which one, which version, from where.
const record = (p) => ({
  version: p?.description?.Version ?? null,
  source: p?.Source ?? null,
  repository: p?.Repository ?? null,
});

function compare(committedPath, generatedPath) {
  const committed = JSON.parse(readFileSync(committedPath, "utf8"));
  const generated = JSON.parse(readFileSync(generatedPath, "utf8"));
  const lines = [];
  for (const key of ["version", "platform", "metadata"]) {
    if (JSON.stringify(committed[key]) !== JSON.stringify(generated[key])) {
      lines.push(`  ${key}: committed ${JSON.stringify(committed[key])}, this run ${JSON.stringify(generated[key])}`);
    }
  }
  const [a, b] = [committed.packages || {}, generated.packages || {}];
  for (const name of [...new Set([...Object.keys(a), ...Object.keys(b)])].sort()) {
    if (!(name in b)) lines.push(`  ${name}: in manifest.json, not installed by this run`);
    else if (!(name in a)) lines.push(`  ${name}: installed by this run, not in manifest.json`);
    else {
      const [x, y] = [record(a[name]), record(b[name])];
      for (const field of Object.keys(x)) {
        if (x[field] !== y[field]) lines.push(`  ${name} ${field}: committed ${x[field]}, this run ${y[field]}`);
      }
    }
  }
  // The manifest writer and APP_FILES must agree on which files are published.
  const [fa, fb] = [Object.keys(currentFiles()), new Set(Object.keys(generated.files || {}))];
  const onlyA = fa.filter((f) => !fb.has(f));
  const onlyB = [...fb].filter((f) => !fa.includes(f));
  if (onlyA.length || onlyB.length) {
    lines.push("  the manifest writer and APP_FILES in ci/app.conf list different files:");
    for (const f of onlyA.slice(0, 10)) lines.push(`    only APP_FILES: ${f}`);
    for (const f of onlyB.slice(0, 10)) lines.push(`    only the writer: ${f}`);
  }
  if (!lines.length) {
    console.log(`manifest packages ok: ${Object.keys(a).length} packages, same versions and sources as this run installs`);
    return 0;
  }
  console.error("manifest.json does not describe what this run installed:");
  console.error(lines.join("\n"));
  console.error([
    "",
    "If you did not mean to change a dependency, a package source moved: do not",
    "commit the new versions; find what changed in ci/packages.txt or the snapshot.",
    "If you did mean to, take the manifest this run generated and commit it:",
    `  gh run download ${process.env.GITHUB_RUN_ID || "<run id>"} -n manifest -D /tmp/manifest`,
    "  cp /tmp/manifest/manifest.generated.json manifest.json",
  ].join("\n"));
  return 1;
}

const [cmd, ...args] = process.argv.slice(2);
try {
  if (cmd === "fix") process.exit(fixOrCheck(true));
  else if (cmd === "check") process.exit(fixOrCheck(false));
  else if (cmd === "compare" && args.length === 2) process.exit(compare(args[0], args[1]));
  console.error("usage: node ci/manifest.mjs fix | check | compare <committed.json> <generated.json>");
  process.exit(2);
} catch (err) {
  console.error(`manifest.mjs: ${err.message}`);
  process.exit(2);
}
