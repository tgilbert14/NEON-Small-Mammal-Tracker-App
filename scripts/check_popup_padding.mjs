#!/usr/bin/env node
// A SweetAlert2 popup gives the page its own right padding back (2026-12-15).
//
// SweetAlert2 11.10.0 pads <body> on the right while a popup is open, and on
// close writes the padding it measured at open time back as an inline style.
// After "How it works" the page kept 24 px (or 12 px on a phone) of right
// padding at any later width. Every popup in the app's own scripts now opens
// through smtSwal() in www/app.js, which gives <body> back the inline value it
// had before. This check fails when a popup calls Swal.fire() directly (a toast
// may: SweetAlert2 pads the page only for a popup), when the help dialog does
// not open through smtSwal(), or when smtSwal() stops putting the padding back.
// Fails on main 2dcc9e3. Run from anywhere: node scripts/check_popup_padding.mjs
import { readdirSync, readFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const www = join(root, "www");
let passed = 0;
const fail = (msg) => { console.error(`FAIL: ${msg}`); process.exit(1); };
const check = (ok, msg) => { if (!ok) fail(msg); passed += 1; console.log(`PASS ${String(passed).padStart(2, "0")}: ${msg}`); };

// The source with comments blanked out (line breaks kept, so line numbers hold).
function code(src) {
  let out = "", quote = null;
  for (let i = 0; i < src.length; i++) {
    const c = src[i], n = src[i + 1];
    if (quote) { out += c; if (c === "\\") { out += n ?? ""; i++; } else if (c === quote) quote = null; continue; }
    if (c === '"' || c === "'" || c === "`") { quote = c; out += c; continue; }
    if (c === "/" && n === "/") { while (i < src.length && src[i] !== "\n") { out += " "; i++; } out += src[i] ?? ""; continue; }
    if (c === "/" && n === "*") {
      const end = src.indexOf("*/", i + 2), stop = end < 0 ? src.length : end + 2;
      out += src.slice(i, stop).replace(/[^\n]/g, " "); i = stop - 1; continue;
    }
    out += c;
  }
  return out;
}
// The text of a call's arguments, from the "(" at `open` to its matching ")".
function args(src, open) {
  let depth = 0, quote = null;
  for (let i = open; i < src.length; i++) {
    const c = src[i];
    if (quote) { if (c === "\\") i++; else if (c === quote) quote = null; continue; }
    if (c === '"' || c === "'" || c === "`") { quote = c; continue; }
    if (c === "(") depth++;
    else if (c === ")" && --depth === 0) return src.slice(open + 1, i);
  }
  return "";
}
// The body of a top-level `function name(...) {...}`.
function body(src, name) {
  const m = src.match(new RegExp(`function ${name}\\s*\\([^)]*\\)\\s*\\{`));
  if (!m) return null;
  let depth = 0;
  for (let i = m.index + m[0].length - 1; i < src.length; i++) {
    if (src[i] === "{") depth++;
    else if (src[i] === "}" && --depth === 0) return src.slice(m.index, i + 1);
  }
  return null;
}

const files = readdirSync(www).filter((f) => f.endsWith(".js"));
const app = code(readFileSync(join(www, "app.js"), "utf8"));
const helper = body(app, "smtSwal");
check(!!helper && /Swal\.fire\(\s*opts\s*\)/.test(helper),
  "www/app.js defines smtSwal(), which opens the popup with Swal.fire()");
check(!!helper && /didClose/.test(helper) && /Swal\.isVisible\(\)/.test(helper) &&
  /getPropertyValue\(\s*["']padding-right["']\s*\)/.test(helper) &&
  /removeProperty\(\s*["']padding-right["']\s*\)/.test(helper),
  "smtSwal() notes <body>'s inline right padding before the first popup and puts it back after the last one closes");

const direct = [];
for (const f of files) {
  const src = code(readFileSync(join(www, f), "utf8"));
  for (const m of src.matchAll(/Swal\.fire\s*\(/g)) {
    const inHelper = f === "app.js" && helper && m.index >= app.indexOf(helper) && m.index < app.indexOf(helper) + helper.length;
    const toast = /\btoast\s*:\s*true\b/.test(args(src, m.index + m[0].length - 1));
    if (!inHelper && !toast) direct.push(`${f}:${src.slice(0, m.index).split("\n").length}`);
  }
}
check(direct.length === 0,
  `every popup in www/*.js opens through smtSwal(), only toasts call Swal.fire() (direct: ${direct.join(", ") || "none"})`);

const confirm = code(readFileSync(join(www, "confirm.js"), "utf8"));
const help = [...confirm.matchAll(/smtSwal\s*\(/g)].some((m) => /How this works/.test(args(confirm, m.index + m[0].length - 1)));
check(help, "the \"How it works\" dialog (www/confirm.js) opens through smtSwal()");

console.log(`\nAll ${passed} popup padding checks passed.`);
