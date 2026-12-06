#!/usr/bin/env node
// Dialog header contrast (2026-12-06). Every dialog's title, and the site code
// beside it in the About and climate dialogs, sits on the --pine bar. Measured on
// the rendered dialogs, the site code at 80% opacity read 3.55:1 in light mode,
// and white on the brighter dark-mode bar read 2.65:1 for the title and 2.20:1
// for the code. This check reads the header colours and --pine for both themes
// from www/styles.css and requires 4.5:1, and requires the site code to carry no
// opacity of its own. It guards the stylesheet; the rendered measurement is in
// docs/BUILD-TEST-HANDOFF.md (2026-12-06).
// Run from the repository root: node scripts/check_dialog_header.mjs
import { readFileSync } from "node:fs";

const css = readFileSync("www/styles.css", "utf8").replace(/\/\*[\s\S]*?\*\//g, "");
const fail = (message) => { console.error(`dialog header contract: ${message}`); process.exit(1); };

// the declarations of the first rule whose selector list is exactly `selector`
const rule = (selector) => {
  const escaped = selector.replace(/[.*+?^${}()|[\]\\]/g, "\\$&").replace(/\s+/g, "\\s+");
  const m = css.match(new RegExp(`(?:^|[}\\s])${escaped}\\s*\\{([^}]*)\\}`));
  return m ? m[1] : null;
};
const prop = (decls, name) => {
  const m = decls && decls.match(new RegExp(`(?:^|;)\\s*${name}\\s*:\\s*([^;]+)`));
  return m ? m[1].replace(/!important/, "").trim() : null;
};
const hex = (value) => {
  const m = value && value.match(/^#([0-9a-f]{3}|[0-9a-f]{6})$/i);
  if (!m) return null;
  const h = m[1].length === 3 ? m[1].replace(/./g, "$&$&") : m[1];
  return [0, 2, 4].map((i) => parseInt(h.slice(i, i + 2), 16));
};
const lin = (v) => { v /= 255; return v <= 0.04045 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); };
const L = ([r, g, b]) => 0.2126 * lin(r) + 0.7152 * lin(g) + 0.0722 * lin(b);
const ratio = (a, b) => (Math.max(L(a), L(b)) + 0.05) / (Math.min(L(a), L(b)) + 0.05);

const pineLight = hex(prop(rule(":root"), "--pine"));
const pineDark = hex(prop(rule('[data-bs-theme="dark"]'), "--pine"));
const header = rule(".modal-header");
const headerDark = rule('[data-bs-theme="dark"] .modal-header');
if (!pineLight || !pineDark) fail("could not read --pine for both themes");
if (!header || prop(header, "background") !== "var(--pine)") fail(".modal-header must sit on var(--pine)");
const textLight = hex(prop(header, "color"));
const textDark = hex(prop(headerDark, "color"));
if (!textLight) fail(".modal-header needs a hex text colour");
if (!textDark) fail('[data-bs-theme="dark"] .modal-header needs its own hex text colour: white on the dark-mode bar is under 3:1');
const results = [["light", textLight, pineLight], ["dark", textDark, pineDark]].map(([theme, fg, bg]) => [theme, ratio(fg, bg)]);
for (const [theme, r] of results) {
  if (r < 4.5) fail(`the ${theme} dialog header text is ${r.toFixed(2)}:1 on --pine; it needs 4.5:1`);
}
const code = rule(".modal-header .si-code");
if (!code || prop(code, "color") !== "inherit") fail(".modal-header .si-code must take the header's colour (color: inherit)");
if (prop(code, "opacity") !== null) fail(".modal-header .si-code must not fade the header colour (no opacity)");
const darkClose = rule('[data-bs-theme="dark"] .modal-header .btn-close');
if (!darkClose || prop(darkClose, "filter") !== "none") fail("a header close button must stay dark on the dark-mode bar (filter: none)");
console.log(`Dialog header OK: ${results.map(([t, r]) => `${t} ${r.toFixed(2)}:1`).join(", ")} on --pine; the site code takes the header colour at full strength.`);
