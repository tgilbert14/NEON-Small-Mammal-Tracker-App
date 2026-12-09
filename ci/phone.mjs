#!/usr/bin/env node
// The phone first session, on your own machine. It starts a fresh copy of the app,
// opens it at 390 px with touch on one site (?site=), switches to a second site
// with the app's own picker, and fails when Shiny's browser refuses an update
// ("... the output is in an unexpected state ...") or the hero band does not name
// the second site. ci/local.sh runs it after boot.sh; check and live do not.
//
//   node ci/phone.mjs      settings in ci/app.conf (an environment variable wins):
//     PHONE_SITES   two site codes the bundles hold: opened first, then switched to
//     PHONE_PICKER  "map <selector of the Leaflet picker>" or "select <id of the site select>"
//     PHONE_BAND    the band that names the loaded site (default #heroStats)
//     PHONE_CHANGE  what brings a map picker back (default #changeSite)
//     PHONE_ENV     NAME=value pairs for the app, e.g. SMT_LIVE=0
//     PHONE_PORT    the app's port (default BOOT_PORT + 1)
//     DIALOG_OPENERS  controls that open a dialog, space separated CSS selectors; write
//                   "<tab value>@<selector>" when the control sits on a tab that must be shown
//                   first (a tab inside a menu works too). Unset, nothing below about dialogs runs.
//
// With DIALOG_OPENERS it also checks that keyboard focus goes back to the control that
// opened a dialog (www/dialog-focus.js, the same file in every app): at 1440 px, on ?site=
// the first site, each opener is focused, Enter opens its dialog, Escape closes it and focus
// must be on the opener again; then the same with the dialog's own Close button, and one Tab
// must go on to the next control after the opener, not to the top of the page. At 390 px
// the first opener gets the Escape pass once, after the switch. A console error while a
// dialog opens or closes fails it too.
//
// Exit 0 with one line, and nothing checked, when Playwright cannot be imported,
// Chromium does not start or ci/app.conf has no PHONE_SITES. Playwright is found
// the way require() finds it: node_modules in this repo, or NODE_PATH (ci/local.sh
// sets it to `npm root -g` when it is empty). The app runs with NEON_TOKEN removed
// and outside HTTP sent to a closed local port; the browser refuses neonscience.org.
// Water Chemistry at 2d470dd fails this 4 times in 4; at 0adbb69, 0 in 4.

import { spawn } from "node:child_process";
import { closeSync, mkdtempSync, openSync, readFileSync } from "node:fs";
import { createRequire } from "node:module";
import net from "node:net";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const conf = {};
for (const line of readFileSync(join(root, "ci/app.conf"), "utf8").split(/\r?\n/)) {
  const m = line.match(/^([A-Z][A-Z0-9_]*)=(.*)$/);
  if (m) conf[m[1]] = m[2].trim().replace(/^(["'])(.*)\1$/, "$2");
}
const setting = (k, d) => process.env[k] || conf[k] || d;
const skip = (why) => { console.log(`phone check skipped: ${why}`); process.exit(0); };
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

let chromium;
try { ({ chromium } = createRequire(import.meta.url)("playwright")); }
catch { skip("Playwright cannot be imported (npm install -g playwright; ci/local.sh looks in `npm root -g`)"); }
const sites = (setting("PHONE_SITES", "")).split(/[\s,]+/).filter(Boolean).map((s) => s.toUpperCase());
if (!sites.length) skip("ci/app.conf sets no PHONE_SITES");
const [kind, picker] = setting("PHONE_PICKER", "").split(/\s+/);
if (sites.length !== 2 || !["map", "select"].includes(kind) || !picker) {
  console.error('ci/app.conf: PHONE_SITES needs two site codes and PHONE_PICKER "map <selector>" or "select <id>"');
  process.exit(1);
}
const [A, B] = sites;
const band = setting("PHONE_BAND", "#heroStats");
const change = setting("PHONE_CHANGE", "#changeSite");
const openers = setting("DIALOG_OPENERS", "").split(/\s+/).filter(Boolean).map((s) => {
  const i = s.indexOf("@");
  return i > 0 ? { tab: s.slice(0, i), sel: s.slice(i + 1) } : { tab: "", sel: s };
});
const port = Number(setting("PHONE_PORT", Number(process.env.BOOT_PORT || 7461) + 1));
const base = `http://127.0.0.1:${port}`;

let browser;
try { browser = await chromium.launch(); }
catch (e) { skip(`Chromium did not start (npx playwright install chromium): ${String(e.message).split("\n")[0]}`); }

const listening = (p) => new Promise((done) => {
  const s = net.connect({ port: p, host: "127.0.0.1" });
  s.once("connect", () => { s.destroy(); done(true); });
  s.once("error", () => done(false));
});
if (await listening(port)) { await browser.close(); console.error(`port ${port} is in use; set PHONE_PORT`); process.exit(1); }

// A fresh R process: the browser's first request is the first one it sees.
const env = { ...process.env };
delete env.NEON_TOKEN;
for (const k of ["http_proxy", "https_proxy", "HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY"]) env[k] = "http://127.0.0.1:9";
env.no_proxy = env.NO_PROXY = "127.0.0.1,localhost";
for (const pair of setting("PHONE_ENV", "").split(/\s+/).filter(Boolean)) {
  const i = pair.indexOf("=");
  if (i > 0) env[pair.slice(0, i)] = pair.slice(i + 1);
}
const logPath = join(mkdtempSync(join(tmpdir(), "phone-")), "app.log");
const logFd = openSync(logPath, "w");
const app = spawn(process.env.RSCRIPT || "Rscript",
  ["--vanilla", "-e", `shiny::runApp('.', port = ${port}, host = '127.0.0.1', launch.browser = FALSE)`],
  { cwd: root, env, stdio: ["ignore", logFd, logFd], detached: true });

const problems = [];
const errors = [];
let result = "";
let dialogs = "";
try {
  for (let t0 = Date.now(); !(await listening(port)); await sleep(250)) {
    if (app.exitCode !== null) throw new Error(`the app stopped while it was starting (log: ${logPath})`);
    if (Date.now() - t0 > 180000) throw new Error(`the app did not listen on port ${port} within 3 minutes (log: ${logPath})`);
  }
  const ctx = await browser.newContext({ viewport: { width: 390, height: 844 }, isMobile: true, hasTouch: true });
  await ctx.route(/neonscience\.org/i, (r) => r.abort());
  const page = await ctx.newPage();
  page.on("pageerror", (e) => errors.push(String(e.message)));
  page.on("console", (m) => { if (m.type() === "error") errors.push(m.text()); });
  const idle = (pg = page) => pg.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"), null, { timeout: 30000 }).catch(() => {});
  // ms until the band is on screen and names the site, or null after `limit`
  const named = async (code, limit, pg = page) => {
    for (const t0 = Date.now(); Date.now() - t0 < limit; await sleep(100)) {
      const s = await pg.evaluate(bandState, band).catch(() => null);
      if (s && s.shown && s.text.includes(code)) return Date.now() - t0;
    }
    return null;
  };
  const bandText = async () => {
    const s = await page.evaluate(bandState, band).catch(() => null);
    if (!s) return "?";
    return s.found ? `${s.shown ? "" : "(hidden) "}${s.text.slice(0, 120)}` : "(no band)";
  };

  await page.goto(`${base}/?site=${A}`, { waitUntil: "domcontentloaded", timeout: 120000 });
  if ((await named(A, 60000)) === null) throw new Error(`?site=${A} did not show ${A} in ${band} within 60 s; it shows: ${await bandText()}`);
  await idle();
  await sleep(1500);
  await dismissModals(page);

  if (kind === "map") {
    await page.locator(change).first().click({ timeout: 15000 });
    await page.waitForFunction((sel) => { const el = document.querySelector(sel); return !!el && el.getBoundingClientRect().width > 0; }, picker, { timeout: 20000 });
    await page.waitForFunction(openPopup, { mapSel: picker, code: B, open: false }, { timeout: 60000, polling: 250 });
    await idle();
    await sleep(800);
    const how = await page.evaluate(openPopup, { mapSel: picker, code: B, open: true });
    if (!how) throw new Error(`the picker ${picker} has no marker for ${B}`);
    const go = page.locator(".leaflet-popup-content").filter({ hasText: new RegExp(B) }).locator("button, a").filter({ hasText: /Explore/i }).first();
    await go.waitFor({ state: "visible", timeout: 10000 });
    await go.click({ timeout: 10000 });
  } else {
    await page.evaluate(({ id, code }) => {
      const s = document.getElementById(id);
      if (s && s.selectize) s.selectize.setValue(code);
      else if (s) { s.value = code; s.dispatchEvent(new Event("change", { bubbles: true })); }
    }, { id: picker, code: B });
  }
  const ms = await named(B, 30000);
  await idle();
  await sleep(1000);
  if (ms === null) problems.push(`after the switch to ${B}, ${band} does not name ${B} within 30 s; it shows: ${await bandText()}`);
  result = ms === null ? "" : `the band named ${B} ${ms} ms after Explore`;
  const n0 = problems.length;
  if (openers.length) {
    const p = await dialogPass(page, openers[0], "Escape", "390 px");
    if (p) problems.push(p);
  }
  await ctx.close();

  if (openers.length) {
    const desk = await browser.newContext({ viewport: { width: 1440, height: 900 } });
    await desk.route(/neonscience\.org/i, (r) => r.abort());
    const dp = await desk.newPage();
    dp.on("pageerror", (e) => errors.push(String(e.message)));
    dp.on("console", (m) => { if (m.type() === "error") errors.push(m.text()); });
    await dp.goto(`${base}/?site=${A}`, { waitUntil: "domcontentloaded", timeout: 120000 });
    if ((await named(A, 60000, dp)) === null) throw new Error(`at 1440 px, ?site=${A} did not show ${A} in ${band} within 60 s`);
    await idle(dp);
    await sleep(1500);
    await dismissModals(dp);
    for (const o of openers) {
      for (const how of ["Escape", "Close"]) {
        const p = await dialogPass(dp, o, how, "1440 px");
        if (p) problems.push(p);
      }
      const t = await tabPass(dp, o, "1440 px");
      if (t) problems.push(t);
    }
    await desk.close();
    if (problems.length === n0) dialogs = `; focus went back to ${openers.map((o) => o.sel).join(", ")} after Escape and Close at 1440 px and to ${openers[0].sel} at 390 px`;
  }
} catch (e) {
  problems.push(String(e.message).split("\n")[0]);
} finally {
  await browser.close().catch(() => {});
  try { process.kill(-app.pid, "SIGTERM"); } catch {}
  for (let i = 0; i < 40 && app.exitCode === null && app.signalCode === null; i++) await sleep(250);
  if (app.exitCode === null && app.signalCode === null) { try { process.kill(-app.pid, "SIGKILL"); } catch {} }
  closeSync(logFd);
}
const refused = errors.filter((t) => /unexpected state/i.test(t));
for (const t of refused) problems.unshift(`Shiny's browser refused an update: ${t.replace(/\s+/g, " ").slice(0, 300)}`);
if (problems.length) {
  console.error(`phone check failed (?site=${A}, then ${B}, at 390 px):`);
  for (const p of problems) console.error(`  ${p}`);
  if (refused.length) console.error("  An observer that sets a value these outputs read probably runs at priority 0: see ci/setter-priority.R.");
  console.error(`  app log: ${logPath}`);
  process.exit(1);
}
console.log(`phone ok: ?site=${A}, then ${B} through the picker, at 390 px; ${result}${dialogs}; no update refused${errors.length ? ` (${errors.length} other console errors)` : ""}`);

// A first visit can open a welcome dialog over the picker: press its own button
// (Start, Got it, Close...), else Escape.
async function dismissModals(page) {
  for (let i = 0; i < 3; i++) {
    const open = await page.evaluate(() => Array.from(document.querySelectorAll(".modal.show, [role='dialog'][aria-modal='true']"))
      .some((e) => e.getClientRects().length > 0 && getComputedStyle(e).visibility !== "hidden"));
    if (!open) return;
    const btns = page.locator(".modal.show button:visible, .modal.show a.btn:visible");
    let pressed = false;
    for (let j = 0, n = await btns.count(); j < n && !pressed; j++) {
      const t = ((await btns.nth(j).textContent()) || "").replace(/\s+/g, " ").trim();
      if (/^(start|got it|let'?s go|begin|ok|okay|continue|close|dismiss|explore|skip)/i.test(t)) {
        await btns.nth(j).click({ timeout: 5000 }).catch(() => {});
        pressed = true;
      }
    }
    if (!pressed) await page.keyboard.press("Escape");
    await page.waitForTimeout(700);
  }
}

// One keyboard open and close of the dialog an opener shows: focus the opener, Enter, then
// Escape or the Close button in the dialog's footer. "" when focus is back on the opener.
async function dialogPass(pg, o, how, where) {
  const at = `dialog focus at ${where}, ${o.sel}, ${how === "Escape" ? "Escape" : "Close button"}`;
  if (o.tab) await showTab(pg, o);
  const opener = pg.locator(o.sel).first();
  try { await opener.waitFor({ state: "visible", timeout: 30000 }); }
  catch { return `${at}: ${o.sel} is not on screen${o.tab ? ` with the ${o.tab} tab shown` : ""}`; }
  await opener.scrollIntoViewIfNeeded().catch(() => {});
  await opener.focus();
  const e0 = errors.length;
  await pg.keyboard.press("Enter");
  try { await pg.waitForSelector(".modal.show", { timeout: 15000 }); }
  catch { return `${at}: Enter on ${o.sel} opened no dialog within 15 s`; }
  // shown: Bootstrap has moved focus into the dialog
  await pg.waitForFunction(() => { const m = document.querySelector(".modal.show"); return !!m && m.contains(document.activeElement); }, null, { timeout: 5000 }).catch(() => {});
  if (how === "Escape") await pg.keyboard.press("Escape");
  else {
    const close = pg.locator('.modal.show .modal-footer [data-bs-dismiss="modal"], .modal.show .modal-footer [data-dismiss="modal"]').first();
    if (!(await close.count())) return `${at}: the dialog has no Close button in its footer`;
    await close.focus();
    await pg.keyboard.press("Enter");
  }
  try { await pg.waitForFunction(() => !document.querySelector(".modal.show, .modal-backdrop"), null, { timeout: 15000 }); }
  catch { return `${at}: the dialog did not close`; }
  // the shared block gives focus back on the tick after Bootstrap's hidden event
  await pg.waitForFunction(() => !!document.activeElement && document.activeElement !== document.body, null, { timeout: 2000 }).catch(() => {});
  const s = await pg.evaluate(focusState, o.sel);
  const errs = errors.slice(e0);
  if (errs.length) return `${at}: console error while the dialog opened or closed: ${errs[0].replace(/\s+/g, " ").slice(0, 200)}`;
  return s.onOpener ? "" : `${at}: focus is on ${s.active}, not on ${o.sel}`;
}

// After the Close pass: one Tab must reach the next control after the opener.
async function tabPass(pg, o, where) {
  await pg.keyboard.press("Tab");
  const s = await pg.evaluate(nextState, o.sel);
  return s.ok ? "" : `dialog focus at ${where}, ${o.sel}, Tab after the dialog closed: ${s.why}`;
}

// Show the tab an opener sits on (a tab link with that data-value), until the opener is on screen.
// A tab link inside a closed menu cannot be clicked, so that tab is shown through Bootstrap.
async function showTab(pg, o) {
  const sel = `[data-bs-toggle="tab"][data-value="${o.tab}"], [data-toggle="tab"][data-value="${o.tab}"]`;
  const link = pg.locator(sel).first();
  for (let i = 0; i < 3; i++) {
    if (await link.isVisible().catch(() => false)) await link.click({ timeout: 10000 }).catch(() => {});
    else await pg.evaluate((s) => {
      const l = document.querySelector(s);
      if (!l) return;
      if (window.bootstrap && window.bootstrap.Tab) window.bootstrap.Tab.getOrCreateInstance(l).show();
      else if (window.jQuery) window.jQuery(l).tab("show");
    }, sel).catch(() => {});
    if (await pg.locator(o.sel).first().waitFor({ state: "visible", timeout: 10000 }).then(() => true, () => false)) return;
  }
}

// In the page: is focus on the opener, and where is it.
function focusState(sel) {
  const d = (e) => !e ? "nothing" : e === document.body ? "BODY"
    : `${e.tagName}${e.id ? "#" + e.id : ""}${(e.textContent || "").trim() ? ` "${e.textContent.replace(/\s+/g, " ").trim().slice(0, 40)}"` : ""}`;
  const a = document.activeElement, o = document.querySelector(sel);
  return { onOpener: !!o && a === o, active: d(a) };
}

// In the page: focus follows the opener and no visible control sits between them.
function nextState(sel) {
  const d = (e) => !e ? "nothing" : e === document.body ? "BODY"
    : `${e.tagName}${e.id ? "#" + e.id : ""}${(e.textContent || "").trim() ? ` "${e.textContent.replace(/\s+/g, " ").trim().slice(0, 40)}"` : ""}`;
  const o = document.querySelector(sel), a = document.activeElement;
  if (!o) return { ok: false, why: `${sel} is no longer on the page` };
  if (!a || a === document.body || a === o) return { ok: false, why: `focus is on ${d(a)}` };
  if (o.contains(a) || !(o.compareDocumentPosition(a) & Node.DOCUMENT_POSITION_FOLLOWING))
    return { ok: false, why: `one Tab went to ${d(a)}, which comes before ${sel}` };
  const shown = (e) => e.getClientRects().length > 0 && getComputedStyle(e).visibility !== "hidden" && !e.closest("[inert]");
  const skipped = Array.from(document.querySelectorAll('a[href], button, input:not([type="hidden"]), select, textarea, summary, [tabindex]'))
    .find((e) => e !== a && !o.contains(e) && !e.contains(a) && !e.disabled && e.tabIndex >= 0 && shown(e) &&
      (o.compareDocumentPosition(e) & Node.DOCUMENT_POSITION_FOLLOWING) && (e.compareDocumentPosition(a) & Node.DOCUMENT_POSITION_FOLLOWING));
  return skipped ? { ok: false, why: `one Tab went to ${d(a)}, past ${d(skipped)}` } : { ok: true, to: d(a) };
}

// In the page: is the band there, is it on screen, and what does it say. A
// uiOutput styled display: contents has no box of its own; it is on screen when
// one of its children is.
function bandState(sel) {
  const shown = (el) => {
    const cs = getComputedStyle(el);
    if (cs.display === "contents") return Array.from(el.children).some(shown);
    return el.getClientRects().length > 0 && cs.visibility !== "hidden";
  };
  const el = document.querySelector(sel);
  if (!el) return { found: false, shown: false, text: "" };
  return { found: true, shown: shown(el), text: (el.textContent || "").replace(/\s+/g, " ").trim() };
}

// In the page: find the marker whose popup names `code` and has an Explore button
// (inside layer and cluster groups too); with open, open that popup, zooming in
// when the marker sits in a cluster.
function openPopup({ mapSel, code, open }) {
  const w = window.HTMLWidgets && HTMLWidgets.find(mapSel);
  const m = w && w.getMap && w.getMap();
  if (!m) return false;
  const re = new RegExp("(['\"]|&quot;|&#39;|&#x27;|>|\\b)" + code + "(['\"]|&quot;|&#39;|&#x27;|<|\\b)");
  let found = null;
  const test = (l) => {
    if (found) return;
    if (typeof l.getLayers === "function") { l.getLayers().forEach(test); return; }
    const p = typeof l.getPopup === "function" && l.getPopup();
    if (!p) return;
    let c = p.getContent();
    if (typeof c === "function") { try { c = c(l); } catch (e) { c = ""; } }
    const s = typeof c === "string" ? c : (c && c.outerHTML) || "";
    if (re.test(s) && /Explore/i.test(s)) found = l;
  };
  m.eachLayer(test);
  if (!found || !open) return !!found;
  if (m.hasLayer(found)) { found.openPopup(); return true; }
  m.setView(found.getLatLng(), 9, { animate: false });
  let tries = 0;
  const iv = setInterval(() => {
    tries++;
    if (m.hasLayer(found)) { clearInterval(iv); found.openPopup(); }
    else if (tries === 15) m.setView(found.getLatLng(), 12, { animate: false });
    else if (tries > 40) clearInterval(iv);
  }, 100);
  return true;
}
