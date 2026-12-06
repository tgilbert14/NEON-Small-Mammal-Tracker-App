#!/usr/bin/env node
// Browser check: a tab chosen the moment the app says a site is ready must stay
// chosen. A load ends with nav_select("tabs", ...), which reaches the browser
// with the rest of that flush; if the app says ready (loadDone, which lifts the
// loading overlay) before that flush lands, the queued switch undoes the click.
// The app's ready routine is smtLoadDone() in www/app.js: the check wraps it and
// clicks another tab in a microtask right after it runs, before any later server
// message can be handled, then waits two seconds and requires the tabs input and
// the open tab pane to still name the clicked tab.
//
// Three ways in, each one a separate load:
//   cold    for each site, a fresh page opens ?site=<SITE> and clicks Population.
//   change  one page opens the first site, picks Community, presses "change
//           site" and the second site's Explore button on the picker map (the
//           popup is opened through Leaflet, the button is the real one). The
//           load lands on the carried Community tab; Population is clicked.
//   search  the same page opens Search, picks a species, presses "Go to this
//           site" for another site (lands on Overview), then again for the site
//           now open (nothing loads; the switch to Overview still goes out).
//
// Then the overlay's safety net, on Playwright's clock, at 1440 and 390 px:
// smtLoadStart() with no load behind it keeps the overlay up at 89 s and 91 s
// (with the 90 s note, which offers no way to close the overlay, since the
// overlay has no control that does) and lifts it by 96 s. A second start 92 s into a first
// one, once right after a loadDone and once with none between, opens with the
// page's own note again (not the first load's 90 s note) and is still up 10 s
// later, so an earlier load's 5 s lift cannot close a later load's overlay.
//
// Needs Playwright with Chromium (npm install -g playwright; npx playwright install chromium).
// Usage, against a running app (ci/boot.sh stops the app it starts, so start one
// yourself, for example on port 7461):
//   NODE_PATH="$(npm root -g)" node scripts/check_tab_after_load.mjs [base-url] [SITE,SITE,...]
// Defaults: http://127.0.0.1:7461 and SRER,JORN,HARV,KONZ (the first two are also
// the change and search sites). Exit 0 when every load keeps the tab and the
// safety net holds, 1 when any does not, 2 when the check could not run.
import { createRequire } from "node:module";

const require = createRequire(import.meta.url);
let chromium;
try {
  ({ chromium } = require("playwright"));
} catch (e) {
  console.error('Playwright is not installed: npm install -g playwright, then run with NODE_PATH="$(npm root -g)".');
  process.exit(2);
}

const base = (process.argv[2] || "http://127.0.0.1:7461").replace(/\/+$/, "");
const sites = (process.argv[3] || "SRER,JORN,HARV,KONZ").split(",").map((s) => s.trim().toUpperCase()).filter(Boolean);
const CLICK = "population";        // the tab clicked at ready
const CARRY = "community";         // the tab "change site" carries to the next site
const SPECIES = "Dipodomys merriami";
const HOLD_MS = 2000;

// ---- page side ------------------------------------------------------------
// Runs before the app's own scripts. At DOMContentLoaded it wraps smtLoadDone()
// (the handlers call it by name, so they reach the wrapper); when armed, the
// wrapper clicks the target tab in a microtask right after the overlay lifts.
function instrument(armAtStart) {
  const C = (window.__tabCheck = { armed: !!armAtStart, target: armAtStart || null, ready: null, clicked: false });
  const iv = () => (window.Shiny && Shiny.shinyapp ? Shiny.shinyapp.$inputValues : {});
  C.tab = () => { const v = iv(); const k = Object.keys(v).find((x) => x === "tabs" || x.split(":")[0] === "tabs"); return k ? v[k] : null; };
  // the open pane, named by the link that opens it (follow each href to its pane)
  C.pane = () => {
    const nav = document.getElementById("tabs");
    const links = nav ? Array.from(nav.querySelectorAll("a[data-value]")) : [];
    const open = links.filter((a) => {
      const h = a.getAttribute("href") || "";
      const p = h.length > 1 && h[0] === "#" ? document.getElementById(h.slice(1)) : null;
      return p && p.classList.contains("active");
    }).map((a) => a.getAttribute("data-value"));
    return open.length ? open.join(" and ") : null;
  };
  C.arm = (target) => { C.armed = true; C.target = target; C.ready = null; C.clicked = false; };
  document.addEventListener("DOMContentLoaded", () => {
    const orig = window.smtLoadDone;
    if (typeof orig !== "function") { C.missing = true; return; }
    window.smtLoadDone = function () {
      const r = orig.apply(this, arguments);
      if (C.armed && !C.ready) {
        C.ready = { tab: C.tab(), at: Math.round(performance.now()) };
        queueMicrotask(() => {
          const link = document.querySelector(`#tabs a[data-value="${C.target}"]`);
          if (link) { link.click(); C.clicked = true; }
          C.armed = false;
        });
      }
      return r;
    };
  });
}

// Open one site's popup on the picker map; true once it is open.
function openPopup(code) {
  const w = window.HTMLWidgets && HTMLWidgets.find("#pickerMap");
  const m = w && w.getMap && w.getMap();
  if (!m) return false;
  const re = new RegExp("(['\"]|&quot;|&#39;)" + code + "(['\"]|&quot;|&#39;)");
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
  if (!found) return false;
  found.openPopup();
  return true;
}

// ---- node side --------------------------------------------------------------
const idle = (page) => page.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"), null, { timeout: 60000 });
async function settle(page) { await idle(page); await page.waitForTimeout(1500); await idle(page); }

let failed = 0;
let broken = 0;
const results = [];
// Arm (unless the page was armed at start), run the action that starts a load,
// wait for the click at ready, hold, then read the tabs input and the open pane.
async function loadAndClick(page, label, action, armed = false) {
  if (!armed) await page.evaluate((t) => window.__tabCheck.arm(t), CLICK);
  await action();
  await page.waitForFunction(() => window.__tabCheck.clicked, null, { timeout: 120000 });
  await page.waitForTimeout(HOLD_MS);
  const s = await page.evaluate(() => ({ ready: window.__tabCheck.ready, input: window.__tabCheck.tab(), pane: window.__tabCheck.pane(), url: location.search }));
  const ok = s.input === CLICK && s.pane === CLICK;
  if (!ok) failed++;
  results.push({ label, ok });
  console.log(`${ok ? "ok  " : "FAIL"} ${label}: tab at ready ${s.ready.tab}, clicked ${CLICK}; ${HOLD_MS / 1000} s later the tabs input is ${s.input} and the open pane is ${s.pane}${ok ? "" : " (switched back)"}; address ${s.url}`);
}
async function newPage(browser, armAtStart = null, viewport = { width: 1440, height: 900 }) {
  const ctx = await browser.newContext({ viewport });
  await ctx.route(/neonscience\.org/i, (r) => r.abort());   // the check never fetches from NEON
  const page = await ctx.newPage();
  const errors = [];
  page.on("pageerror", (e) => errors.push(e.message));
  page.on("console", (m) => { if (m.type() === "error") errors.push(m.text()); });
  await page.addInitScript(instrument, armAtStart);
  return { ctx, page, errors };
}
async function step(label, fn) {
  try { await fn(); } catch (e) { broken++; console.log(`ERR  ${label}: ${String(e.message).split("\n")[0]}`); }
}
const noteErrors = (where, errors) => {
  if (errors.length) console.log(`     ${errors.length} console error${errors.length === 1 ? "" : "s"} ${where}; first: ${errors[0].slice(0, 160)}`);
};

let browser;
try {
  browser = await chromium.launch();
} catch (e) {
  console.error(`Chromium did not start: ${String(e.message).split("\n")[0]}`);
  process.exit(2);
}

// cold: a fresh page per site, armed before the app's scripts run
for (const site of sites) {
  const { ctx, page, errors } = await newPage(browser, CLICK);
  await step(`cold ${site}`, () => loadAndClick(page, `cold ?site=${site}`,
    () => page.goto(`${base}/?site=${encodeURIComponent(site)}`, { waitUntil: "domcontentloaded", timeout: 120000 }), true));
  noteErrors(`on ?site=${site}`, errors);
  await ctx.close();
}

// change and search: one page
if (sites.length >= 2) {
  const [first, second] = sites;
  const { ctx, page, errors } = await newPage(browser);
  await step("change site", async () => {
    await page.goto(`${base}/?site=${encodeURIComponent(first)}`, { waitUntil: "domcontentloaded", timeout: 120000 });
    await page.waitForSelector("#changeSite", { state: "visible", timeout: 120000 });
    await settle(page);
    await page.locator(`#tabs a[data-value="${CARRY}"]`).first().click();
    await page.waitForFunction((t) => window.__tabCheck.tab() === t, CARRY, { timeout: 20000 });
    await settle(page);
    await page.locator("#changeSite").first().click();
    await page.waitForFunction(() => { const el = document.getElementById("pickerMap"); return !!el && el.getBoundingClientRect().width > 0; }, null, { timeout: 30000 });
    await settle(page);
    await page.waitForFunction(openPopup, second, { timeout: 30000, polling: 250 });
    await page.waitForTimeout(400);
    const go = page.locator(".leaflet-popup-content").filter({ hasText: new RegExp(`\\b${second}\\b`) }).locator("button.sp-go").first();
    await go.waitFor({ state: "visible", timeout: 10000 });
    await loadAndClick(page, `change site ${first} -> ${second} (lands on the carried ${CARRY} tab)`, () => go.click());
  });
  await step("search", async () => {
    await settle(page);
    await page.locator('#tabs a[data-value="search"]').first().click();
    await settle(page);
    await page.locator("#searchTaxon + .selectize-control .selectize-input").first().click();
    await page.keyboard.type(SPECIES, { delay: 20 });
    // the open dropdown only: the hidden individual pickers list species names too
    await page.locator(".selectize-dropdown .option:visible", { hasText: SPECIES }).first().click({ timeout: 20000 });
    await page.waitForSelector("#searchTaxonTbl .search-go", { state: "visible", timeout: 30000 });
    await settle(page);
    const open = await page.evaluate(() => (new URLSearchParams(location.search).get("site") || "").toUpperCase());
    const other = await page.evaluate((o) => {
      const b = Array.from(document.querySelectorAll("#searchTaxonTbl .search-go")).find((x) => x.dataset.smtValue !== o);
      return b ? b.dataset.smtValue : null;
    }, open);
    if (!other) throw new Error(`the ${SPECIES} table lists no site other than ${open}`);
    const goTo = (code) => () => page.locator(`#searchTaxonTbl .search-go[data-smt-value="${code}"]`).first().click();
    await loadAndClick(page, `search: Go to this site ${other} from ${open} (lands on Overview)`, goTo(other));
    await settle(page);
    await page.locator('#tabs a[data-value="search"]').first().click();
    await settle(page);
    await page.waitForSelector(`#searchTaxonTbl .search-go[data-smt-value="${other}"]`, { state: "visible", timeout: 30000 });
    await loadAndClick(page, `search: Go to this site ${other} while it is open (nothing loads)`, goTo(other));
  });
  noteErrors("in the change and search page", errors);
  await ctx.close();
}

// safety net: a start with no load behind it, on the page's own clock, at 1440
// and 390 px. With no loadDone the overlay shows a note at 90 s and lifts 5 s
// later. A second start 92 s into a first one, right after a loadDone or with
// none between, must open with the page's own note and keep its overlay up.
const PAGE_NOTE = "Building the leaderboard";   // the note ui.R builds the overlay with
const LATE_NOTE = "Still working.";             // the note the 90 s step writes
let netChecks = 0;
let netFailed = 0;
for (const viewport of [{ width: 1440, height: 900 }, { width: 390, height: 844 }]) {
  const at = `${viewport.width} px`;
  const { ctx, page, errors } = await newPage(browser, null, viewport);
  const overlay = () => page.evaluate(() => {
    const ov = document.getElementById("loadOverlay");
    const note = document.querySelector(".load-note");
    return { up: !!ov && getComputedStyle(ov).display !== "none", note: note ? note.textContent.trim() : "",
             control: !!ov && ov.querySelectorAll("button, a, [role='button']").length > 0 };
  });
  const expect = (label, s, up, noteStart) => {
    const ok = s.up === up && (!up || !noteStart || s.note.startsWith(noteStart));
    netChecks++;
    if (!ok) netFailed++;
    console.log(`${ok ? "ok  " : "FAIL"} safety net at ${at}, ${label}: the overlay is ${s.up ? `up, note "${s.note.slice(0, 48)}"` : "down"}` +
      `${ok ? "" : ` (expected ${up ? `up${noteStart ? ` with "${noteStart}..."` : ""}` : "down"})`}`);
  };
  // The overlay has no control that closes it (it lifts itself 5 s after the
  // 90 s note), so that note must not offer to close it. On main 3bfea15 it said
  // "You can close this and try again."
  const expectNoCloseOffer = (label, s) => {
    const ok = s.control || !/\b(close|dismiss|try again)\b/i.test(s.note);
    netChecks++;
    if (!ok) netFailed++;
    console.log(`${ok ? "ok  " : "FAIL"} safety net at ${at}, ${label}: the note offers ${ok ? "no" : "a"} way to close an overlay with no control: "${s.note}"`);
  };
  await step(`safety net at ${at}`, async () => {
    await page.clock.install();
    await page.goto(`${base}/`, { waitUntil: "domcontentloaded", timeout: 120000 });
    await page.waitForFunction(() => window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected(), null, { timeout: 120000 });
    await settle(page);
    await page.evaluate(() => smtLoadStart("safety net check"));
    await page.clock.runFor(89000);
    expect("89 s after a start that never hears loadDone", await overlay(), true, PAGE_NOTE);
    await page.clock.runFor(2000);
    const at91 = await overlay();
    expect("91 s", at91, true, LATE_NOTE);
    expectNoCloseOffer("91 s", at91);
    await page.clock.runFor(5000);
    expect("96 s", await overlay(), false, "");
    await page.evaluate(() => smtLoadStart("first"));
    await page.clock.runFor(92000);
    const at92 = await overlay();
    expect("92 s into a first start", at92, true, LATE_NOTE);
    expectNoCloseOffer("92 s into a first start", at92);
    await page.evaluate(() => { smtLoadDone(); smtLoadStart("second"); });
    expect("a start right after a loadDone at 92 s", await overlay(), true, PAGE_NOTE);
    await page.clock.runFor(10000);
    expect("that start 10 s later", await overlay(), true, PAGE_NOTE);
    await page.evaluate(() => smtLoadDone());
    await page.evaluate(() => smtLoadStart("third"));
    await page.clock.runFor(92000);
    await page.evaluate(() => smtLoadStart("fourth"));
    expect("a second start 92 s into a first, no loadDone between", await overlay(), true, PAGE_NOTE);
    await page.clock.runFor(10000);
    expect("that start 10 s later", await overlay(), true, PAGE_NOTE);
    await page.evaluate(() => smtLoadDone());
  });
  noteErrors(`in the safety-net page at ${at}`, errors);
  await ctx.close();
}
await browser.close();

if (broken) {
  console.log(`${broken} way${broken === 1 ? "" : "s"} in could not be checked.`);
  process.exit(2);
}
console.log(failed ? `${failed} of ${results.length} loads switched the chosen tab back.` : `All ${results.length} loads kept the chosen tab.`);
console.log(netFailed ? `${netFailed} of ${netChecks} safety-net checks failed.` : `All ${netChecks} safety-net checks passed.`);
process.exit(failed || netFailed ? 1 : 0);
