#!/usr/bin/env node
// Browser check: a dialog opened from inside a dialog. "Compare two sites" opens
// "Detection is not abundance" from inside itself (the info button on a row, or
// "why raw counts aren't compared") when the two sites' detection differs, and
// Shiny replaces the first dialog with the second without closing it. After the
// second one closes, at 1440 px and at 390 px:
//   - keyboard focus is back on "Compare two sites", the control that opened the
//     first dialog;
//   - the page scrolls again: document.body keeps no overflow or padding-right of
//     its own, and an 800 px mouse wheel from the top of the page moves it.
// While the first dialog is open the page is still locked (overflow: hidden).
// www/dialog-focus.js gives both; without it focus falls to <body> and the page
// keeps overflow: hidden until a reload (2ebff84: focus on BODY, the wheel moves
// the page 0 px, at both widths).
//
// Needs Playwright with Chromium (npm install -g playwright; npx playwright install chromium).
// Usage, against a running app (ci/boot.sh stops the app it starts, so start one
// yourself, for example on port 7461):
//   NODE_PATH="$(npm root -g)" node scripts/check_dialog_chain.mjs [base-url] [SITE]
// Defaults: http://127.0.0.1:7461 and SRER. The picker's Compare dialog opens on
// JORN and HARV, whose detection differs. Exit 0 when both widths pass, 1 when
// either fails, 2 when the check could not run.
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
const site = (process.argv[3] || "SRER").toUpperCase();
const WHEEL = 800;
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

class CouldNotRun extends Error {}

async function run(browser, width) {
  const ctx = await browser.newContext({ viewport: { width, height: width < 500 ? 844 : 900 } });
  await ctx.route(/neonscience\.org/i, (r) => r.abort());
  const page = await ctx.newPage();
  const errors = [];
  page.on("pageerror", (e) => errors.push(String(e.message)));
  page.on("console", (m) => { if (m.type() === "error") errors.push(m.text()); });
  const idle = () => page.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"), null, { timeout: 60000 }).catch(() => {});
  try {
    await page.goto(`${base}/?site=${site}`, { waitUntil: "domcontentloaded", timeout: 120000 });
    await page.waitForFunction((c) => (document.querySelector("#heroStats") || {}).textContent?.includes(c), site, { timeout: 90000 })
      .catch(() => { throw new CouldNotRun(`?site=${site} did not load within 90 s`); });
    await idle();
    await sleep(1500);
    for (let i = 0; i < 3 && (await page.$(".modal.show")); i++) { await page.keyboard.press("Escape"); await sleep(700); }

    // the picker, where "Compare two sites" sits
    await page.evaluate(() => window.scrollTo(0, 0));
    await page.locator("#changeSite").first().click({ timeout: 15000 });
    const opener = page.locator("#compareBtn");
    await opener.waitFor({ state: "visible", timeout: 20000 }).catch(() => { throw new CouldNotRun("#compareBtn is not on screen after change site"); });
    await idle();
    await sleep(800);
    const room = await page.evaluate(() => document.scrollingElement.scrollHeight - innerHeight);
    if (room < WHEEL) throw new CouldNotRun(`the page has only ${room} px to scroll, under the ${WHEEL} px wheel`);

    // the first dialog, from the keyboard
    await opener.scrollIntoViewIfNeeded();
    await opener.focus();
    await page.keyboard.press("Enter");
    await page.waitForSelector(".modal.show", { timeout: 20000 }).catch(() => { throw new CouldNotRun("Enter on #compareBtn opened no dialog"); });
    await idle();
    const locked = await page.evaluate(() => getComputedStyle(document.body).overflow);
    await page.locator(".modal.show #runCompare").click({ timeout: 15000 });
    await idle();
    const why = page.locator(".modal.show .cmp-det-flag, .modal.show .cmp-why").first();
    await why.waitFor({ state: "visible", timeout: 60000 })
      .catch(() => { throw new CouldNotRun("the comparison shows no detection note; pick two sites whose detection differs"); });
    await sleep(500);

    // the second dialog, from inside the first
    await why.scrollIntoViewIfNeeded();
    await why.focus();
    await page.keyboard.press("Enter");
    await page.waitForFunction(() => /Detection is not abundance/.test(document.querySelector(".modal.show .modal-title")?.textContent || ""), null, { timeout: 15000 })
      .catch(() => { throw new CouldNotRun('"Detection is not abundance" did not open'); });
    await sleep(500);
    const e0 = errors.length;
    await page.keyboard.press("Escape");
    await page.waitForFunction(() => !document.querySelector(".modal.show, .modal-backdrop"), null, { timeout: 15000 })
      .catch(() => { throw new CouldNotRun("the second dialog did not close"); });
    await sleep(400);

    const s = await page.evaluate(() => {
      const a = document.activeElement;
      return {
        onOpener: a === document.getElementById("compareBtn"),
        active: !a ? "nothing" : a === document.body ? "BODY" : `${a.tagName}${a.id ? "#" + a.id : ""}`,
        overflow: document.body.style.overflow,
        paddingRight: document.body.style.paddingRight,
      };
    });
    // the wheel from the top of the page, over a point that is not the map or a chart
    await page.evaluate(() => window.scrollTo(0, 0));
    await sleep(300);
    const pt = await page.evaluate(() => {
      const xs = [12, innerWidth - 24, Math.round(innerWidth / 2)], ys = [Math.round(innerHeight * 0.75), Math.round(innerHeight / 2), 120];
      for (const y of ys) for (const x of xs) {
        const el = document.elementFromPoint(x, y);
        if (el && !el.closest(".leaflet-container, .js-plotly-plot, .modal, .dataTables_scrollBody")) return [x, y];
      }
      return null;
    });
    if (!pt) throw new CouldNotRun("no point on the page to wheel over");
    await page.mouse.move(pt[0], pt[1]);
    await page.mouse.wheel(0, WHEEL);
    await sleep(900);
    const moved = await page.evaluate(() => Math.round(scrollY));

    const fails = [];
    if (locked !== "hidden") fails.push(`while Compare was open the page was not locked (overflow ${locked})`);
    if (!s.onOpener) fails.push(`focus is on ${s.active}, not on #compareBtn`);
    if (s.overflow || s.paddingRight) fails.push(`document.body keeps overflow "${s.overflow}" and padding-right "${s.paddingRight}"`);
    if (!(moved > 0)) fails.push(`an ${WHEEL} px wheel moved the page ${moved} px`);
    const errs = errors.slice(e0);
    if (errs.length) fails.push(`console error after the second dialog closed: ${errs[0].replace(/\s+/g, " ").slice(0, 200)}`);
    return { width, ok: fails.length === 0, fails, moved, active: s.active };
  } finally {
    await ctx.close();
  }
}

let browser;
try {
  browser = await chromium.launch();
} catch (e) {
  console.error(`Chromium did not start (npx playwright install chromium): ${String(e.message).split("\n")[0]}`);
  process.exit(2);
}
let code = 0;
try {
  for (const width of [1440, 390]) {
    const r = await run(browser, width);
    if (r.ok) console.log(`dialog chain at ${width} px: focus back on #compareBtn, the page scrolls (an ${WHEEL} px wheel moved it ${r.moved} px)`);
    else { code = 1; console.error(`dialog chain at ${width} px failed:`); for (const f of r.fails) console.error(`  ${f}`); }
  }
} catch (e) {
  console.error(`dialog chain check could not run: ${String(e.message).split("\n")[0]}`);
  code = 2;
} finally {
  await browser.close().catch(() => {});
}
process.exit(code);
