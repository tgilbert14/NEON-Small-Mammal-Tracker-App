#!/usr/bin/env node
// For an app that does not print its own build identity: prove the published
// app serves this commit by comparing every file under www/ that Connect
// serves with the checksum recorded in manifest.json. Polls until they all
// match, the page carries the app's title and no host error page is shown.
//
//   node ci/live-assets.mjs            uses CONNECT_URL and BOOT_MARKER from ci/app.conf
//
// The www/ comparison alone cannot tell apart two commits that leave www/
// unchanged (an R-only or data-only change). So when ci/app.conf sets
// REVISION_META, the first page must also carry
//   <meta name="<REVISION_META>" content="<md5 of manifest.json>">
// which the app writes at start-up from its own manifest.json. Every change to
// a published file changes manifest.json, so that value names the commit.

import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const settings = {};
for (const line of readFileSync(join(root, "ci/app.conf"), "utf8").split(/\r?\n/)) {
  const m = line.match(/^([A-Z][A-Z0-9_]*)=(.*)$/);
  if (m) settings[m[1]] = m[2].trim().replace(/^(["'])(.*)\1$/, "$2");
}
const base = (process.env.CONNECT_URL || settings.CONNECT_URL || "").replace(/\/+$/, "");
const marker = settings.BOOT_MARKER || "";
if (!base) { console.error("CONNECT_URL is not set in ci/app.conf"); process.exit(2); }

const attempts = Number(process.env.LIVE_MAX_ATTEMPTS || 30);
const pause = Number(process.env.LIVE_SLEEP_SECONDS || 40) * 1000;
const manifestBytes = readFileSync(join(root, "manifest.json"));
const files = JSON.parse(manifestBytes.toString("utf8")).files || {};
const revisionMeta = settings.REVISION_META || "";
const revision = createHash("md5").update(manifestBytes).digest("hex");
const assets = Object.keys(files).filter((f) => f.startsWith("www/")).sort();
const sleep = (ms) => new Promise((done) => setTimeout(done, ms));
const get = async (url) => {
  const res = await fetch(url, { redirect: "follow", headers: { "user-agent": "ddl-uptime-smoke/1.0" }, signal: AbortSignal.timeout(45000) });
  return { status: res.status, body: Buffer.from(await res.arrayBuffer()) };
};

async function attempt() {
  const page = await get(`${base}/`);
  const html = page.body.toString("utf8");
  if (page.status >= 400) return `first page answered ${page.status}`;
  if (/startup error|application failed to start|application error|service unavailable/i.test(html)) return "the host is showing an error page";
  if (marker && !html.includes(marker)) return `first page does not contain ${marker}`;
  if (revisionMeta) {
    const tag = (html.match(/<meta\b[^>]*>/gi) || []).find((t) => new RegExp(`name=["']${revisionMeta}["']`, "i").test(t));
    const served = tag ? (tag.match(/content=["']([^"']*)["']/i) || [])[1] : null;
    if (!tag) return `first page has no <meta name="${revisionMeta}">`;
    if (served !== revision) return `the published app is revision ${served}, this commit is ${revision}`;
  }
  const stale = [];
  for (const f of assets) {
    const res = await get(`${base}/${f.slice(4).split("/").map(encodeURIComponent).join("/")}`);
    const sum = createHash("md5").update(res.body).digest("hex");
    if (res.status !== 200 || sum !== String(files[f].checksum).toLowerCase()) stale.push(f);
  }
  return stale.length ? `${stale.length} of ${assets.length} served files differ from this commit (first: ${stale[0]})` : "";
}

for (let i = 1; i <= attempts; i++) {
  let problem;
  try { problem = await attempt(); } catch (err) { problem = `request failed: ${err.message}`; }
  if (!problem) {
    console.log(`live ok: ${base} serves this commit's ${assets.length} www files and its title${revisionMeta ? `, revision ${revision}` : ""} (attempt ${i})`);
    process.exit(0);
  }
  console.log(`  wait: ${problem} (attempt ${i}/${attempts})`);
  if (i < attempts) await sleep(pause);
}
console.error(`The published app did not match this commit after ${attempts} attempts.`);
process.exit(1);
