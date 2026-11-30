// Headless check of the built site (public/): serves it on 127.0.0.1, drives
// Chrome through puppeteer-core, and stops the server when done.
//
// - the wall: every card is there; thumbnails draw as they come into view;
// - creature pages, on both hierarchies: one mark per node, no errors;
// - a morph: the same elements before, during and after, and moving;
// - breeding and editing a recipe land on another creature;
// - clicking a card far down the wall opens the creature at the top of the
//   page, with nothing of the wall left behind;
// - previous / all / next, and the arrow keys, step between creatures;
// - Save SVG and Save PNG write files; Drift moves on by itself.
//
// It fails on any console error, page error or missing resource, and saves
// screenshots to docs/screenshots/ (SCREENSHOTS=no to skip).
//
// CHROME: the browser's executable, if not at the macOS default.
// PUPPETEER_FROM: a directory whose node_modules holds puppeteer-core
// (default: $HOME).
import { createServer } from "node:http";
import { createRequire } from "node:module";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, extname, join, normalize } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const port = Number(process.argv[2] || 4315);
const SAVE = process.env.SCREENSHOTS !== "no";
const CHROME = process.env.CHROME || "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const require = createRequire(join(process.env.PUPPETEER_FROM || process.env.HOME, "node_modules/"));
const puppeteer = require("puppeteer-core");
const publicDirectory = join(here, "public");
const shots = join(here, "docs", "screenshots");
if (!existsSync(join(publicDirectory, "bundle.js"))) { console.error("public/bundle.js is missing: run `make bundle` first"); process.exit(2); }
if (SAVE) mkdirSync(shots, { recursive: true });

let failures = 0, passes = 0;
const expect = (holds, words) => { if (holds) { passes++; console.log(`  pass  ${words}`); } else { failures++; console.log(`  FAIL  ${words}`); } };
const types = { ".html": "text/html", ".js": "text/javascript", ".css": "text/css" };
const server = createServer((request, response) => {
  let path = normalize(join(publicDirectory, decodeURIComponent(request.url.split("?")[0])));
  if (!path.startsWith(publicDirectory)) { response.writeHead(403); response.end(); return; }
  if (path.endsWith("/")) path = join(path, "index.html");
  if (!existsSync(path)) { response.writeHead(404); response.end(); return; }
  response.writeHead(200, { "content-type": types[extname(path)] || "application/octet-stream" });
  response.end(readFileSync(path));
}).listen(port, "127.0.0.1");

const pause = (ms) => new Promise((r) => setTimeout(r, ms));
const browser = await puppeteer.launch({ executablePath: CHROME, headless: "new" });
const page = await browser.newPage();
await page.setViewport({ width: 1440, height: 1000 });
const problems = [];
page.on("console", (m) => { if (m.type() === "error") problems.push(m.text()); });
page.on("pageerror", (e) => problems.push(e.message));
page.on("response", (r) => { if (r.status() >= 400 && !r.url().endsWith("favicon.ico")) problems.push(`${r.status()} ${r.url()}`); });
const base = `http://127.0.0.1:${port}/`;
const shot = async (name) => { if (SAVE) await page.screenshot({ path: join(shots, name + ".png") }); };
const marks = () => page.evaluate(() => document.querySelectorAll("#creature path.chimera-mark").length);
const links = () => page.evaluate(() => document.querySelectorAll("#creature path.chimera-link").length);
const go = async (hash) => { await page.evaluate((h) => { location.hash = h; }, hash); await pause(1300); };

try {
  console.log("the wall");
  await page.goto(base, { waitUntil: "networkidle0" });
  await pause(800);
  const cards = await page.evaluate(() => document.querySelectorAll(".card").length);
  // Seventeen forms: each pure, every pair at two seam depths, every triple.
  const forms = 17, wallSize = forms + 2 * forms * (forms - 1) + forms * (forms - 1) * (forms - 1);
  expect(cards === wallSize, `${cards} cards (${wallSize} expected)`);
  const specimens = await page.evaluate(() => document.querySelectorAll("#hero .hero-specimen").length);
  const cladeMarks = await page.evaluate(() => document.querySelector("#hero svg svg").querySelectorAll("path.chimera-mark").length);
  expect(specimens === 8 && cladeMarks === 1 + forms + forms * forms, `the hero: a cladogram of ${cladeMarks} nodes and ${specimens} specimens`);
  const drawnTop = await page.evaluate(() => document.querySelectorAll(".thumb svg").length);
  expect(drawnTop > 0 && drawnTop < 200, `${drawnTop} thumbnails drawn near the top, not all ${cards}`);
  await shot("wall");
  await page.evaluate(() => window.scrollTo(0, document.body.scrollHeight));
  await pause(1200);
  const lastDrawn = await page.evaluate(() => { const thumbs = document.querySelectorAll(".thumb"); return !!thumbs[thumbs.length - 1].querySelector("svg"); });
  expect(lastDrawn, "scrolled to the end, the last thumbnail is drawn");
  const stillTop = await page.evaluate(() => !!document.querySelector("#thumb-0 svg"));
  expect(!stillTop, "far out of view, the first thumbnail is let go");

  console.log("the hero opens its specimens");
  await page.evaluate(() => window.scrollTo(0, 0));
  await page.click(".hero-specimen");
  await pause(1300);
  const opened = await page.evaluate(() => location.hash);
  expect(opened.startsWith("#/c/") && (await marks()) === 252, `a specimen opens its page: ${opened}`);

  console.log("creature pages");
  const sample = ["tree", "pack:1/tree:1/icicle", "tree:1/sunburst", "sunburst:2/treemap", "necklace:1/bars", "fan:1/outline:1/radial", "mosaic:2/necklace", "radial:3/pack",
    "flower", "spiral:1/flower", "dendrogram:2/onion", "cabinet:1/sunburst", "espalier:1/spiral", "onion:1/treemap"];
  for (const slug of sample) {
    await go(`/c/${slug}`);
    expect((await marks()) === 252 && (await links()) === 251, `${slug}: 252 marks and 251 links on flare`);
  }
  await shot("creature");
  await page.evaluate(() => [...document.querySelectorAll(".datasets button")][1].click());
  await pause(800);
  const librariesMarks = await marks();
  expect(librariesMarks === 323, `the libraries: ${librariesMarks} marks (323 expected)`);
  await shot("creature-libraries");
  await page.evaluate(() => [...document.querySelectorAll(".datasets button")][0].click());
  await pause(800);

  console.log("a morph");
  await go("/c/tree:1/sunburst");
  const before = await page.evaluate(() => [...document.querySelectorAll("#creature path.chimera-mark")].slice(0, 40).map((p) => p.getAttribute("d")));
  await page.evaluate(() => { location.hash = "/c/pack:1/treemap"; });
  await pause(430);
  const during = await page.evaluate(() => [...document.querySelectorAll("#creature path.chimera-mark")].slice(0, 40).map((p) => p.getAttribute("d")));
  const duringCount = await marks();
  await shot("morph");
  await pause(1200);
  const after = await page.evaluate(() => [...document.querySelectorAll("#creature path.chimera-mark")].slice(0, 40).map((p) => p.getAttribute("d")));
  expect(duringCount === 252 && (await marks()) === 252, "the same 252 marks before, during and after");
  const moving = during.filter((d, i) => d !== before[i] && d !== after[i]).length;
  expect(moving > 20, `mid-morph, ${moving} of 40 marks are between their two places`);

  console.log("breeding and editing");
  const hashBefore = await page.evaluate(() => location.hash);
  await page.click("button.breed");
  await pause(1300);
  const bred = await page.evaluate(() => location.hash);
  expect(bred.startsWith("#/c/") && bred !== hashBefore && (await marks()) === 252, `bred: ${bred}`);
  const current = await page.$eval(".band--rest select", (s) => s.value);
  const wanted = current === "necklace" ? "bars" : "necklace";
  await page.select(".band--rest select", wanted);
  await pause(1300);
  const edited = await page.evaluate(() => location.hash);
  expect(edited !== bred && edited.endsWith("/" + wanted), `edited the bottom form from ${current} to ${wanted}: ${edited}`);

  console.log("clicking through from far down the wall");
  await page.goto(base, { waitUntil: "networkidle0" });
  await pause(800);
  await page.evaluate(() => window.scrollTo(0, 3000));
  await pause(800);
  await page.evaluate(() => [...document.querySelectorAll(".card")].find((c) => c.getBoundingClientRect().top > 100).click());
  await pause(1300);
  const landed = await page.evaluate(() => ({ y: window.scrollY, hero: document.querySelectorAll(".hero, #hero").length, thumbs: document.querySelectorAll(".thumb").length }));
  expect(landed.y === 0 && landed.hero === 0 && landed.thumbs === 0 && (await marks()) === 252, `the creature opens at the top, with no hero or thumbnails left behind (${JSON.stringify(landed)})`);

  console.log("previous, all, next, and the keys");
  const at = await page.evaluate(() => location.hash);
  const nameHere = await page.evaluate(() => ({ icons: document.querySelectorAll(".creature-head .rebus svg path").length, alias: document.querySelector(".rebus-name .alias")?.textContent }));
  expect(nameHere.icons === 3 && /^[a-z]+-[a-z]+-[a-z]+$/.test(nameHere.alias || ""), `the creature wears a three-icon rebus (${nameHere.alias})`);
  await page.click(".creature-nav .nav-step:last-child");
  await pause(1300);
  const nexted = await page.evaluate(() => location.hash);
  await page.click(".creature-nav .nav-step:first-child");
  await pause(1300);
  expect(nexted !== at && (await page.evaluate(() => location.hash)) === at, "next, then previous, comes back");
  expect((await page.evaluate(() => document.querySelector(".rebus-name .alias")?.textContent)) === nameHere.alias, "and comes back to its own name");
  await page.keyboard.press("ArrowRight");
  await pause(1300);
  expect((await page.evaluate(() => location.hash)) === nexted, "→ steps to the next creature");
  await page.keyboard.press("ArrowLeft");
  await pause(1300);
  expect((await page.evaluate(() => location.hash)) === at, "← steps back");

  console.log("saving");
  const downloads = mkdtempSync(join(tmpdir(), "chimerae-"));
  const session = await page.createCDPSession();
  await session.send("Browser.setDownloadBehavior", { behavior: "allow", downloadPath: downloads });
  for (const [label, extension, starts] of [["Save SVG", ".svg", "<svg"], ["Save PNG", ".png", "\x89PNG"]]) {
    await page.evaluate((l) => [...document.querySelectorAll(".steps button")].find((b) => b.textContent === l).click(), label);
    await pause(1500);
    const file = readdirSync(downloads).find((f) => f.endsWith(extension));
    const head = file ? readFileSync(join(downloads, file)).subarray(0, 4).toString("latin1") : "";
    expect(file && head.startsWith(starts), `${label}: ${file || "nothing saved"}`);
  }

  console.log("drifting");
  const beforeDrift = await page.evaluate(() => location.hash);
  await page.evaluate(() => [...document.querySelectorAll(".steps button")].find((b) => b.textContent === "Drift").click());
  await pause(5200);
  const drifted = await page.evaluate(() => location.hash);
  await page.evaluate(() => [...document.querySelectorAll(".steps button")].find((b) => b.textContent === "Stop drifting").click());
  await pause(500);
  expect(drifted !== beforeDrift && drifted.startsWith("#/c/"), `Drift moved on by itself: ${drifted}`);
} catch (error) {
  failures++;
  console.log("  FAIL  " + error.message);
}
expect(problems.length === 0, `no console errors, page errors or missing resources${problems.length ? ": " + problems.slice(0, 5).join("; ") : ""}`);
await browser.close();
server.close();
console.log(`\n${passes} passed, ${failures} failed`);
process.exit(failures ? 1 : 0);
