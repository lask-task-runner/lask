// Capture the video, lask.html, frame by frame, and encode it.
//
//   npm ci
//   node render.mjs serve              # play it at http://localhost:8321/lask.html (?t=20 starts there)
//   node render.mjs stills 1,5,10      # PNG stills at those seconds, in stills/
//   node render.mjs all                # both of the below, from one capture
//   node render.mjs site               # out/lask.mp4 and .jpg, or into $SITE_MEDIA (1280x720, 30 fps)
//   node render.mjs readme             # ../lask.webp (960x540, 15 fps)
//
// Each frame is drawn by window.render(t) from t alone, so the result does
// not depend on how fast this machine captures, and several browsers share
// the frames ($JOBS, 6). Needs Google Chrome, ffmpeg and img2webp.
import puppeteer from "puppeteer-core";
import { execFile } from "node:child_process";
import fs from "node:fs";
import http from "node:http";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";

const here = path.dirname(fileURLToPath(import.meta.url));
const CHROME = process.env.CHROME || "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const JOBS = Number(process.env.JOBS || 6), FPS = 30;
const [mode = "stills", arg = "1,5,10"] = process.argv.slice(2);

// modules are not loaded from file://, so the page is served, to this machine only
const TYPES = { ".html": "text/html", ".js": "text/javascript" };
const server = http.createServer((q, r) => {
  const f = path.join(here, path.normalize(decodeURIComponent(new URL(q.url, "http://x").pathname)));
  if (!f.startsWith(here + path.sep) || !fs.existsSync(f) || !fs.statSync(f).isFile()) return r.writeHead(404).end();
  r.writeHead(200, { "content-type": TYPES[path.extname(f)] || "application/octet-stream" }).end(fs.readFileSync(f));
});
await new Promise(ok => server.listen(mode === "serve" ? 8321 : 0, "127.0.0.1", ok));
const URL_ = `http://127.0.0.1:${server.address().port}/lask.html`;

async function open() {
  const browser = await puppeteer.launch({ executablePath: CHROME, headless: "new", args: ["--force-device-scale-factor=1", "--hide-scrollbars", "--use-angle=" + (process.platform === "darwin" ? "metal" : "default"), "--ignore-gpu-blocklist"] });
  const page = await browser.newPage();
  page.on("pageerror", e => console.error(String(e)));
  page.on("console", m => { if (["error", "warn"].includes(m.type())) console.error(m.text()); });
  await page.setViewport({ width: 1280, height: 720, deviceScaleFactor: 1 });
  await page.goto(URL_);
  await page.waitForFunction("window.READY", { timeout: 30000 });
  return { browser, page };
}
async function capture(times, out, name) {
  fs.rmSync(out, { recursive: true, force: true });
  fs.mkdirSync(out, { recursive: true });
  let next = 0;
  await Promise.all([...Array(Math.min(JOBS, times.length))].map(async () => {
    const { browser, page } = await open();
    for (let i; (i = next++) < times.length;) {
      await page.evaluate(t => window.render(t), times[i]);
      await page.screenshot({ path: path.join(out, name(i, times[i])) });
      if (i % 200 === 0) process.stderr.write(`${i}/${times.length}\n`);
    }
    await browser.close();
  }));
}
const run = (cmd, ...args) => promisify(execFile)(cmd, args.flat(), { maxBuffer: 1 << 26 });
const frames = path.join(here, "frames");
const frame = i => `f_${String(i).padStart(5, "0")}.png`;

async function site(poster) {
  const dest = process.env.SITE_MEDIA || path.join(here, "out");
  fs.mkdirSync(dest, { recursive: true });
  await run("ffmpeg", "-y", "-loglevel", "error", "-framerate", String(FPS), "-i", path.join(frames, "f_%05d.png"),
    "-c:v", "libx264", "-preset", "slow", "-crf", "22", "-pix_fmt", "yuv420p", "-movflags", "+faststart", path.join(dest, "lask.mp4"));
  await run("ffmpeg", "-y", "-loglevel", "error", "-i", path.join(frames, frame(Math.round(poster * FPS))), "-q:v", "3", path.join(dest, "lask.jpg"));
}
async function readme() {
  const small = path.join(frames, "small");
  fs.mkdirSync(small);
  await run("ffmpeg", "-y", "-loglevel", "error", "-framerate", String(FPS), "-i", path.join(frames, "f_%05d.png"),
    "-vf", "fps=15,scale=960:540:flags=lanczos", path.join(small, "s_%05d.png"));
  await run("img2webp", "-loop", "0", "-kmin", "30", "-kmax", "90", "-lossy", "-q", "70", "-m", "4", "-d", "67",
    fs.readdirSync(small).sort().map(f => path.join(small, f)), "-o", path.join(here, "..", "lask.webp"));
}

if (mode === "serve") {
  console.log(URL_);
} else {
  if (mode === "stills") {
    await capture(arg.split(",").map(Number), path.join(here, "stills"), (i, t) => `t_${t}.png`);
  } else {
    const { browser, page } = await open();
    const [dur, poster] = await page.evaluate(() => [window.DURATION, window.POSTER]);
    await browser.close();
    await capture([...Array(Math.round(dur * FPS)).keys()].map(i => i / FPS), frames, frame);
    await Promise.all([mode !== "readme" && site(poster), mode !== "site" && readme()]);
  }
  process.exit(0);   // an idle connection would keep the server, and this, alive
}
