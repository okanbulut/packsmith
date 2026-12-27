// Renders pkgdown/assets/smith.js as a square video, for example for LinkedIn.
// Build the website first (the fonts come from there), then run
//   node data-raw/animation/make-clip.js packsmith.mp4
// Needs Playwright with Chromium, and ffmpeg.
const {chromium} = require("playwright"), {execFileSync} = require("child_process");
const fs = require("fs"), os = require("os"), path = require("path");
const root = path.resolve(__dirname, "../.."), out = process.argv[2] || "packsmith.mp4";
const FPS = 30, SECONDS = 16, WORKERS = 4;
(async () => {
  const frames = fs.mkdtempSync(path.join(os.tmpdir(), "clip-"));
  const page = path.join(frames, "stage.html");
  const fonts = fs.readdirSync(path.join(root, "site/deps")).map(d => path.join(root, "site/deps", d, "font.css")).filter(fs.existsSync);
  fs.writeFileSync(page, `<!DOCTYPE html><meta charset="utf-8">${fonts.map(f => `<link rel="stylesheet" href="${f}">`).join("")}
    <style>body{margin:0}svg{display:block}</style><svg width="1080" height="1080"></svg><script src="${root}/pkgdown/assets/smith.js"></script>`);
  const browser = await chromium.launch();
  await Promise.all(Array.from({length: WORKERS}, async (_, w) => {
    const tab = await browser.newPage({viewport: {width: 1080, height: 1080}});
    await tab.goto("file://" + page);
    await tab.evaluate(() => Promise.all(["700 40px Podkova", "600 40px Commissioner", "400 40px 'Fira Mono'"].map(f => document.fonts.load(f))));
    for (let i = w; i < FPS * SECONDS; i += WORKERS) {
      await tab.evaluate(t => { document.querySelector("svg").innerHTML = packsmithScene(t, true); }, i / FPS);
      await tab.screenshot({path: path.join(frames, String(i).padStart(4, "0") + ".png")});
    }
  }));
  await browser.close();
  execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-framerate", FPS, "-i", path.join(frames, "%04d.png"),
    "-vf", "scale=out_color_matrix=bt709:out_range=tv,format=yuv420p", "-c:v", "libx264", "-crf", "16", "-preset", "slow", "-tune", "animation",
    "-colorspace", "bt709", "-color_primaries", "bt709", "-color_trc", "bt709", "-movflags", "+faststart", out]);
  fs.rmSync(frames, {recursive: true});
})();
