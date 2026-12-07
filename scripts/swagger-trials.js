// What Swagger UI sends when a reader presses "Try it out" and "Execute"
// on every operation of an OpenAPI file, typing nothing: one JSON line per
// operation on the standard output.
//
//     NODE_PATH=DIR/node_modules node scripts/swagger-trials.js ASSETS FILE.json
//
// ASSETS is the folder of swagger-ui-bundle.js and swagger-ui.css (warpy-server's
// data/swagger-ui, the version that its page serves); puppeteer must be under
// NODE_PATH. The file is served at /openapi.json beside a page made as
// warpy-server's is; every other request is recorded and answered 200 with an
// empty object.
//
// A line is {"method", "path", "sent": {"method", "target", "contentType",
// "body"}} when the page sent a request, {"method", "path", "invalid": [names]}
// when it refused to, marking the blank fields ("body" for the body), and
// {"method", "path", "nothing": true} when it did neither in ten seconds, as
// for a body taken from a file.
//
// The toy API's trials, which test/TrialSpec.hs holds trialRequests to, are
// observed again, after a change of Swagger UI or of the rules, with:
//
//     WARPY_TOY_FILE=$PWD/toy.json haskell-dev test Trial
//     NODE_PATH=... node scripts/swagger-trials.js ASSETS toy.json > test/data/toy-trials.jsonl
const http = require("http");
const fs = require("fs");
const path = require("path");
const puppeteer = require("puppeteer");

const [assets, file] = process.argv.slice(2);
const page = `<!DOCTYPE html><html><head><meta charset="utf-8">
<link rel="stylesheet" href="/swagger-ui.css"></head><body><div id="swagger-ui"></div>
<script src="/swagger-ui-bundle.js"></script><script>
window.ui = SwaggerUIBundle({url: "openapi.json", dom_id: "#swagger-ui", deepLinking: true,
  presets: [SwaggerUIBundle.presets.apis], layout: "BaseLayout"});
</script></body></html>`;

// the requests of the API, in order, and whoever waits for the next one
const sent = [];
let waiter = null;

const server = http.createServer((req, res) => {
  const fixed = {
    "/": ["text/html", () => page],
    "/openapi.json": ["application/json", () => fs.readFileSync(file)],
    "/swagger-ui-bundle.js": ["text/javascript", () => fs.readFileSync(path.join(assets, "swagger-ui-bundle.js"))],
    "/swagger-ui.css": ["text/css", () => fs.readFileSync(path.join(assets, "swagger-ui.css"))],
  }[req.url];
  if (fixed && req.method === "GET") {
    res.writeHead(200, { "content-type": fixed[0] });
    res.end(fixed[1]());
    return;
  }
  if (req.url === "/favicon.ico") {
    res.writeHead(404);
    res.end();
    return;
  }
  let body = "";
  req.on("data", (c) => (body += c));
  req.on("end", () => {
    const r = { method: req.method, target: req.url, contentType: req.headers["content-type"] || null, body };
    const h = Object.keys(req.headers).filter((k) => k.startsWith("x-"));
    if (h.length) r.headers = Object.fromEntries(h.map((k) => [k, req.headers[k]]));
    res.writeHead(200, { "content-type": "application/json" });
    res.end("{}");
    if (waiter) {
      const w = waiter;
      waiter = null;
      w(r);
    } else sent.push(r);
  });
});

function nextRequest() {
  return new Promise((resolve) => (sent.length ? resolve(sent.shift()) : (waiter = resolve)));
}

(async () => {
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  const base = `http://127.0.0.1:${server.address().port}`;
  const browser = await puppeteer.launch({ args: ["--no-sandbox"] });
  try {
    const tab = await browser.newPage();
    await tab.goto(base + "/", { waitUntil: "networkidle0" });
    await tab.waitForSelector(".opblock");
    const count = await tab.$$eval(".opblock", (xs) => xs.length);
    for (let i = 0; i < count; i++) {
      const op = (await tab.$$(".opblock"))[i];
      const method = await op.$eval(".opblock-summary-method", (e) => e.textContent.trim());
      const where = await op.$eval(".opblock-summary-path", (e) => e.getAttribute("data-path"));
      await (await op.$(".opblock-summary-control")).click();
      await op.waitForSelector(".try-out__btn");
      await (await op.$(".try-out__btn")).click();
      await op.waitForSelector(".execute");
      await (await op.$(".execute")).click();
      // either a request comes, or the page marks the blank inputs, or,
      // for a body that it takes from a file, does neither
      const refused = op
        .waitForSelector(".invalid, .validation-errors", { timeout: 0 })
        .then(async () => ({
          invalid: await op.$$eval(".invalid", (xs) =>
            xs.map((x) => {
              const name = (x.closest("tr") || x).querySelector(".parameter__name")?.textContent;
              return name ? name.replace(/\*.*$/s, "").trim() : "body";
            }),
          ),
        }));
      const got = nextRequest().then((r) => ({ sent: r }));
      const idle = new Promise((r) => setTimeout(() => r({ nothing: true }), 10000));
      const result = await Promise.race([refused, got, idle]);
      if (!result.sent) {
        // the request may not come: stop waiting for it
        waiter = null;
      }
      console.log(JSON.stringify({ method, path: where, ...result }));
      await (await op.$(".opblock-summary-control")).click();
    }
  } finally {
    await browser.close();
    server.close();
  }
})().catch((e) => {
  console.error(e);
  process.exit(1);
});
