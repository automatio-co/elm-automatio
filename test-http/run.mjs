// The compiled package in node, over real HTTP. Without arguments: against a stand-in server on this computer.
//   node run.mjs            the checks
//   node run.mjs live       one real question, key from AUTOMATIO_API_KEY
import { createServer } from "node:http";
import { createRequire } from "node:module";
import assert from "node:assert/strict";

const require = createRequire(import.meta.url);
globalThis.XMLHttpRequest = require("xhr2");
const warn = console.warn;
console.warn = () => {}; // "Compiled in DEV mode"
const { Elm } = require("./main.cjs");
console.warn = warn;
const ask = (flags) => new Promise((done) => Elm.Main.init({ flags: { server: null, key: null, ...flags } }).ports.out.subscribe(done));

if (process.argv[2] === "live") {
  console.log(JSON.stringify(await ask({ key: process.env.AUTOMATIO_API_KEY }), null, 1));
  process.exit();
}

const earth = { name: "Earth", moons: 1, distance: 1, years: 1 };
const cases = {
  "rows arrive, a gap is kept apart, two breaks do no harm": {
    looks: [{ status: "running", creditsSpent: 2 }, 503, "hang up", { status: "completed", creditsSpent: 21, result: JSON.stringify({ rows: [earth, { name: "Vulcan", moons: null }], sources: ["https://example.org/a"] }) }],
    want: { rows: [["Earth", 1, 1, 1]], incomplete: 1, sources: ["https://example.org/a"], credits: 21 },
  },
  "a failed task": { looks: [{ status: "failed" }], want: { error: "The task ended without an answer (failed)." } },
  "another form": { looks: [{ status: "completed", result: "Sorry." }], want: { error: "The answer has not the form that was asked for." } },
  "a question back": { looks: [{ status: "awaiting_input", result: null }], want: { error: "The language model asks something back. Answer it at automatio.ai." } },
  "an unknown key": { start: 401, want: { error: "automatio.ai does not know this API key." } },
  "no credits": { start: 402, want: { error: "No credits left." } },
  "a page instead of an answer": { start: "html", want: { error: "The server did not answer like automatio.ai." } },
};
let now;
const server = createServer(async (request, response) => {
  let body = "";
  for await (const part of request) body += part;
  const say = (status, value) => response.writeHead(status, { "Content-Type": "application/json" }).end(typeof value === "string" ? value : JSON.stringify(value));
  if (request.method === "POST") {
    now.goal = JSON.parse(body);
    now.headers = request.headers;
    assert.equal(request.url, "/api/automatio/agent");
    if (now.start === "html") return say(200, "<html>");
    return now.start ? say(now.start, { error: "No credits left" }) : say(200, { jobId: "a/b", status: "running" });
  }
  assert.equal(request.url, "/api/automatio/agent/a%2Fb");
  const look = now.looks.shift();
  if (look === "hang up") return request.socket.destroy();
  typeof look === "number" ? say(look, "") : say(200, { jobId: "a/b", ...look });
});
await new Promise((ready) => server.listen(0, "127.0.0.1", ready));
const address = `http://127.0.0.1:${server.address().port}/api/automatio`;
for (const [name, test] of Object.entries(cases)) {
  now = test;
  assert.deepEqual(await ask({ server: address }), test.want, name);
  assert.match(test.goal.idempotencyKey, /^elm-\d{13}-\d+$/);
  assert.match(test.goal.goal, /^All eight planets[^]*- "moons": whole number \(confirmed moons\)\n/);
  assert.equal(test.headers.authorization, undefined);
  console.log("ok", name);
}
server.close();
await new Promise((closed) => server.on("close", closed));
assert.deepEqual(await ask({ server: address }), { error: "automatio.ai could not be reached." });
console.log("ok no server");
process.exit();
