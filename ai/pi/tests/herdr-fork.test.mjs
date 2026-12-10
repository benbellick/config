import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdtemp, readFile, readdir, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath, pathToFileURL } from "node:url";
import test from "node:test";
import { requestLabel, resultLabel } from "../../../herdr-app/mods/board-navigation/fork/protocol.js";

const packageRoot = process.env.PI_PACKAGE_ROOT ?? join(execFileSync("npm", ["root", "-g"], { encoding: "utf8" }).trim(), "@earendil-works/pi-coding-agent");
const { loadExtensions, createExtensionRuntime } = await import(pathToFileURL(join(packageRoot, "dist/core/extensions/loader.js")));
const { SessionManager } = await import(pathToFileURL(join(packageRoot, "dist/core/session-manager.js")));
const extensionPath = fileURLToPath(new URL("../extensions/herdr-fork.ts", import.meta.url));
const user = (manager, content) => manager.appendMessage({ role: "user", content, timestamp: Date.now() });
const assistant = manager => manager.appendMessage({ role: "assistant", content: [{ type: "text", text: "Reply" }], api: "openai-responses", provider: "openai", model: "test", usage: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, totalTokens: 0, cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, total: 0 } }, stopReason: "stop", timestamp: Date.now() });

async function fixture(t, options = {}) {
  const directory = await mkdtemp(join(tmpdir(), "pi-herdr-fork-"));
  const stateFile = join(directory, "hc-state.json");
  const environment = { PATH: process.env.PATH, HC_TERMINAL_ID: process.env.HC_TERMINAL_ID, HC_FORK_TEST_STATE: process.env.HC_FORK_TEST_STATE };
  t.after(async () => {
    for (const [key, value] of Object.entries(environment)) {
      if (value === undefined) delete process.env[key]; else process.env[key] = value;
    }
    await rm(directory, { recursive: true, force: true });
  });
  process.env.PATH = `${directory}:${process.env.PATH}`;
  process.env.HC_TERMINAL_ID = "fixture-terminal";
  process.env.HC_FORK_TEST_STATE = stateFile;
  await writeFile(stateFile, JSON.stringify({ labels: { "herdr.space": "fixture-space", "herdr.tab": "fixture-tab" }, history: [], ...options }));
  await writeFile(join(directory, "hc"), `#!${process.execPath}
const fs = require("node:fs");
const file = process.env.HC_FORK_TEST_STATE;
const state = JSON.parse(fs.readFileSync(file, "utf8"));
const [command, terminal, ...labels] = process.argv.slice(2);
if (terminal !== "fixture-terminal") throw new Error("Wrong source terminal");
if (command === "label") {
  if (state.failLabel) { console.error("Core connection lost"); process.exit(1); }
  for (const item of labels) {
    const at = item.indexOf("="), key = item.slice(0, at), value = item.slice(at + 1);
    if (value) state.labels[key] = value; else delete state.labels[key];
    if (key === ${JSON.stringify(requestLabel)} && value) state.history.push(JSON.parse(value));
  }
  const request = JSON.parse(state.labels[${JSON.stringify(requestLabel)}] || "null");
  if (request && !state.hold) state.labels[${JSON.stringify(resultLabel)}] = JSON.stringify({ version: 1, id: request.id, status: state.error ? "error" : "opened", message: state.error });
  fs.writeFileSync(file, JSON.stringify(state));
} else if (command !== "get") throw new Error("Unexpected core command");
console.log(JSON.stringify({ state: "live", labels: state.labels }));
`, { mode: 0o755 });
  const manager = SessionManager.create(directory, directory);
  user(manager, "First prompt"); assistant(manager);
  const runtime = createExtensionRuntime();
  const loaded = await loadExtensions([extensionPath], directory, undefined, runtime);
  assert.deepEqual(loaded.errors, []);
  const extension = loaded.extensions[0];
  const notifications = [];
  const ctx = { mode: "tui", cwd: directory, sessionManager: manager, isIdle: () => true, hasPendingMessages: () => false,
    ui: { notify: (...args) => notifications.push(args) } };
  return { directory, manager, ctx, notifications, extension,
    state: async () => JSON.parse(await readFile(stateFile, "utf8")),
    fork: (args = "") => extension.commands.get("herdr-fork").handler(args, ctx),
  };
}

test("herdr-fork snapshots only the active branch with a new ID, leaving the original history and files unchanged", async t => {
  const f = await fixture(t);
  f.manager.appendCustomEntry("ben.saved-links", { links: [{ name: "Example", url: "https://example.com" }] });
  const selectedLeaf = f.manager.getLeafId();
  user(f.manager, "Abandoned prompt"); assistant(f.manager);
  f.manager.branch(selectedLeaf);
  const sourceFile = f.manager.getSessionFile();
  const before = await readFile(sourceFile, "utf8");
  const projectFile = join(f.directory, "project.txt");
  await writeFile(projectFile, "shared working files\n");
  await f.fork();
  const state = await f.state();
  assert.equal(state.history.length, 1);
  const request = state.history[0];
  const fork = SessionManager.open(request.forkFile);
  assert.notEqual(fork.getSessionId(), f.manager.getSessionId());
  assert.equal(fork.getSessionId(), request.forkSessionId);
  assert.equal(fork.getHeader().parentSession, sourceFile);
  assert.equal(fork.getCwd(), f.ctx.cwd);
  assert.equal(fork.getSessionName(), "Pi (fork)");
  assert.deepEqual(fork.getBranch().filter(entry => entry.type === "message" && entry.message.role === "user").map(entry => entry.message.content), ["First prompt"]);
  assert.ok(fork.getBranch().some(entry => entry.customType === "ben.saved-links"));
  assert.equal(f.manager.getSessionFile(), sourceFile);
  assert.equal(f.manager.getLeafId(), selectedLeaf);
  assert.equal(await readFile(sourceFile, "utf8"), before);
  assert.equal(await readFile(projectFile, "utf8"), "shared working files\n");
  assert.equal(state.labels[requestLabel], undefined);
  assert.equal(state.labels[resultLabel], undefined);
  assert.match(f.notifications.at(-1)[0], /Fork opened/);
});

test("unsupported modes, busy sessions, queued prompts, missing core context, and arguments create no fork", async t => {
  const f = await fixture(t);
  const before = (await readdir(f.directory)).sort();
  f.ctx.mode = "json"; await f.fork();
  f.ctx.mode = "tui"; f.ctx.isIdle = () => false; await f.fork();
  f.ctx.isIdle = () => true; f.ctx.hasPendingMessages = () => true; await f.fork();
  f.ctx.hasPendingMessages = () => false; await f.fork("extra");
  const saved = f.ctx.sessionManager;
  f.ctx.sessionManager = SessionManager.inMemory(f.directory); await f.fork();
  f.ctx.sessionManager = saved;
  delete process.env.HC_TERMINAL_ID; await f.fork();
  assert.deepEqual((await readdir(f.directory)).sort(), before);
  assert.deepEqual((await f.state()).history, []);
});

test("a continued session forks in its current directory without rewriting the original header", async t => {
  const f = await fixture(t);
  const before = await readFile(f.manager.getSessionFile(), "utf8");
  f.ctx.cwd = tmpdir();
  await f.fork();
  const request = (await f.state()).history[0];
  assert.equal(SessionManager.open(request.forkFile).getCwd(), tmpdir());
  assert.equal(await readFile(f.manager.getSessionFile(), "utf8"), before);
});

test("plain herdr-core terminals outside an app-managed pane are rejected before a snapshot", async t => {
  const f = await fixture(t, { labels: {} });
  await f.fork();
  assert.match(f.notifications.at(-1)[0], /Herdr-managed pane/);
  assert.deepEqual((await f.state()).history, []);
  assert.equal((await readdir(f.directory)).filter(file => file.endsWith(".jsonl")).length, 1);
});

test("a reported failure clears the request and does not resend or delete the saved fork", async t => {
  const f = await fixture(t, { error: "The source machine disconnected" });
  await f.fork();
  const state = await f.state();
  assert.match(f.notifications.at(-1)[0], /source machine disconnected/);
  assert.equal(state.history.length, 1);
  assert.equal(state.labels[requestLabel], undefined);
  assert.ok(await readFile(state.history[0].forkFile, "utf8"));
});

test("overlapping fork commands create only one saved conversation and request", async t => {
  const f = await fixture(t);
  const first = f.fork();
  await f.fork();
  await first;
  assert.ok(f.notifications.some(([text]) => /already pending/.test(text)));
  assert.equal((await f.state()).history.length, 1);
});

test("switching sessions cancels a pending request and waits for its label cleanup", async t => {
  const f = await fixture(t, { hold: true });
  const pending = f.fork();
  for (let i = 0; i < 100 && !(await f.state()).history.length; i++) await delay(20);
  assert.equal((await f.state()).history.length, 1);
  for (const handler of f.extension.handlers.get("session_shutdown")) await handler({}, f.ctx);
  await pending;
  assert.equal((await f.state()).labels[requestLabel], undefined);
  assert.equal(f.notifications.some(([text]) => /Could not fork/.test(text)), false);
});
