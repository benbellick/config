import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import vm from "node:vm";
import { test } from "node:test";
import { claimScript, openFork } from "../mods/board-navigation/fork/bridge.js";
import { parseForkRequest, parseForkResult, requestLabel, resultLabel, requestLifetime } from "../mods/board-navigation/fork/protocol.js";

const execute = promisify(execFile);
const makeRequest = () => ({ version: 1, id: "12345678-1234-1234-1234-123456789abc", createdAt: Date.now(), sourcePid: 123,
  sourceSessionId: "original", sourceFile: "/sessions/original.jsonl", forkSessionId: "forked", forkFile: "/sessions/forked.jsonl", cwd: "/work/project with spaces", nodeExecutable: "/usr/bin/node", loginShell: "/usr/bin/zsh" });
const response = value => ({ code: 0, stdout: JSON.stringify(value), stderr: "" });

function fixture(machine = null) {
  const prefix = machine ? `${machine}/` : "";
  const request = makeRequest(), raw = JSON.stringify(request), calls = [];
  const terminal = { address: `${prefix}t1`, state: "live", labels: { [requestLabel]: raw } };
  const pane = { pane: `${prefix}p1`, terminal: terminal.address, tab: `${prefix}tab1` };
  const space = { machine, tabs: [{ id: pane.tab }] };
  const state = { pid: request.sourcePid, claim: true, afterClaim() {}, splitError: null, reports: [] };
  const api = {
    appHome: () => "/local/app home", terminals: () => [terminal], panes: () => [pane], spaces: () => [space],
    exec: async (command, args, options) => {
      calls.push({ command, args, options });
      if (command === "hc") {
        assert.equal(options.on, null);
        assert.equal(args[1], terminal.address);
        if (args[0] === "get") return response({ state: "live", foreground: { pid: state.pid }, labels: terminal.labels });
        assert.equal(args[0], "label");
        assert.ok(args[2].startsWith(`${resultLabel}=`));
        state.reports.push(JSON.parse(args[2].slice(resultLabel.length + 1)));
        return response({});
      }
      if (command === request.nodeExecutable) {
        assert.equal(options.on, machine);
        assert.equal(args[1], claimScript);
        state.afterClaim();
        return response({ claimed: state.claim });
      }
      assert.equal(command, "env");
      assert.equal(options.on, null, "The app command always runs on the Mac");
      assert.deepEqual(args.slice(0, 4), ["HERDR_APP_HOME=/local/app home", "herdr-app", "do", "pane.split"]);
      assert.equal(JSON.parse(args[4]).pane, pane.pane);
      if (state.splitError) throw new Error(state.splitError);
      return response({ pane: `${prefix}p2`, terminal: `${prefix}t2` });
    },
  };
  return { request, raw, address: terminal.address, terminal, pane, space, state, api, calls };
}

test("fork protocol rejects malformed, expired, future, unsafe, and incompatible requests", () => {
  const request = makeRequest();
  assert.deepEqual(parseForkRequest(JSON.stringify(request)), request);
  for (const changes of [{ version: 2 }, { sourcePid: 0 }, { sourceFile: "relative.jsonl" }, { cwd: "/bad\npath" },
    { forkSessionId: request.sourceSessionId }, { forkFile: request.sourceFile }, { id: "bad" }, { loginShell: "/usr/bin/fish" }, { nodeExecutable: "/usr/bin/other" },
    { createdAt: Date.now() - requestLifetime - 1 }, { createdAt: Date.now() + 60000 }]) {
    assert.equal(parseForkRequest(JSON.stringify({ ...request, ...changes })), null);
  }
  assert.equal(parseForkRequest("invalid"), null);
  assert.equal(parseForkResult(JSON.stringify({ version: 1, id: "other", status: "opened" }), request.id), null);
  assert.equal(parseForkResult(JSON.stringify({ version: 1, id: request.id, status: "opened" }), request.id).status, "opened");
});

for (const machine of [null, "workspace-benbellick"]) {
  test(`fork routing preserves the exact ${machine || "local"} source pane and passes paths as arguments`, async () => {
    const f = fixture(machine);
    const opened = await openFork(f.address, f.raw, f.api);
    const split = JSON.parse(f.calls.find(call => call.command === "env").args[4]);
    assert.equal(split.direction, "right");
    assert.deepEqual(split.argv, [f.request.loginShell, "-lic", 'cd "$1" && exec pi --session "$2"', "herdr-fork", f.request.cwd, f.request.forkFile]);
    assert.equal(f.state.reports[0].id, f.request.id);
    assert.equal(f.state.reports[0].status, "opened");
    assert.equal(f.state.reports[0].pane, opened.pane);
  });
}

test("a claimed request cannot open a second pane after a mod reload or on another screen", async () => {
  const f = fixture(); f.state.claim = false;
  assert.equal(await openFork(f.address, f.raw, f.api), null);
  assert.equal(f.calls.some(call => call.command === "env"), false);
  assert.deepEqual(f.state.reports, []);
});

test("process replacement, missing panes, changed requests, and machine mismatches cannot launch a fork", async () => {
  for (const change of [f => { f.state.pid++; }, f => { f.pane.terminal = "different"; },
    f => { f.terminal.labels[requestLabel] = "{}"; }, f => { f.space.machine = "other-workspace"; },
    f => { f.api.panes = () => [f.pane, { ...f.pane, pane: "duplicate-pane" }]; }]) {
    const f = fixture(); change(f);
    await assert.rejects(openFork(f.address, f.raw, f.api));
    assert.equal(f.calls.some(call => call.command === "env"), false);
  }
});

test("identity is checked again after claiming and failed launches are never retried", async () => {
  const changed = fixture(); changed.state.afterClaim = () => { changed.state.pid++; };
  await assert.rejects(openFork(changed.address, changed.raw, changed.api), /source Pi process/);
  assert.equal(changed.calls.some(call => call.command === "env"), false);
  const cancelled = fixture(); cancelled.state.afterClaim = () => { cancelled.terminal.labels[requestLabel] = "{}"; };
  await assert.rejects(openFork(cancelled.address, cancelled.raw, cancelled.api));
  assert.deepEqual(cancelled.state.reports, [], "A cancelled request cannot overwrite a newer result");
  const failed = fixture(); failed.state.splitError = "The machine disconnected";
  await assert.rejects(openFork(failed.address, failed.raw, failed.api), /disconnected/);
  assert.equal(failed.calls.filter(call => call.command === "env").length, 1);
  assert.equal(failed.state.reports.at(-1).status, "error");
});

test("the real source-side claim is atomic and verifies session identity and the working directory", async () => {
  const directory = await mkdtemp(join(tmpdir(), "herdr-fork-"));
  try {
    const request = { ...makeRequest(), sourceFile: join(directory, "source.jsonl"), forkFile: join(directory, "fork.jsonl"), cwd: directory };
    const source = JSON.stringify({ type: "session", id: request.sourceSessionId, cwd: directory }) + "\n";
    await writeFile(request.sourceFile, source);
    await writeFile(request.forkFile, JSON.stringify({ type: "session", id: request.forkSessionId, parentSession: request.sourceFile, cwd: directory }) + "\n");
    const claims = await Promise.all([1, 2].map(() => execute(process.execPath, ["-e", claimScript, JSON.stringify(request)])));
    assert.deepEqual(claims.map(result => JSON.parse(result.stdout).claimed).sort(), [false, true]);
    assert.equal(await readFile(request.sourceFile, "utf8"), source);
    await assert.rejects(execute(process.execPath, ["-e", claimScript, JSON.stringify({ ...request, forkSessionId: "other" })]), /no longer matches/);
  } finally { await rm(directory, { recursive: true, force: true }); }
});

test("the bridge consumes each visible request once and check mode starts no work", async () => {
  const source = (await readFile(new URL("../mods/board-navigation/fork/watcher.js", import.meta.url), "utf8"))
    .replace(/^import .+;\n/gm, "").replace("export function watchForkRequests", "function watchForkRequests") + "\nwatchForkRequests;";
  const f = fixture(); const jobs = [], focused = []; let checks = false, opened = 0;
  const watch = vm.runInNewContext(source, {
    checking: () => checks, terminals: f.api.terminals, panes: f.api.panes, spaces: f.api.spaces,
    exec: f.api.exec, appHome: f.api.appHome, parseForkRequest, requestLabel,
    openFork: async () => { opened++; return { pane: "new-pane" }; },
    shared: () => "taskwarrior-board", run: command => focused.push(command), notify: () => assert.fail("Unexpected notification"),
  });
  const seen = new Set();
  const cx = { spawn: callback => jobs.push(callback()) };
  watch(seen, cx); watch(seen, cx); await Promise.all(jobs);
  assert.equal(opened, 1);
  assert.deepEqual(focused, ["layout.switch", "pane.focus"]);
  checks = true; watch(new Set(), { spawn: () => assert.fail("Started work during check") });
});
