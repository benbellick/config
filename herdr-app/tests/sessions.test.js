import assert from "node:assert/strict";
import { test } from "node:test";
import { mkdtemp, writeFile, symlink, rm } from "node:fs/promises";
import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { sessionLabel, parseSessionLinks, serializeSessionLinks, terminalSession, findSessionTerminal, createSessionOpener } from "../mods/taskwarrior-board/sessions.js";
import { readPiSession } from "../mods/taskwarrior-board/read-session.mjs";
import herdrSessionLink from "../../ai/pi/extensions/herdr-session-link.ts";

const session = { agent: "pi", id: "saved-conversation", file: "/project/saved conversation.jsonl", cwd: "/project", machine: null, name: 'Board "implementation"' };
const terminal = {
  address: "t1", state: "live", report: { app: "pi" }, foreground: { pid: 123 },
  labels: { [sessionLabel]: JSON.stringify({ session, pid: 123 }) },
};

function opener(overrides = {}) {
  const commands = [];
  const reads = [];
  const open = createSessionOpener({
    exec: async () => ({ code: 0, stdout: JSON.stringify(terminal) }),
    run: (...args) => commands.push(args),
    getTerminals: () => [],
    getSpaces: () => [{ id: "local", machine: null, folder: "/project", active: true }],
    readSession: async file => { reads.push(file); return session; },
    ...overrides,
  });
  return { open, commands, reads };
}

test("session references round-trip and reject existing incompatible values", () => {
  assert.deepEqual(parseSessionLinks(undefined), []);
  assert.deepEqual(parseSessionLinks(serializeSessionLinks([session])), [session]);
  assert.equal(serializeSessionLinks([]), "");
  for (const value of ["old-session", "null", "{}", '{"version":2,"sessions":[]}', '{"version":1,"sessions":[{}]}']) {
    assert.throws(() => parseSessionLinks(value));
  }
  assert.throws(() => serializeSessionLinks([{ ...session, machine: "remote" }]));
  assert.throws(() => serializeSessionLinks([{ ...session, agent: "shell" }]));
  assert.throws(() => serializeSessionLinks([{ ...session, file: "relative.jsonl" }]));
});

test("live matching rejects remote terminals, stale processes, and other conversations", () => {
  assert.equal(findSessionTerminal(session, [terminal]), terminal);
  assert.equal(terminalSession({ ...terminal, report: undefined, status: { app: "pi" } }).id, session.id);
  for (const change of [
    { address: "remote/t1" }, { state: "exited" }, { labels: {} }, { labels: { [sessionLabel]: "bad json" } },
    { foreground: { pid: 999 } }, { report: { app: "shell" } },
    { labels: { [sessionLabel]: JSON.stringify({ session: { ...session, id: "different-conversation" }, pid: 123 }) } },
  ]) assert.equal(findSessionTerminal(session, [{ ...terminal, ...change }]), null);
});

test("Open verifies the current process and focuses it without reading or resuming", async () => {
  const { open, commands, reads } = opener({ getTerminals: () => [terminal] });
  await open(session);
  assert.deepEqual(commands, [["layout.switch", { name: "taskwarrior-terminals" }], ["agent.focus", { terminal: "t1" }]]);
  assert.deepEqual(reads, []);
});

test("a failed live-process check does not start a duplicate session", async () => {
  const { open, commands } = opener({ getTerminals: () => [terminal], exec: async () => ({ code: 1, stderr: "Core unavailable" }) });
  await assert.rejects(open(session), /Core unavailable/);
  assert.deepEqual(commands, []);
  const unverifiable = opener({ getTerminals: () => [terminal], exec: async () => ({ code: 0, stdout: JSON.stringify({ ...terminal, foreground: null }) }) });
  await assert.rejects(unverifiable.open(session), /verify/);
  assert.deepEqual(unverifiable.commands, []);
});

test("Resume uses the saved file as argv and selects a local space even when a remote space is active", async () => {
  const { open, commands } = opener({ getSpaces: () => [
    { id: "remote/space", machine: "remote", active: true, folder: "/project" },
    { id: "local", machine: null, active: false, folder: "/elsewhere" },
  ] });
  await open(session);
  assert.deepEqual(commands[0], ["tab.new", { name: session.name, folder: session.cwd, argv: ["pi", "--session", session.file], space: "local" }]);
  await assert.rejects(open(session), /already requested/);
  assert.equal(commands.length, 2);
});

test("Resume creates a local space when needed and checks that the file still has the linked ID", async () => {
  const { open, commands } = opener({ getSpaces: () => [] });
  await open(session);
  assert.equal(commands[0][0], "space.new");
  assert.equal(commands[0][1].machine, "");
  const mismatched = opener({ readSession: async () => ({ ...session, id: "another-session" }) });
  await assert.rejects(mismatched.open(session), /different session/);
  assert.deepEqual(mismatched.commands, []);
  const missing = opener({ readSession: async () => { throw new Error("File not found"); } });
  await assert.rejects(missing.open(session), /File not found/);
  assert.deepEqual(missing.commands, []);
});

test("a terminal that changed sessions before Open is not focused", async () => {
  const changed = { ...terminal, labels: { [sessionLabel]: JSON.stringify({ session: { ...session, id: "new-session" }, pid: 123 }) } };
  const { open, commands } = opener({ getTerminals: () => [terminal], exec: async () => ({ code: 0, stdout: JSON.stringify(changed) }) });
  await open(session);
  assert.equal(commands[0][0], "tab.new");
  assert.equal(commands.some(([command]) => command === "agent.focus"), false);
});

test("reading saved sessions validates only the bounded header and existing directory", async () => {
  const directory = await mkdtemp(join(tmpdir(), "herdr-session-test-"));
  try {
    const file = join(directory, "saved.jsonl");
    const header = { type: "session", id: session.id, cwd: directory };
    await writeFile(file, `${JSON.stringify(header)}\n${"conversation body".repeat(100000)}`);
    const saved = await readPiSession(file);
    assert.equal(saved.id, session.id);
    assert.equal(saved.cwd, directory);
    const linkedMod = join(directory, "linked-mod");
    await symlink(fileURLToPath(new URL("../mods/taskwarrior-board", import.meta.url)), linkedMod);
    const result = spawnSync(process.execPath, [join(linkedMod, "read-session.mjs"), file], { encoding: "utf8" });
    assert.equal(result.status, 0, result.stderr);
    assert.equal(JSON.parse(result.stdout).id, session.id);
    await writeFile(file, JSON.stringify({ type: "message" }) + "\n");
    await assert.rejects(readPiSession(file), /not a saved Pi session/);
    await writeFile(file, `${JSON.stringify({ ...header, cwd: join(directory, "missing") })}\n`);
    await assert.rejects(readPiSession(file), /ENOENT/);
    await writeFile(file, "x".repeat(70000));
    await assert.rejects(readPiSession(file), /complete Pi session header/);
    await assert.rejects(readPiSession(join(directory, "missing.jsonl")), /ENOENT/);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
});

test("Pi lifecycle labels follow session switches, renames, and shutdown; other modes do nothing", async () => {
  const previous = process.env.HC_TERMINAL_ID;
  process.env.HC_TERMINAL_ID = "t1";
  try {
    const handlers = new Map();
    const calls = [];
    herdrSessionLink({ on: (event, handler) => handlers.set(event, handler), exec: async (...args) => { calls.push(args); return { code: 0 }; } });
    let id = "first-session";
    let name = "First session";
    let branch = [];
    const ctx = { mode: "tui", cwd: "/project", sessionManager: {
      getSessionFile: () => `/project/${id}.jsonl`, getSessionId: () => id, getSessionName: () => name, getBranch: () => branch,
    } };
    const lastLabel = () => JSON.parse(calls.at(-1)[1][2].slice(sessionLabel.length + 1));
    await handlers.get("session_start")({}, ctx);
    assert.equal(lastLabel().session.id, "first-session");
    assert.deepEqual(lastLabel().prs, []);
    branch = [{ type: "custom", customType: "ben.saved-links", data: { links: [{ name: "PR: owner/repo#123", url: "https://github.com/owner/repo/pull/123" }] } }];
    await handlers.get("tool_result")({ toolName: "saved_links" }, ctx);
    assert.equal(lastLabel().prs[0].url, "https://github.com/owner/repo/pull/123");
    const savedBranch = branch;
    branch = [...branch, { type: "custom", customType: "ben.saved-links", data: { links: [] } }];
    await handlers.get("session_tree")({}, ctx);
    assert.deepEqual(lastLabel().prs, []);
    branch = savedBranch;
    await handlers.get("agent_end")({}, ctx);
    assert.equal(lastLabel().prs.length, 1);
    await handlers.get("session_shutdown")({}, ctx);
    assert.equal(calls.at(-1)[1][2], `${sessionLabel}=`);
    id = "second-session";
    branch = [];
    await handlers.get("session_start")({}, ctx);
    assert.equal(lastLabel().session.id, id);
    assert.deepEqual(lastLabel().prs, []);
    name = "Renamed session";
    await handlers.get("session_info_changed")({}, ctx);
    assert.equal(lastLabel().session.name, name);
    const count = calls.length;
    await handlers.get("session_start")({}, { ...ctx, mode: "rpc" });
    assert.equal(calls.length, count);
    delete process.env.HC_TERMINAL_ID;
    herdrSessionLink({ on: () => assert.fail("must not register outside Herdr") });
  } finally {
    if (previous === undefined) delete process.env.HC_TERMINAL_ID;
    else process.env.HC_TERMINAL_ID = previous;
  }
});
