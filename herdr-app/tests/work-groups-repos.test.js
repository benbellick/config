import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { mkdtemp, mkdir, rm } from "node:fs/promises";
import os from "node:os";
import path from "node:path";
import { promisify } from "node:util";
import { test } from "node:test";
import { lookupRepository, repositoryLocation, repositoryOrigin } from "../mods/work-groups/repos.js";

const execute = promisify(execFile);

test("clone addresses match across SSH and HTTPS without retaining credentials", () => {
  const expected = "github.com/example/source";
  for (const address of ["git@github.com:Example/Source.git", "https://github.com/example/source", "ssh://git@github.com:22/example/source.git", "https://user:private-token@github.com/example/source.git?token=hidden"]) {
    assert.equal(repositoryOrigin(address), expected);
  }
  assert.equal(repositoryOrigin("https://github.com/another/source.git"), "github.com/another/source");
  assert.equal(repositoryOrigin("https://git.example.com:8443/example/source.git"), "git.example.com:8443/example/source");
  for (const address of ["/local/clone", "../clone", "file:///local/clone", ""]) assert.equal(repositoryOrigin(address), null);
});

test("repository queries use separate arguments and the session's exact machine and folder", async () => {
  const calls = [];
  const exec = async (...args) => {
    calls.push(args);
    return { code: 0, stdout: calls.length === 1 ? "/code/source/.git\n" : "git@github.com:example/source.git\n", stderr: "" };
  };
  const entry = { machine: "workspace-investigation", cwd: "/code/source/folder with spaces; echo nope" };
  assert.deepEqual(await lookupRepository(exec, entry), { id: "github.com/example/source", name: "source" });
  assert.deepEqual(calls.map(call => call[2]), [
    { cwd: entry.cwd, on: entry.machine, timeout: 3000 },
    { cwd: entry.cwd, on: entry.machine, timeout: 3000 },
  ]);
  assert.deepEqual(calls[0].slice(0, 2), ["git", ["rev-parse", "--path-format=absolute", "--git-common-dir"]]);
  assert.notEqual(repositoryLocation(entry), repositoryLocation({ ...entry, machine: null }));
});

test("non-repos and lookup failures stay distinct; missing origins use machine-local common directories", async () => {
  assert.equal(await lookupRepository(async () => ({ code: 128, stderr: "fatal: not a git repository", stdout: "" }), { cwd: "/tmp", machine: null }), null);
  await assert.rejects(lookupRepository(async () => { throw new Error("Machine unavailable"); }, { cwd: "/code", machine: "offline" }), /unavailable/);
  await assert.rejects(lookupRepository(async () => ({ code: 128, stderr: "Permission denied" }), { cwd: "/code" }), /unavailable/);
  const exec = async (_program, args) => args[0] === "rev-parse" ? { code: 0, stdout: "/code/source/.git\n" } : { code: 1, stdout: "" };
  const local = await lookupRepository(exec, { cwd: "/code/source", machine: null });
  const remote = await lookupRepository(exec, { cwd: "/code/source", machine: "remote" });
  assert.equal(local.name, "source");
  assert.notEqual(local.id, remote.id);
  assert.deepEqual(await lookupRepository(exec, { cwd: "/reviews/linked-worktree", machine: null }), local);
});

test("real Git repo roots and nested folders resolve to the same repository", async () => {
  const temporary = await mkdtemp(path.join(os.tmpdir(), "herdr-repo-preview-"));
  try {
    const root = path.join(temporary, "checkout");
    await execute("git", ["init", root]);
    const git = args => execute("git", ["-C", root, ...args]);
    await git(["remote", "add", "origin", "https://github.com/example/source.git"]);
    await mkdir(path.join(root, "nested", "folder"), { recursive: true });
    const exec = async (program, args, options) => {
      try { return { code: 0, ...await execute(program, args, { cwd: options.cwd }) }; }
      catch (error) { return { code: error.code, stdout: error.stdout, stderr: error.stderr }; }
    };
    const repos = await Promise.all([root, path.join(root, "nested", "folder")].map(cwd => lookupRepository(exec, { machine: null, cwd })));
    assert.deepEqual(repos, Array(2).fill({ id: "github.com/example/source", name: "source" }));
  } finally { await rm(temporary, { recursive: true, force: true }); }
});
