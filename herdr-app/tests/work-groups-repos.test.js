import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { mkdtemp, mkdir, rm } from "node:fs/promises";
import os from "node:os";
import path from "node:path";
import { promisify } from "node:util";
import { test } from "node:test";
import { lookupRepository, repositoryLocation, repositoryOrigin } from "../mods/work-groups/repos.js";

const execute = promisify(execFile);
const gitDirectories = "/code/source/.git\n/code/source\n/code/source/.git\n";
const mainWorktree = { root: "/code/source", isMain: true, branch: "main", head: null };

async function exec(program, args, options) {
  try { return { code: 0, ...await execute(program, args, { cwd: options.cwd }) }; }
  catch (error) { return { code: error.code, stdout: error.stdout, stderr: error.stderr }; }
}

test("clone addresses match across SSH and HTTPS without retaining credentials", () => {
  const expected = "github.com/example/source";
  for (const address of ["git@github.com:Example/Source.git", "https://github.com/example/source", "ssh://git@github.com:22/example/source.git", "https://user:private-token@github.com/example/source.git?token=hidden"]) {
    assert.equal(repositoryOrigin(address), expected);
  }
  assert.equal(repositoryOrigin("https://github.com/another/source.git"), "github.com/another/source");
  assert.equal(repositoryOrigin("https://git.example.com:8443/example/source.git"), "git.example.com:8443/example/source");
  for (const address of ["/local/clone", "../clone", "file:///local/clone", ""]) assert.equal(repositoryOrigin(address), null);
});

test("repository and worktree queries use exact machine/folder arguments", async () => {
  const calls = [];
  const fakeExec = async (...args) => {
    calls.push(args);
    return { code: 0, stdout: args[1][0] === "rev-parse" ? gitDirectories : args[1][0] === "symbolic-ref" ? "main\n" : "git@github.com:example/source.git\n", stderr: "" };
  };
  const entry = { machine: "workspace-investigation", cwd: "/code/source/folder with spaces; echo nope" };
  assert.deepEqual(await lookupRepository(fakeExec, entry), { id: "github.com/example/source", name: "source", worktree: mainWorktree });
  assert.deepEqual(calls.map(call => call[2]), Array(3).fill({ cwd: entry.cwd, on: entry.machine, timeout: 3000 }));
  assert.deepEqual(calls[0].slice(0, 2), ["git", ["rev-parse", "--path-format=absolute", "--git-common-dir", "--show-toplevel", "--git-dir"]]);
  assert.deepEqual(calls[2].slice(0, 2), ["git", ["symbolic-ref", "--quiet", "--short", "HEAD"]]);
  assert.notEqual(repositoryLocation(entry), repositoryLocation({ ...entry, machine: null }));
});

test("non-repos and lookup failures stay distinct; missing origins use machine-local common directories", async () => {
  assert.equal(await lookupRepository(async () => ({ code: 128, stderr: "fatal: not a git repository", stdout: "" }), { cwd: "/tmp", machine: null }), null);
  await assert.rejects(lookupRepository(async () => { throw new Error("Machine unavailable"); }, { cwd: "/code", machine: "offline" }), /unavailable/);
  await assert.rejects(lookupRepository(async () => ({ code: 128, stderr: "Permission denied" }), { cwd: "/code" }), /unavailable/);
  const fakeExec = async (_program, args) => args[0] === "rev-parse" ? { code: 0, stdout: gitDirectories }
    : args[0] === "symbolic-ref" ? { code: 0, stdout: "main\n" } : { code: 1, stdout: "" };
  const local = await lookupRepository(fakeExec, { cwd: "/code/source", machine: null });
  const remote = await lookupRepository(fakeExec, { cwd: "/code/source", machine: "remote" });
  assert.equal(local.name, "source");
  assert.notEqual(local.id, remote.id);
  assert.deepEqual(local.worktree, mainWorktree);
});

test("invalid roots and unavailable branches fail without inventing a worktree", async () => {
  await assert.rejects(lookupRepository(async () => ({ code: 0, stdout: "/source/.git\nrelative\n/source/.git\n" }), { cwd: "/source" }), /absolute/);
  await assert.rejects(lookupRepository(async (_program, args) => ({ code: args[0] === "symbolic-ref" ? 128 : 0, stdout: gitDirectories }), { cwd: "/source" }), /branch is unavailable/);
});

test("real Git separates linked worktrees and clones while joining nested folders of one checkout", async () => {
  const temporary = await mkdtemp(path.join(os.tmpdir(), "herdr-worktrees-"));
  try {
    const root = path.join(temporary, "main checkout"), linked = path.join(temporary, "feature checkout"), clone = path.join(temporary, "clone");
    await execute("git", ["init", "-b", "main", root]);
    const git = args => execute("git", ["-C", root, ...args]);
    await git(["remote", "add", "origin", "https://github.com/example/source.git"]);
    assert.equal((await lookupRepository(exec, { machine: null, cwd: root })).worktree.branch, "main", "Unborn branches remain usable");
    await git(["-c", "user.name=Test", "-c", "user.email=test@example.invalid", "commit", "--allow-empty", "-m", "Initial"]);
    await git(["worktree", "add", "-b", "feature/operators", linked]);
    await execute("git", ["clone", "--quiet", root, clone]);
    await execute("git", ["-C", clone, "remote", "set-url", "origin", "git@github.com:example/source.git"]);
    await mkdir(path.join(linked, "nested", "folder"), { recursive: true });
    const lookup = cwd => lookupRepository(exec, { machine: null, cwd });
    const [main, feature, nested, anotherClone] = await Promise.all([root, linked, path.join(linked, "nested", "folder"), clone].map(lookup));
    assert.equal(main.id, "github.com/example/source");
    assert.equal(feature.id, main.id);
    assert.equal(anotherClone.id, main.id);
    assert.deepEqual(feature, nested);
    assert.equal(main.worktree.isMain, true);
    assert.equal(feature.worktree.isMain, false);
    assert.equal(feature.worktree.branch, "feature/operators");
    assert.notEqual(feature.worktree.root, main.worktree.root);
    assert.notEqual(anotherClone.worktree.root, main.worktree.root);
    const identity = feature.worktree.root;
    await execute("git", ["-C", linked, "switch", "--detach"]);
    const detached = await lookup(linked);
    assert.equal(detached.worktree.root, identity);
    assert.equal(detached.worktree.branch, null);
    assert.match(detached.worktree.head, /^[0-9a-f]+$/);
    await execute("git", ["-C", linked, "switch", "-c", "different-name"]);
    assert.equal((await lookup(linked)).worktree.root, identity);
    assert.equal((await lookup(linked)).worktree.branch, "different-name");
  } finally { await rm(temporary, { recursive: true, force: true }); }
});
