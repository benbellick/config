import assert from "node:assert/strict";
import { test } from "node:test";
import { readState, tabEntries, workGroups } from "../mods/work-groups/model.js";
import { rememberWorktreeTab, renameWorktree, worktreeGroups } from "../mods/work-groups/worktrees.js";
import { jumpTargets } from "../mods/work-groups/jump.js";

function pane(key, root = "/code/source", machine = null, overrides = {}) {
  return { key, pane: key, terminal: key, machine, space: `${machine}/space`, spaceName: "Source", tab: `${machine}/${key}`,
    name: key, isAgent: true, status: "idle", seq: 0, defaultGroup: "repo:source", defaultGroupName: "source",
    repo: { id: "github.com/example/source", name: "source", worktree: { root, isMain: root === "/code/source", branch: "same-branch", head: null } }, ...overrides };
}

function groups(members) {
  return workGroups(tabEntries(members), readState());
}

test("worktree labels persist without changing repository, tabs, branch, path, or selection", () => {
  const tabs = tabEntries([pane("pi"), pane("nvim"), pane("remote", "/code/source", "remote")]);
  const original = structuredClone(tabs);
  const state = rememberWorktreeTab(readState(), tabs[0]);
  const group = workGroups(tabs, state)[0];
  const id = tabs[0].worktree.id;
  const renamed = readState(JSON.parse(JSON.stringify(renameWorktree(state, group, id, "  Compatibility work  "))));
  const sections = worktreeGroups(workGroups(tabs, renamed)[0], renamed);
  assert.equal(sections.find(section => section.id === id).name, "Compatibility work");
  assert.equal(sections.find(section => section.machine === "remote").name, "Main checkout");
  assert.equal(workGroups(tabs, renamed)[0].name, group.name);
  assert.deepEqual(renamed.selectedTabs, state.selectedTabs);
  assert.deepEqual(tabs, original);
  assert.equal(jumpTargets(tabs, renamed, "Compatibility work").length, 2);
  assert.ok(jumpTargets(tabs, renamed, "Compatibility work").every(row => row.detail.includes("Compatibility work")));
});

test("worktree renaming rejects empty, overlong, and vanished checkout targets", () => {
  const state = readState(), group = groups([pane("pi")])[0];
  const id = group.entries[0].worktree.id;
  for (const name of ["", "  ", "x".repeat(81)]) assert.throws(() => renameWorktree(state, group, id, name), /between 1 and 80/);
  assert.throws(() => renameWorktree(state, undefined, id, "New name"), /no longer available/);
  assert.throws(() => renameWorktree(state, group, "missing", "New name"), /no longer available/);
  assert.deepEqual(state.names, {});
});

test("one repository spans machines while each checkout keeps its machine-qualified identity", () => {
  const [repo] = groups([pane("local"), pane("remote", "/code/source", "remote"), pane("feature", "/worktrees/operators")]);
  const sections = worktreeGroups(repo);
  assert.equal(sections.length, 3);
  assert.equal(repo.entries.length, 3);
  assert.equal(sections.filter(section => section.name === "Main checkout").length, 2);
  assert.notEqual(sections[0].id, sections[1].id);
  assert.equal(new Set(sections.map(section => section.branch)).size, 1, "Matching branches never merge working files");
});

test("same-named clones on one machine include their paths so they remain distinguishable", () => {
  const clone = pane("clone", "/projects/source");
  clone.repo.worktree.isMain = true;
  const sections = worktreeGroups(groups([pane("one"), clone])[0]);
  assert.equal(sections.length, 2);
  assert.notEqual(sections[0].name, sections[1].name);
  assert.ok(sections.every(section => section.name.includes(" · ")));
});

test("tabs from different native spaces share a worktree when their actual working files match", () => {
  const [repo] = groups([pane("one"), pane("two", "/code/source", null, { space: "another-space" })]);
  assert.equal(worktreeGroups(repo).length, 1);
  assert.equal(worktreeGroups(repo)[0].entries.length, 2);
});

test("branch changes and detached HEAD keep worktree identity and tab selection stable", () => {
  const member = pane("one", "/worktrees/feature");
  const [first] = tabEntries([member]);
  const state = rememberWorktreeTab(readState(), first);
  member.repo.worktree.branch = null;
  member.repo.worktree.head = "abcd123";
  const [detached] = tabEntries([member]);
  assert.equal(first.worktree.id, detached.worktree.id);
  assert.match(detached.worktree.name, /detached/);
  assert.equal(readState(JSON.parse(JSON.stringify(state))).selectedTabs[detached.worktree.id], detached.key);
});

test("mixed-worktree splits stay intact in a separate section under their lead agent's repo", () => {
  const agent = pane("agent"), shell = pane("shell", "/worktrees/other", null, { tab: agent.tab, isAgent: false });
  const [repo] = groups([agent, shell, pane("ordinary")]);
  const sections = worktreeGroups(repo), mixed = sections.find(section => section.mixed);
  assert.equal(sections.length, 2);
  assert.equal(mixed.name, "Mixed worktrees");
  assert.equal(mixed.entries.length, 1);
  assert.deepEqual(mixed.entries[0].members.map(member => member.key), ["agent", "shell"]);
});

test("same paths in different repositories and missing metadata do not merge checkouts", () => {
  const first = pane("first"), second = pane("second");
  second.repo.id = "other/repository";
  let [tab] = tabEntries([first, { ...second, tab: first.tab }]);
  assert.equal(tab.worktree.mixed, true);
  const unknown = pane("unknown", undefined, "offline", { repo: undefined });
  const sections = worktreeGroups(groups([first, unknown])[0]);
  assert.equal(sections.length, 2);
  assert.notEqual(sections[0].id, sections[1].id);
  assert.equal(sections.find(section => section.machine === "offline").root, undefined);
});

test("custom groups keep worktree boundaries and quick jump includes the worktree breadcrumb", () => {
  const tabs = tabEntries([pane("one"), pane("two", "/worktrees/unique-feature")]);
  const state = readState({ version: 1, groups: [{ id: "custom", name: "Effort" }], assignments: Object.fromEntries(tabs.map(tab => [tab.key, "custom"])) });
  assert.equal(worktreeGroups(workGroups(tabs, state)[0]).length, 2);
  const rows = jumpTargets(tabs, state, "unique-feature");
  assert.equal(rows.length, 1);
  assert.equal(rows[0].tab.tab, tabs[1].tab);
  assert.match(rows[0].detail, /Effort › same-branch › two/);
});
