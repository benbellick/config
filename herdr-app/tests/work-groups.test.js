import assert from "node:assert/strict";
import { test } from "node:test";
import { assignGroup, createGroup, generalSectionId, generalSectionName, isStandalone, isUnread, markRead, markUnread, readState, renameGroup, resetPlacement, sessionEntries, standaloneSessions, workGroups } from "../mods/work-groups/model.js";
import { repositoryLocation } from "../mods/work-groups/repos.js";

function fixture() {
  const spaces = [
    { id: "local-space", name: "DD-source", machine: null, tabs: [{ id: "local-tab", name: "1" }] },
    { id: "remote/space", name: "dd-source", machine: "remote", tabs: [{ id: "remote/tab", name: "1" }] },
    { id: "other-space", name: "Other work", machine: null, tabs: [{ id: "other-tab", name: "1" }] },
  ];
  const panes = [
    { pane: "p1", terminal: "t1", tab: "local-tab", focused: true, program: { agent: true, name: "Pi" } },
    { pane: "remote/p1", terminal: "remote/t1", tab: "remote/tab", program: { agent: true, name: "Pi" } },
    { pane: "p2", terminal: "t2", tab: "other-tab", program: { agent: true, name: "Pi" } },
    { pane: "remote/tool", terminal: "remote/t2", tab: "remote/tab", program: { name: "Shell" } },
  ];
  const agents = panes.slice(0, 3).map((pane, index) => ({ pane: pane.pane, status: "idle", seq: index + 1, address: pane.terminal }));
  const terminals = panes.map((pane, index) => ({ address: pane.terminal, pid: index + 10, state: "live", foreground: { pid: index + 10 },
    labels: { "taskwarrior.pi.session": JSON.stringify({ pid: index + 10, session: { id: `session-${index}`, name: `Session ${index}` } }) } }));
  return { spaces, panes, agents, terminals, repositories: {}, entries() { return sessionEntries(this.spaces, this.panes, this.agents, this.terminals, this.repositories); } };
}

test("work groups combine matching space names across machines and keep exact routing addresses", () => {
  const f = fixture();
  const groups = workGroups(f.entries(), readState());
  assert.equal(groups.length, 2);
  const combined = groups.find(group => group.name.toLowerCase() === "dd-source");
  assert.equal(combined.entries.length, 3);
  assert.deepEqual(combined.entries.map(entry => entry.pane).sort(), ["p1", "remote/p1", "remote/tool"]);
  assert.deepEqual(new Set(combined.entries.map(entry => entry.machine)), new Set([null, "remote"]));
});

test("a custom group can mix agents and tools without changing spaces, tabs, or panes", () => {
  const f = fixture(), before = JSON.stringify(f);
  const entries = f.entries();
  let state = createGroup(readState(), entries, "Compatibility effort", "custom:compat");
  for (const entry of entries) state = assignGroup(state, entry, "custom:compat");
  const groups = workGroups(entries, state);
  assert.equal(groups.length, 1);
  assert.equal(groups[0].name, "Compatibility effort");
  assert.equal(groups[0].entries.length, 4);
  assert.equal(JSON.stringify(f), before);
  assert.ok(groups[0].entries.slice(0, 3).every(entry => entry.isAgent));
  assert.equal(groups[0].entries.at(-1).isAgent, false);
});

test("assignments also support another default group and can restore the original group", () => {
  const f = fixture(), entries = f.entries(), entry = entries[0];
  let state = assignGroup(readState(), entry, entries[2].defaultGroup);
  assert.ok(workGroups(entries, state).find(group => group.name === "Other work").entries.includes(entry));
  state = assignGroup(state, entry, entry.defaultGroup);
  assert.ok(workGroups(entries, state).find(group => group.name.toLowerCase() === "dd-source").entries.includes(entry));
});

test("manual unread survives rendering, focus, state serialization, and working/idle changes", () => {
  const entry = fixture().entries()[0];
  const state = readState(JSON.parse(JSON.stringify(markUnread(readState(), entry))));
  assert.equal(isUnread(entry, state), true);
  assert.equal(isUnread({ ...entry, focused: true, status: "working" }, state), true);
  assert.equal(isUnread({ ...entry, focused: false, status: "idle" }, state), true);
  assert.equal(isUnread(entry, markRead(state, entry)), false);
});

test("native finished attention is read per sequence and a later completion is unread again", () => {
  const entry = { ...fixture().entries()[0], status: "done", seq: 10 };
  assert.equal(isUnread(entry, readState()), true);
  const read = markRead(readState(), entry);
  assert.equal(isUnread(entry, read), false);
  assert.equal(isUnread({ ...entry, seq: 11 }, read), true);
});

test("blocked and unread groups rise above working and idle groups; agents lead tools", () => {
  const f = fixture(), entries = f.entries();
  entries[2].status = "working";
  let state = markUnread(readState(), entries[0]);
  assert.equal(workGroups(entries, state)[0].name.toLowerCase(), "dd-source");
  entries[2].status = "blocked";
  assert.equal(workGroups(entries, state)[0].name, "Other work");
  state = markRead(state, entries[0]);
  assert.equal(isUnread(entries[0], state), false);
});

test("session identity follows a Pi conversation but cannot leak to a replacement conversation or core process", () => {
  const f = fixture(), entry = f.entries()[0];
  const state = markUnread(assignGroup(readState(), entry, "custom:example"), entry);
  f.terminals[0].labels["taskwarrior.pi.session"] = JSON.stringify({ pid: 10, session: { id: "replacement", name: "New conversation" } });
  assert.notEqual(f.entries()[0].key, entry.key);
  assert.equal(isUnread(f.entries()[0], state), false);
  f.terminals[0].foreground.pid = 999;
  assert.notEqual(f.entries()[0].name, "New conversation", "A stale tracking label must not name a new foreground process");
  const fallback = f.entries()[0];
  f.terminals[0].pid = 1000;
  assert.notEqual(f.entries()[0].key, fallback.key);
  f.terminals[0].foreground.pid = 10;
  f.terminals[0].labels["taskwarrior.pi.session"] = JSON.stringify({ pid: 10, session: { id: {}, name: {} } });
  assert.doesNotThrow(() => workGroups(f.entries(), readState()));
});

test("duplicate views of a conversation use its focused pane and remain one sidebar session", () => {
  const f = fixture();
  f.panes.push({ ...f.panes[0], pane: "focused-copy", focused: true });
  f.panes[0].focused = false;
  const entries = f.entries();
  assert.equal(entries.length, 4);
  assert.equal(entries[0].pane, "focused-copy");
});

test("empty custom groups stay available, malformed state is safe, and duplicate names are rejected", () => {
  const f = fixture(), entries = f.entries();
  for (const value of [null, false, [], { version: 2 }]) assert.deepEqual(readState(value), readState());
  const state = createGroup(readState(), entries, "New effort", "custom:new");
  assert.equal(workGroups(entries, state).find(group => group.id === "custom:new").entries.length, 0);
  assert.throws(() => createGroup(state, entries, " DD-source ", "other"), /already exists/);
  assert.throws(() => createGroup(state, entries, " ", "other"), /between 1 and 80/);
});

function addRepositories(f, repositories) {
  for (const [index, entry] of f.entries().entries()) {
    const cwd = `/checkouts/${index}/src`;
    f.panes.find(pane => pane.pane === entry.pane).cwd = cwd;
    f.repositories[repositoryLocation({ machine: entry.machine, cwd })] = { repo: repositories[index] };
  }
}

const sourceRepo = { id: "github.com/example/source", name: "source" };
const otherRepo = { id: "github.com/example/planner", name: "planner" };

test("repo defaults combine a clone and worktree across different space names and machines", () => {
  const f = fixture();
  f.spaces[1].name = "Investigation";
  addRepositories(f, [sourceRepo, sourceRepo, otherRepo, sourceRepo]);
  const groups = workGroups(f.entries(), readState());
  assert.equal(groups.length, 2);
  const source = groups.find(group => group.id === `repo:${sourceRepo.id}`);
  assert.equal(source.kind, "repo");
  assert.equal(source.entries.length, 3);
  assert.equal(source.name, "source");
});

test("one native space can contain several repos, and same-named repos with different owners stay separate", () => {
  const f = fixture();
  addRepositories(f, [sourceRepo, { id: "github.com/another/source", name: "source" }, otherRepo, otherRepo]);
  const groups = workGroups(f.entries(), readState());
  assert.equal(groups.length, 3);
  assert.equal(groups.filter(group => group.name === "source").length, 2);
  assert.notEqual(f.entries()[1].defaultGroup, f.entries()[3].defaultGroup);
});

test("an explicit effort keeps sessions from different repos together as repo metadata arrives", () => {
  const f = fixture(), original = f.entries();
  let state = createGroup(readState(), original, "Compatibility", "custom:compat");
  for (const entry of original) state = assignGroup(state, entry, "custom:compat");
  addRepositories(f, [sourceRepo, sourceRepo, otherRepo, otherRepo]);
  const groups = workGroups(f.entries(), state);
  assert.equal(groups.length, 1);
  assert.equal(groups[0].kind, "group");
  assert.deepEqual(new Set(groups[0].entries.map(entry => entry.repo.name)), new Set(["source", "planner"]));
});

test("the two general conversations default to standalone top-level rows with no group wrapper", () => {
  const f = fixture();
  f.panes[0].name = "General Config";
  f.panes[1].name = "General DataDog Questions";
  f.panes[2].name = "General PR reviews";
  addRepositories(f, [sourceRepo, sourceRepo, otherRepo, sourceRepo]);
  const entries = f.entries(), state = readState();
  assert.equal(standaloneSessions(entries, state).length, 2);
  assert.equal(isStandalone(entries[2], state), false, "Do not flatten arbitrary sessions with General in their name");
  assert.ok(workGroups(entries, state).every(group => group.entries.every(entry => entry.pane !== "p1" && entry.pane !== "remote/p1")));
});

test("any session can be standalone, explicitly grouped again, or reset without changing attention", () => {
  const f = fixture();
  f.panes[0].name = "General Config";
  addRepositories(f, [sourceRepo, sourceRepo, otherRepo, otherRepo]);
  const entries = f.entries(), [general, regular] = entries;
  let state = markUnread(readState(), general);
  state = assignGroup(state, general, general.defaultGroup);
  assert.equal(isStandalone(general, state), false);
  state = resetPlacement(state, general);
  assert.equal(isStandalone(general, state), true);
  assert.equal(isUnread(general, state), true);
  state = readState(JSON.parse(JSON.stringify(assignGroup(state, regular, null))));
  assert.equal(isStandalone(regular, state), true);
  assert.equal(isStandalone(regular, resetPlacement(state, regular)), false);
});

test("a saved space-based assignment remains an explicit work group after repo detection", () => {
  const f = fixture(), [entry] = f.entries();
  const state = assignGroup(readState(), entry, entry.defaultGroup);
  addRepositories(f, [sourceRepo, sourceRepo, otherRepo, otherRepo]);
  const previous = workGroups(f.entries(), state).find(group => group.id === entry.defaultGroup);
  assert.equal(previous.name.toLowerCase(), "dd-source");
  assert.equal(previous.entries[0].key, entry.key);
});

test("renaming a repo changes only its display name and survives serialization and refreshed metadata", () => {
  const f = fixture();
  addRepositories(f, [sourceRepo, sourceRepo, otherRepo, otherRepo]);
  const entries = f.entries(), groupId = entries[0].defaultGroup;
  const before = JSON.stringify(entries);
  const original = markUnread(readState(), entries[0]);
  const state = readState(JSON.parse(JSON.stringify(renameGroup(original, entries, groupId, " Source work "))));
  const group = workGroups(f.entries(), state).find(group => group.id === groupId);
  assert.equal(group.name, "Source work");
  assert.equal(group.kind, "repo");
  assert.equal(state.groups.length, 0, "A renamed auto group must not become a custom group");
  assert.deepEqual(state.attention, original.attention);
  assert.deepEqual(state.assignments, original.assignments);
  assert.equal(JSON.stringify(entries), before);
});

test("custom group and General heading names can be changed independently without changing membership", () => {
  const f = fixture(), entries = f.entries();
  let state = createGroup(readState(), entries, "Effort", "custom:effort");
  state = assignGroup(state, entries[0], "custom:effort");
  state = renameGroup(state, entries, "custom:effort", "Compatibility");
  state = renameGroup(state, entries, generalSectionId, "Everyday");
  assert.equal(workGroups(entries, state).find(group => group.id === "custom:effort").name, "Compatibility");
  assert.equal(generalSectionName(state), "Everyday");
  assert.equal(state.assignments[entries[0].key], "custom:effort");
});

test("renaming validates blanks, length, duplicates, stale IDs, and malformed persisted labels", () => {
  const f = fixture(), entries = f.entries(), id = entries[0].defaultGroup;
  assert.throws(() => renameGroup(readState(), entries, id, " "), /between 1 and 80/);
  assert.throws(() => renameGroup(readState(), entries, id, "x".repeat(81)), /between 1 and 80/);
  assert.throws(() => renameGroup(readState(), entries, id, "Other work"), /already exists/);
  assert.throws(() => renameGroup(readState(), entries, "missing", "Changed"), /no longer available/);
  assert.equal(workGroups(entries, renameGroup(readState(), entries, id, "dd-SOURCE")).find(group => group.id === id).name, "dd-SOURCE");
  const state = readState({ ...readState(), names: { [id]: 100, [generalSectionId]: " " } });
  assert.equal(generalSectionName(state), "General");
  assert.equal(workGroups(entries, state).find(group => group.id === id).name.toLowerCase(), "dd-source");
});
