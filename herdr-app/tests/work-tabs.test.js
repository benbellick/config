import assert from "node:assert/strict";
import { test } from "node:test";
import { assignGroup, isUnread, markRead, markUnread, moveSession, readState, resetPlacement, sessionEntries, tabEntries, workGroups } from "../mods/work-groups/model.js";

function pane(key, overrides = {}) {
  return { key, pane: key, terminal: key, machine: "remote", tab: "tab1", tabName: "1", tabNamed: false,
    space: "space1", spaceName: "substrait-rs", name: key, isAgent: true, status: "idle", seq: 1,
    repo: { id: "github.com/substrait-io/substrait-rs", name: "substrait-rs" },
    defaultGroup: "repo:rust", defaultGroupName: "substrait-rs", ...overrides };
}

const split = () => [pane("agent", { name: "Main work" }), pane("shell", { isAgent: false, focused: true }),
  pane("other", { tab: "tab2", tabNamed: true, tabName: "Boolean operators" })];

test("native tabs remain separate and each retains all split panes and its identity across focus changes", () => {
  const entries = split();
  const tabs = tabEntries(entries);
  assert.equal(tabs.length, 2);
  assert.equal(tabs[0].name, "Main work");
  assert.equal(tabs[1].name, "Boolean operators");
  assert.deepEqual(tabs[0].members.map(member => member.key), ["agent", "shell"]);
  assert.equal(tabs[0].focused, true);
  assert.equal(tabs[0].pane, "agent", "The representative remains stable when the shell has focus");
  entries[0].focused = true;
  entries[1].focused = false;
  assert.equal(tabEntries(entries)[0].key, tabs[0].key);
  assert.equal(workGroups(tabs, readState())[0].entries.length, 2);
});

test("a split tab uses the lead agent's repo and status aggregates all panes", () => {
  const members = split().slice(0, 2);
  members[1] = { ...members[1], repo: { id: "other", name: "other" }, defaultGroup: "repo:other", status: "blocked" };
  const [tab] = tabEntries(members);
  assert.equal(tab.defaultGroup, "repo:rust");
  assert.equal(tab.status, "blocked");
  assert.equal(workGroups([tab], readState()).length, 1);
});

test("legacy placements migrate to whole tabs and reset clears old pane assignments", () => {
  const tabs = tabEntries(split());
  let state = readState({ version: 1, groups: [{ id: "custom", name: "Custom" }], assignments: { agent: "custom", shell: null } });
  assert.equal(workGroups(tabs, state).find(group => group.id === "custom").entries[0].key, tabs[0].key);
  const reversed = tabEntries([split()[1], split()[0], split()[2]]);
  assert.equal(workGroups(reversed, state).find(group => group.id === "custom").entries[0].key, tabs[0].key,
    "The lead agent's legacy placement wins even when the shell is first in the native layout");
  state = assignGroup(state, tabs[0], "repo:rust");
  assert.equal(workGroups(tabs, state).find(group => group.id === "repo:rust").entries.length, 2);
  state = resetPlacement(state, tabs[0]);
  assert.deepEqual(state.assignments, {});
});

test("legacy session order is retained as tab order and moving a tab moves all its members", () => {
  const tabs = tabEntries(split());
  const state = readState({ version: 1, sessionOrder: { "repo:rust": ["other", "agent", "shell"] } });
  assert.deepEqual(workGroups(tabs, state)[0].entries.map(tab => tab.tab), ["tab2", "tab1"]);
  const custom = { ...state, groups: [{ id: "custom", name: "Custom" }] };
  const moved = moveSession(custom, tabs, tabs[0].key, "custom");
  const group = workGroups(tabs, moved).find(group => group.id === "custom");
  assert.deepEqual(group.entries[0].members.map(member => member.key), ["agent", "shell"]);
  assert.equal(group.entries.length, 1);
});

test("unread state includes every pane and marking the visible tab read clears its members only", () => {
  const entries = split(), tabs = tabEntries(entries);
  let state = markUnread(markUnread(readState(), entries[1]), entries[2]);
  assert.equal(isUnread(tabs[0], state), true);
  state = markRead(state, tabs[0]);
  assert.equal(isUnread(tabs[0], state), false);
  assert.equal(isUnread(tabs[1], state), true);
  state = markUnread(state, tabs[0]);
  assert.equal(isUnread(tabs[0], state), true);
  assert.equal(isUnread(tabs[0], markRead(state, tabs[0])), false);
});

test("same native tab IDs on different machines remain separate", () => {
  const tabs = tabEntries([pane("one"), pane("two", { machine: null })]);
  assert.equal(tabs.length, 2);
  assert.notEqual(tabs[0].key, tabs[1].key);
});

test("preserving panes retains separate native tabs even when they run the same saved Pi conversation", () => {
  const session = { agent: "pi", id: "same-chat", name: "Same chat" };
  const spaces = [{ id: "s", machine: null, name: "Repo", tabs: [{ id: "one", name: "1" }, { id: "two", name: "2" }] }];
  const panes = [{ pane: "p1", tab: "one", terminal: "t1" }, { pane: "p2", tab: "two", terminal: "t2" }];
  const terminals = panes.map((pane, index) => ({ address: pane.terminal, state: "live", foreground: { pid: index },
    labels: { "taskwarrior.pi.session": JSON.stringify({ session, pid: index }) } }));
  const entries = sessionEntries(spaces, panes, [], terminals, {}, { preservePanes: true });
  assert.equal(entries.length, 2);
  assert.equal(tabEntries(entries).length, 2);
});
