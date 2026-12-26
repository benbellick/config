import assert from "node:assert/strict";
import { test } from "node:test";
import { readState, tabEntries } from "../mods/work-groups/model.js";
import { jumpTargets } from "../mods/work-groups/jump.js";

const members = [
  { key: "pi", pane: "remote/pi", terminal: "remote/t1", machine: "remote", name: "Postgres Compat Enforcement", programName: "pi", isAgent: true, tab: "remote/tab1", tabName: "Main", tabNamed: true, spaceName: "Review", defaultGroup: "repo:sql", defaultGroupName: "dd-source", status: "idle", seq: 1 },
  { key: "shell", pane: "remote/shell", terminal: "remote/t2", machine: "remote", name: "Database shell", programName: "zsh", tab: "remote/tab1", tabName: "Main", tabNamed: true, spaceName: "Review", defaultGroup: "repo:sql", defaultGroupName: "dd-source", status: "idle", seq: 0 },
  { key: "local", pane: "local", terminal: "t3", machine: null, name: "General Config", isAgent: true, defaultStandalone: true, tab: "tab2", spaceName: "Local", defaultGroup: "repo:config", defaultGroupName: "config", status: "idle", seq: 1 },
];

test("quick jump starts with one target per native tab, including standalone tabs", () => {
  const rows = jumpTargets(tabEntries(members), readState());
  assert.equal(rows.length, 2);
  assert.ok(rows.every(row => row.pane === null));
  assert.equal(rows[0].name, "General Config");
  assert.match(rows[1].detail, /dd-source › Review › Main › 2 panes › remote/);
});

test("search finds chat and shell titles inside a split tab and preserves their exact pane addresses", () => {
  const tabs = tabEntries(members), state = readState();
  assert.equal(jumpTargets(tabs, state, "POSTGRES enforcement")[0].pane.pane, "remote/pi");
  assert.equal(jumpTargets(tabs, state, "Database shell")[0].pane.pane, "remote/shell");
  assert.equal(jumpTargets(tabs, state, "zsh")[0].pane.terminal, "remote/t2");
  assert.equal(jumpTargets(tabs, state, "remote/t2")[0].pane.pane, "remote/shell");
  assert.deepEqual(jumpTargets(tabs, state, "missing"), []);
});

test("group and tab searches open the tab, respecting renamed and custom group placement", () => {
  const tabs = tabEntries(members);
  const state = readState({ version: 1, names: { "repo:sql": "SQL compatibility" } });
  assert.equal(jumpTargets(tabs, state, "SQL compatibility")[0].tab.tab, "remote/tab1");
  assert.equal(jumpTargets(tabs, state, "Main")[0].pane, null);
  const assigned = { ...state, groups: [{ id: "custom", name: "Cross repo effort" }], assignments: { [tabs[0].key]: "custom" } };
  assert.equal(jumpTargets(tabs, assigned, "Cross repo effort")[0].tab.tab, "remote/tab1");
});
