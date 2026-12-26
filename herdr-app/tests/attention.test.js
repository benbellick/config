import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { test } from "node:test";
import vm from "node:vm";
import { latestAttentionAgent } from "../mods/board-navigation/attention.js";

const navigationSource = (await readFile(new URL("../mods/board-navigation/main.js", import.meta.url), "utf8"))
  .replace(/^import .+;\n/gm, "")
  .replace("export default class BoardNavigation", "class BoardNavigation") + "\nBoardNavigation;";

function fixture({ agents = [], layout = "taskwarrior-terminals", checking = false, commands = [], returnLayout } = {}) {
  const calls = [];
  const notifications = [];
  const overlays = [];
  const Navigation = vm.runInNewContext(navigationSource, {
    View: class {},
    latestAttentionAgent,
    agents: () => agents,
    shared: key => key === "layout" ? layout : returnLayout,
    setShared: (_key, value) => { returnLayout = value; },
    checking: () => checking,
    nextCommand: () => commands.length ? Promise.resolve(commands.shift()) : new Promise(() => {}),
    run: (command, args) => calls.push([command, JSON.parse(JSON.stringify(args))]),
    notify: notification => notifications.push(notification.title),
    openOverlay: options => overlays.push(JSON.parse(JSON.stringify(options))),
    h_flex: element,
    theme: () => ({}),
    window: () => ({ platform: "linux" }),
    watchForkRequests() {},
  });
  return { navigation: new Navigation(), calls, notifications, overlays };
}

function element() {
  const node = { children: [], properties: {}, handlers: {} };
  const proxy = new Proxy({}, { get(_target, name) {
    if (name === "node") return node;
    if (name === "child") return child => { node.children.push(child); return proxy; };
    if (name === "children") return children => { node.children.push(...children); return proxy; };
    if (name === "when") return (condition, callback) => condition ? callback(proxy) : proxy;
    return (...args) => { (name.startsWith("on_") ? node.handlers : node.properties)[name] = args; return proxy; };
  } });
  return proxy;
}

const agent = (address, status, seq) => ({ address, status, seq });

test("attention chooses the most recent blocked or done agent regardless of status priority or pinning", () => {
  const blocked = { ...agent("t1", "blocked", 10), pinned: true };
  const done = agent("workspace-benbellick/t2", "done", 20);
  const agents = [blocked, done, agent("t3", "working", 30), agent("t4", "idle", 40)];
  const original = [...agents];
  assert.equal(latestAttentionAgent(agents), done);
  assert.deepEqual(agents, original);
  assert.equal(latestAttentionAgent([done, agent("t5", "blocked", 50)]).address, "t5");
});

test("empty lists and agents that do not need attention have no target", () => {
  assert.equal(latestAttentionAgent([]), null);
  assert.equal(latestAttentionAgent([agent("t1", "working", 10), agent("t2", "idle", 20)]), null);
});

test("equal sequence numbers retain model order and a focused blocked agent remains eligible", () => {
  const first = { ...agent("t1", "blocked", 10), focused: true };
  assert.equal(latestAttentionAgent([first, agent("t2", "done", 10)]), first);
});

test("Tasks switches to work-group Terminals before focusing the exact remote agent address", () => {
  const { navigation, calls, notifications } = fixture({
    layout: "taskwarrior-board",
    agents: [agent("t1", "blocked", 10), agent("workspace-benbellick/t1", "done", 20)],
  });
  navigation.focusAttention();
  assert.deepEqual(calls, [
    ["layout.switch", { name: "work-groups-preview" }],
    ["agent.focus", { terminal: "workspace-benbellick/t1" }],
  ]);
  assert.deepEqual(notifications, []);
});

test("Terminals focuses the target without changing layouts", () => {
  const { navigation, calls } = fixture({ agents: [agent("t1", "blocked", 1)] });
  navigation.focusAttention();
  assert.deepEqual(calls, [["agent.focus", { terminal: "t1" }]]);
});

test("no target leaves the board and focus unchanged and explains why", () => {
  const { navigation, calls, notifications } = fixture({ layout: "taskwarrior-board" });
  navigation.focusAttention();
  assert.deepEqual(calls, []);
  assert.deepEqual(notifications, ["No agents need attention"]);
});

test("the shown navigation listens for attention commands and checks start no listener", async () => {
  const { navigation, calls } = fixture({
    agents: [agent("t1", "blocked", 1)], commands: ["unknown", "attention"],
  });
  let listeners = 0;
  navigation.init({}, { spawn: callback => { listeners++; callback(); } });
  await new Promise(setImmediate);
  assert.equal(listeners, 1);
  assert.deepEqual(calls, [["agent.focus", { terminal: "t1" }]]);
  fixture({ checking: true }).navigation.init({}, { spawn: () => assert.fail("Started a listener during check") });
});

test("the toggle switches Tasks back to work groups and both terminal layouts into Tasks", () => {
  for (const layout of ["taskwarrior-board", "work-groups-preview", "taskwarrior-terminals"]) {
    const { navigation, calls } = fixture({ layout });
    navigation.toggleView();
    assert.deepEqual(calls, [["layout.switch", { name: layout === "taskwarrior-board" ? "work-groups-preview" : "taskwarrior-board" }]]);
  }
});

test("the Terminals tab opens work groups even from the selected legacy terminal view", () => {
  for (const layout of ["taskwarrior-board", "taskwarrior-terminals", "work-groups-preview"]) {
    const { navigation, calls } = fixture({ layout });
    const tabs = navigation.render({}).node.children;
    tabs[0].node.handlers.on_click[0]();
    assert.deepEqual(calls, layout === "work-groups-preview" ? [] : [["layout.switch", { name: "work-groups-preview" }]]);
  }
});

test("the shown navigation receives toggle commands", async () => {
  const { navigation, calls } = fixture({ layout: "taskwarrior-board", commands: ["toggle-view"] });
  navigation.init({}, { spawn: callback => callback() });
  await new Promise(setImmediate);
  assert.deepEqual(calls, [["layout.switch", { name: "work-groups-preview" }]]);
});

test("quick jump opens the tab/pane search overlay and Cmd+P keeps the shipped picker outside custom layouts", async () => {
  const { navigation, overlays } = fixture({ commands: ["quick-jump"] });
  navigation.init({}, { spawn: callback => callback() });
  await new Promise(setImmediate);
  assert.deepEqual(overlays, [{ mod: "work-groups", kind: "dialog", width: 620, height: 520, props: { mode: "jump" } }]);
  const keys = JSON.parse(await readFile(new URL("../keys.json", import.meta.url), "utf8"));
  assert.equal(keys.global["cmd-p"], "mod.open:picker");
  assert.equal(keys.global["cmd-k"], "app.palette");
  for (const name of ["work-groups-preview", "taskwarrior-board", "taskwarrior-terminals"]) {
    assert.equal(keys[`layout:${name}`]["cmd-p"], "board-navigation.quick-jump");
  }
  assert.equal(keys.terminal?.["cmd-p"], undefined);
  for (const shortcut of ["ctrl-tab", "ctrl-shift-tab", "cmd-shift-]", "cmd-shift-["]) {
    assert.equal(keys["layout:work-groups-preview"][shortcut], undefined);
  }
  assert.equal(keys.global["ctrl-tab"], "tab.next");
});

test("repo spaces stays selected across Tasks, attention routing, and space search", async () => {
  const { navigation, calls } = fixture({ layout: "taskwarrior-board", returnLayout: "repo-spaces", agents: [agent("remote/t1", "done", 1)] });
  navigation.toggleView();
  navigation.focusAttention();
  assert.deepEqual(calls, [
    ["layout.switch", { name: "repo-spaces" }],
    ["layout.switch", { name: "repo-spaces" }],
    ["agent.focus", { terminal: "remote/t1" }],
  ]);
  const current = fixture({ layout: "repo-spaces", commands: ["quick-jump"] });
  current.navigation.init({}, { spawn: callback => callback() });
  await new Promise(setImmediate);
  assert.equal(current.overlays[0].mod, "repo-spaces");
  const oldView = fixture({ layout: "work-groups-preview", returnLayout: "repo-spaces" });
  oldView.navigation.init({}, { spawn: callback => callback() });
  assert.equal(oldView.navigation.terminalLayout(), "work-groups-preview");
});

test("repo spaces keys start spaces and tabs through the fixed-folder launcher", async () => {
  const keys = JSON.parse(await readFile(new URL("../keys.json", import.meta.url), "utf8"));
  assert.equal(keys["layout:repo-spaces"]["cmd-n"], "repo-spaces.new-space");
  assert.equal(keys["layout:repo-spaces"]["cmd-t"], "repo-spaces.new-tab");
  assert.equal(keys["layout:repo-spaces"]["cmd-p"], "board-navigation.quick-jump");
  const source = await readFile(new URL("../layouts/repo-spaces.json", import.meta.url), "utf8");
  assert.match(source, /"mod": "board-navigation"/);
});

test("the shortcuts reach shared navigation in all three layouts without terminal overrides", async () => {
  const keys = JSON.parse(await readFile(new URL("../keys.json", import.meta.url), "utf8"));
  assert.equal(keys.global["cmd-shift-a"], "board-navigation.attention");
  assert.equal(keys.global["cmd-shift-t"], "board-navigation.toggle-view");
  for (const layout of ["taskwarrior-board", "taskwarrior-terminals", "work-groups-preview"]) {
    assert.equal(keys[`layout:${layout}`]?.["cmd-shift-a"], undefined);
    assert.equal(keys[`layout:${layout}`]?.["cmd-shift-t"], undefined);
    const source = await readFile(new URL(`../layouts/${layout}.json`, import.meta.url), "utf8");
    assert.match(source, /"mod": "board-navigation"/);
  }
  assert.equal(keys.terminal?.["cmd-shift-a"], undefined);
  assert.equal(keys.terminal?.["cmd-shift-t"], undefined);
});
