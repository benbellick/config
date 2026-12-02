import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { test } from "node:test";
import vm from "node:vm";
import { latestAttentionAgent } from "../mods/board-navigation/attention.js";

const navigationSource = (await readFile(new URL("../mods/board-navigation/main.js", import.meta.url), "utf8"))
  .replace(/^import .+;\n/gm, "")
  .replace("export default class BoardNavigation", "class BoardNavigation") + "\nBoardNavigation;";

function fixture({ agents = [], layout = "taskwarrior-terminals", checking = false, commands = [] } = {}) {
  const calls = [];
  const notifications = [];
  const Navigation = vm.runInNewContext(navigationSource, {
    View: class {},
    latestAttentionAgent,
    agents: () => agents,
    shared: () => layout,
    checking: () => checking,
    nextCommand: () => commands.length ? Promise.resolve(commands.shift()) : new Promise(() => {}),
    run: (command, args) => calls.push([command, JSON.parse(JSON.stringify(args))]),
    notify: notification => notifications.push(notification.title),
  });
  return { navigation: new Navigation(), calls, notifications };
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

test("the board switches to Terminals before focusing the exact remote agent address", () => {
  const { navigation, calls, notifications } = fixture({
    layout: "taskwarrior-board",
    agents: [agent("t1", "blocked", 10), agent("workspace-benbellick/t1", "done", 20)],
  });
  navigation.focusAttention();
  assert.deepEqual(calls, [
    ["layout.switch", { name: "taskwarrior-terminals" }],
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

test("the shortcut reaches the shared navigation in both custom layouts without a terminal override", async () => {
  const keys = JSON.parse(await readFile(new URL("../keys.json", import.meta.url), "utf8"));
  assert.equal(keys.global["cmd-shift-a"], "board-navigation.attention");
  for (const layout of ["taskwarrior-board", "taskwarrior-terminals"]) {
    assert.equal(keys[`layout:${layout}`]?.["cmd-shift-a"], undefined);
    const source = await readFile(new URL(`../layouts/${layout}.json`, import.meta.url), "utf8");
    assert.match(source, /"mod": "board-navigation"/);
  }
  assert.equal(keys.terminal?.["cmd-shift-a"], undefined);
});
