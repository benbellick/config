import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { mkdtemp, mkdir, readFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import path from "node:path";
import { promisify } from "node:util";
import { test } from "node:test";
import { attentionStorageKey, attentionTabs, changeUnread, generalSessions, isUnread, launchArguments, machineGroups, readFolders, resolveFolder, sessionSpaces, storageKey, readAttention } from "../mods/repo-spaces/model.js";

import { isUnread as oldIsUnread, markUnread as oldMarkUnread, readState, sessionEntries, storageKey as oldStorageKey, tabEntries } from "../mods/work-groups/model.js";

const ready = [{ name: null, layout: "ready" }, { name: "remote", layout: "ready" }];
const space = (id, folder, machine = null) => ({ id, folder, machine, name: id, tabs: [{ id: `${id}-tab`, name: "1", active: true }], active: id === "one" });

test("machine and projected session root determine grouping regardless of live working directories", () => {
  const spaces = [space("one", "/repo"), space("two", "/repo"), space("remote/three", "/repo", "remote")];
  const before = machineGroups(ready, spaces);
  spaces[0].cwd = "/worktrees/repo/task-one";
  spaces[0].branch = "task-one";
  spaces[0].tabs[0].cwd = "/another/repo";
  assert.deepEqual(machineGroups(ready, spaces).map(machine => machine.folders.map(folder => folder.key)), before.map(machine => machine.folders.map(folder => folder.key)));
  assert.equal(before[0].folders[0].spaces.length, 2);
  assert.equal(before[1].folders[0].spaces.length, 1);
  assert.notEqual(before[0].folders[0].key, before[1].folders[0].key);
});

test("saved empty groups survive and offline or unknown machines keep their spaces", () => {
  const folders = [{ machine: "remote", folder: "/empty" }];
  const groups = machineGroups([{ name: "remote", layout: "unavailable" }], [space("legacy", "", "old")], folders);
  assert.equal(groups[0].folders[0].folder, "/empty");
  assert.equal(groups[0].folders[0].spaces.length, 0);
  assert.equal(groups[1].layout, "unavailable");
  assert.equal(groups[1].folders[0].folder, "");
});

test("Pi session roots replace obsolete native folders and ignore tool and foreground working directories", () => {
  const spaces = [space("one", "/old/substrait-go")];
  const panes = [{ pane: "p1", tab: "one-tab", terminal: "t1", cwd: "/pool/worktree", program: { agent: true } }];
  const terminals = [{ address: "t1", state: "live", foreground: { pid: 10, cwd: "/mutable/directory" }, labels: {
    "taskwarrior.pi.session": JSON.stringify({ pid: 10, session: { id: "pi1", cwd: "/dd/dd-source" } }),
  } }];
  assert.equal(sessionSpaces(spaces, panes, terminals)[0].folder, "/dd/dd-source");
  panes[0].cwd = "/other/worktree"; terminals[0].foreground.cwd = "/other";
  assert.equal(sessionSpaces(spaces, panes, terminals)[0].folder, "/dd/dd-source");
  terminals[0].foreground.pid = 99;
  assert.equal(sessionSpaces(spaces, panes, terminals)[0].folder, "", "A stale label cannot supply a root");
});

test("legacy tabs with different Pi roots appear in their own groups while shell tabs inherit a unique root", () => {
  const spaces = [space("one", "/stale")];
  spaces[0].tabs.push({ id: "other", active: false }, { id: "shell", active: false });
  const panes = [
    { tab: "one-tab", terminal: "t1", program: { agent: true } },
    { tab: "other", terminal: "t2", program: { agent: true } },
  ];
  const terminals = ["t1", "t2"].map((address, index) => ({ address, state: "live", foreground: { pid: index }, labels: {
    "taskwarrior.pi.session": JSON.stringify({ pid: index, session: { id: String(index), cwd: index ? "/config" : "/dd-source" } }),
  } }));
  const result = sessionSpaces(spaces, panes, terminals);
  assert.deepEqual(result.map(row => row.folder), ["/dd-source", "/config", ""]);
  assert.equal(new Set(result.map(row => row.rowId)).size, 3);
  assert.deepEqual(result.filter(row => row.active).map(row => row.folder), ["/dd-source"]);
  assert.equal(sessionSpaces(spaces, panes.slice(0, 1), terminals)[0].tabs.length, 3);
});

test("folder storage rejects invalid values and deduplicates locations", () => {
  assert.deepEqual(readFolders(null), []);
  assert.deepEqual(readFolders({ version: 2, folders: [] }), []);
  assert.deepEqual(readFolders({ version: 1, folders: [null, {}, { machine: null, folder: "relative" }, { machine: 2, folder: "/repo" }, ...Array(2).fill({ machine: null, folder: "/repo" })] }), [{ machine: null, folder: "/repo" }]);
});

test("space launches explicitly route to the chosen machine and folder with no prompt", () => {
  assert.deepEqual(launchArguments(null, "/repo with spaces", " Work ", ready), { machine: "", folder: "/repo with spaces", name: "Work", argv: ["pi"] });
  assert.equal(launchArguments("remote", "/repo", "Work", ready).machine, "remote");
  assert.throws(() => launchArguments("offline", "/repo", "Work", ready), /unavailable/);
  assert.throws(() => launchArguments(null, "~/repo", "Work", ready), /absolute/);
  for (const name of ["", "x".repeat(101), "one\ntwo"]) assert.throws(() => launchArguments(null, "/repo", name, ready), /space name/);
});

test("folder resolution runs on the target machine and treats shell syntax as literal input", async () => {
  const calls = [];
  const exec = async (...args) => { calls.push(args); return { code: 0, stdout: "/remote/home/repo\n" }; };
  assert.equal(await resolveFolder(exec, "remote", "~/repo"), "/remote/home/repo");
  assert.deepEqual(calls[0][2], { on: "remote" });
  assert.equal(calls[0][1].at(-1), "~/repo");
  for (const value of ["repo", "~someone/repo", "/one\ntwo"]) await assert.rejects(resolveFolder(exec, null, value), /path/);
  await assert.rejects(resolveFolder(async () => ({ code: 1 }), null, "/absent"), /Cannot open/);
});

test("real directory validation supports spaces and quotes without executing substitutions", async t => {
  const root = await mkdtemp(path.join(tmpdir(), "repo-spaces-"));
  t.after(() => rm(root, { recursive: true, force: true }));
  const folder = path.join(root, "repo ' $(false); literal");
  await mkdir(folder);
  const exec = async (command, args) => ({ code: 0, ...(await promisify(execFile)(command, args)) });
  assert.equal(await resolveFolder(exec, null, folder), await resolveFolder(exec, null, `${folder}/.`));
  assert.equal(await resolveFolder(exec, null, "~"), process.env.HOME);
});

const moduleUrl = source => `data:text/javascript;base64,${Buffer.from(source).toString("base64")}`;
const stubs = moduleUrl(`
  export class View {}
  export const model = { props: null };
  function element() {
    const tree = { properties: {}, handlers: {}, children: [] };
    const proxy = new Proxy({}, { get(_target, name) {
      if (name === "tree") return tree;
      if (name === "child") return child => { tree.children.push(child); return proxy; };
      if (name === "children") return children => { tree.children.push(...children); return proxy; };
      if (name === "when") return (condition, callback) => condition ? callback(proxy) : proxy;
      return (...args) => { (name.startsWith("on_") ? tree.handlers : tree.properties)[name] = args; return proxy; };
    } }); return proxy;
  }
  export const div = element, h_flex = element, v_flex = element;
  export const ScrollHandle = { new: () => ({ items: [], scroll_to_item(index) { this.items.push(index); } }) };
  export const InputState = { new: options => ({ text: options.value || "", events: {}, on(event, fn) { this.events[event] = fn; }, focus() {}, value() { return this.text; }, release() {} }) };
  export const Input = { new: element };
  export const props = () => model.props, checking = () => model.checking, theme = () => ({}), home = () => "/home/local";
  export const machines = () => model.machines, spaces = () => model.spaces, panes = () => model.panes, terminals = () => model.terminals, agents = () => model.agents;
  export const shared = key => model.shared[key], setShared = (key, value) => { model.writes.push(key); model.shared[key] = value; };
  export const run = (command, args) => model.commands.push([command, args]);
  export const openOverlay = value => model.overlays.push(value), closeOverlay = id => model.closed.push(id);
  export const notify = value => model.notices.push(value), nextCommand = () => new Promise(() => {});
  export const exec = (...args) => { model.execCalls.push(args); return model.exec(...args); };
`);
let source = await readFile(new URL("../mods/repo-spaces/main.js", import.meta.url), "utf8");
for (const name of ["gpui-kit", "gpui-base", "herdr"]) source = source.replace(`from "${name}"`, `from "${stubs}"`);
source = source.replace('from "./model.js"', `from "${new URL("../mods/repo-spaces/model.js", import.meta.url).href}"`);
const { default: RepoSpaces } = await import(moduleUrl(source));
const { model } = await import(stubs);
const nodes = element => element?.tree ? [element.tree, ...element.tree.children.flatMap(nodes)] : [];
const byId = (root, id) => nodes(root).find(node => node.properties.id?.[0] === id);
function fixture(props = null, checking = false) {
  Object.assign(model, { props, checking, machines: ready.map(machine => ({ ...machine })), spaces: [space("one", "/repo"), space("remote/two", "/repo", "remote")],
    panes: [
      { pane: "p1", tab: "one-tab", terminal: "t1", program: { agent: true } },
      { pane: "remote/p2", tab: "remote/two-tab", terminal: "remote/t2", program: { agent: true } },
    ],
    terminals: ["t1", "remote/t2"].map((address, index) => ({ address, pid: index + 1, state: "live", foreground: { pid: index + 10 },
      labels: { "taskwarrior.pi.session": JSON.stringify({ pid: index + 10, session: { id: String(index), cwd: "/repo", name: "Regular task" } }) } })),
    agents: [], shared: {}, commands: [], overlays: [], closed: [], notices: [], writes: [], execCalls: [], exec: async () => ({ code: 0, stdout: "/repo\n" }) });
  const jobs = [];
  const cx = { notify() {}, stop_propagation() {}, spawn: callback => jobs.push(callback(cx)) };
  const view = new RepoSpaces(); view.init(props, cx);
  return { view, cx, jobs };
}
const click = (root, id, cx) => { const node = byId(root, id); assert.ok(node, id); node.handlers.on_click[0]({}, cx); };

test("the sidebar renders exact local and remote spaces without touching processes or storage", () => {
  const { view, cx } = fixture(null, true);
  const root = view.render(cx);
  assert.ok(byId(root, "repo-space-one"));
  assert.ok(byId(root, "repo-space-remote/two"));
  assert.deepEqual(model.execCalls, []);
  assert.deepEqual(model.writes, []);
  click(root, "repo-space-remote/two", cx);
  assert.deepEqual(model.commands.at(-1), ["tab.select", { id: "remote/two-tab" }]);
});

test("new space forms verify the machine directory and route Pi exactly once", async () => {
  const { view, cx, jobs } = fixture({ mode: "new", machine: "remote", folder: "/repo", overlay: "dialog" });
  view.nameInput.text = "Investigation";
  view.submit(cx); view.submit(cx);
  await Promise.all(jobs);
  assert.deepEqual(model.commands, [["space.new", { machine: "remote", folder: "/repo", name: "Investigation", argv: ["pi"] }]]);
  assert.deepEqual(model.execCalls[0][2], { on: "remote" });
  assert.deepEqual(model.closed, ["dialog"]);
});

test("adding a folder starts no process and preserves other saved folders", async () => {
  const { view, cx, jobs } = fixture({ mode: "folder", machine: null, overlay: "dialog" });
  model.shared[storageKey] = { version: 1, folders: [{ machine: "remote", folder: "/other" }] };
  view.input.text = "~/repo";
  view.submit(cx); await Promise.all(jobs);
  assert.deepEqual(model.commands, []);
  assert.equal(model.shared[storageKey].folders.length, 2);
});

test("offline machines, failed paths, closed dialogs, and check mode cannot launch Pi", async () => {
  for (const scenario of ["offline", "bad-path", "closed", "checking", "disconnect"]) {
    const { view, cx, jobs } = fixture({ mode: "new", machine: "remote", folder: "/repo" }, scenario === "checking");
    view.nameInput.text = "Work";
    if (scenario === "offline") model.machines[1].layout = "unavailable";
    if (scenario === "bad-path") model.exec = async () => ({ code: 1 });
    if (scenario === "disconnect") model.exec = async () => { model.machines[1].layout = "unavailable"; return { code: 0, stdout: "/repo\n" }; };
    view.submit(cx);
    if (scenario === "closed") view.close();
    await Promise.all(jobs);
    assert.deepEqual(model.commands, [], scenario);
    assert.deepEqual(model.writes, [], scenario);
  }
});

test("new tabs open a shell in the Pi session root and qualified native space", () => {
  const { view } = fixture();
  model.spaces[0].active = false; model.spaces[1].active = true;
  model.spaces[1].cwd = "/worktrees/task";
  view.newTab();
  assert.deepEqual(model.commands, [["tab.new", { space: "remote/two", folder: "/repo" }]]);
  model.terminals[1].labels = {};
  view.newTab();
  assert.equal(model.commands.length, 1);
  assert.match(model.notices.at(-1).body, /absolute/);
});

test("the tab bar plus button opens a shell without launching Pi", () => {
  const { view, cx } = fixture({ mode: "header" });
  click(view.render(cx), "new-shell-tab", cx);
  assert.deepEqual(model.commands, [["tab.new", { space: "one", folder: "/repo" }]]);
});

test("the tab bar PRs button toggles the existing conversation PR panel without changing focus", () => {
  const { view, cx } = fixture({ mode: "header" });
  const root = view.render(cx);
  click(root, "session-prs-toggle", cx);
  click(root, "session-prs-toggle", cx);
  assert.deepEqual(model.commands, [
    ["layout.toggle", { id: "panel" }],
    ["layout.toggle", { id: "panel" }],
  ]);
  assert.deepEqual(model.writes, []);
});

test("the repo-spaces side panel uses session PRs and excludes Files and Changes", async () => {
  const layout = JSON.parse(await readFile(new URL("../layouts/repo-spaces.json", import.meta.url), "utf8"));
  const flatten = node => [node, ...(node.children || []).flatMap(flatten)];
  const elements = flatten(layout);
  const panel = elements.find(node => node.id === "panel");
  assert.equal(panel.content.mod, "session-prs");
  assert.equal(panel.hidden, true);
  assert.equal(elements.some(node => ["files", "changes"].includes(node.content?.mod)), false);
});

test("stale space controls do not focus or rename a replacement space", () => {
  const { view, cx } = fixture();
  const root = view.render(cx);
  model.spaces = [];
  click(root, "repo-space-one", cx);
  click(root, "rename-space-one", cx);
  assert.deepEqual(model.commands, []);
});

function installGeneralSessions() {
  model.panes = [
    { pane: "p-config", tab: "one-tab", terminal: "t1", status: "done", program: { agent: true } },
    { pane: "remote/p-dd", tab: "remote/two-tab", terminal: "remote/t2", status: "blocked", program: { agent: true } },
  ];
  model.terminals = model.panes.map((pane, index) => ({ address: pane.terminal, pid: index + 1, foreground: { pid: index + 10 }, state: "live",
    labels: { "taskwarrior.pi.session": JSON.stringify({ pid: index + 10, session: { id: String(index), cwd: "/repo", name: index ? "General DataDog Questions" : "General Config (fork)" } }) } }));
}

test("General Config and General Datadog stay above folder groups without duplicating their single-tab spaces", () => {
  const { view, cx } = fixture();
  installGeneralSessions();
  const root = view.render(cx);
  assert.ok(byId(root, "general-sessions"));
  assert.ok(byId(root, "general-session-p-config"));
  assert.ok(byId(root, "general-session-remote/p-dd"));
  assert.equal(byId(root, "repo-space-one"), undefined);
  assert.equal(byId(root, "repo-space-remote/two"), undefined);
  click(root, "general-session-remote/p-dd", cx);
  assert.deepEqual(model.commands, [["pane.focus", { pane: "remote/p-dd" }]]);
  model.spaces[0].tabs.push({ id: "other", name: "Another task" });
  assert.ok(byId(view.render(cx), "repo-space-one"), "Other tabs stay accessible in their folder");
});

test("focusing a space reveals its root group and expands it", () => {
  const { view, cx } = fixture();
  view.render(cx);
  model.spaces[0].active = false; model.spaces[1].active = true;
  view.folded.add(JSON.stringify(["remote", "/repo"]));
  view.render(cx);
  assert.equal(view.folded.has(JSON.stringify(["remote", "/repo"])), false);
  assert.equal(view.scroll.items.at(-1), 3);
});

test("general shortcuts recheck process and conversation identity before focusing", () => {
  const { view, cx } = fixture();
  installGeneralSessions();
  const root = view.render(cx);
  model.terminals[0].foreground.pid = 999;
  click(root, "general-session-p-config", cx);
  assert.deepEqual(model.commands, []);
  assert.match(model.notices.at(-1).title, /session changed/);
  model.terminals[1].state = "exited";
  assert.deepEqual(generalSessions(model.spaces, model.panes, model.terminals), []);
});

test("general shortcuts also support explicit pane names without Pi labels and ignore ordinary agents", () => {
  fixture(); installGeneralSessions();
  model.terminals.forEach(terminal => terminal.labels = {});
  model.panes[0].name = "General Config";
  model.panes[1].name = "Regular feature";
  assert.deepEqual(generalSessions(model.spaces, model.panes, model.terminals).map(session => session.name), ["General Config"]);
});

test("unread state and session identities remain compatible with the old work-groups view", () => {
  const { view } = fixture();
  const oldTabs = tabEntries(sessionEntries(model.spaces, model.panes, model.agents, model.terminals, {}, { preservePanes: true }));
  const tabs = attentionTabs(model.spaces, model.panes, model.terminals, model.agents);
  assert.equal(attentionStorageKey, oldStorageKey);
  assert.deepEqual(tabs.map(tab => [tab.key, tab.members.map(member => member.key)]), oldTabs.map(tab => [tab.key, tab.members.map(member => member.key)]));
  const oldState = oldMarkUnread({ ...readState(), groups: [{ id: "keep", name: "Keep" }], names: { keep: "Unchanged" } }, oldTabs[0]);
  model.shared[attentionStorageKey] = oldState;
  assert.equal(isUnread(tabs[0], view.attention()), true);
  const next = changeUnread(view.attention(), [tabs[1]], true);
  assert.equal(oldIsUnread(oldTabs[0], readState(next)), true);
  assert.equal(oldIsUnread(oldTabs[1], readState(next)), true);
  assert.deepEqual(next.groups, oldState.groups);
  assert.deepEqual(next.names, oldState.names);
});

test("tab unread toggles persist without focusing or clearing on redraw, and folder counts roll up", () => {
  const { view, cx } = fixture({ mode: "header" });
  model.panes[0].focused = true;
  model.props = null; view.render(cx);
  model.props = { mode: "header" };
  let stopped = false;
  click(view.render(cx), "tab-unread-one-tab", { ...cx, stop_propagation() { stopped = true; } });
  assert.equal(stopped, true);
  const entry = view.attentionTabs()[0];
  assert.equal(isUnread(entry, view.attention()), true);
  assert.deepEqual(model.commands, []);
  model.props = null;
  let root = view.render(cx); view.render(cx);
  assert.equal(isUnread(entry, view.attention()), true);
  assert.ok(byId(root, `folder-unread-${JSON.stringify([null, "/repo"])}`));
  const reloaded = new RepoSpaces(); reloaded.init(null, cx);
  assert.equal(isUnread(reloaded.attentionTabs()[0], reloaded.attention()), true);
  click(root, "space-unread-one", cx);
  root = view.render(cx);
  assert.equal(isUnread(entry, view.attention()), false);
  assert.equal(byId(root, `folder-unread-${JSON.stringify([null, "/repo"])}`), undefined);
});

test("General sessions can be marked unread without opening them and clear when opened", () => {
  const { view, cx } = fixture(); installGeneralSessions();
  model.shared[attentionStorageKey] = changeUnread(view.attention(), view.attentionTabs(), false);
  click(view.render(cx), "general-unread-p-config", cx);
  const config = view.attentionTabs().find(tab => tab.tab === "one-tab");
  assert.equal(isUnread(config, view.attention()), true);
  assert.deepEqual(model.commands, []);
  view.render(cx);
  assert.equal(isUnread(config, view.attention()), true);
  click(view.render(cx), "general-session-p-config", cx);
  assert.equal(isUnread(config, view.attention()), false);
  assert.deepEqual(model.commands, [["pane.focus", { pane: "p-config" }]]);
});

test("opening a remote tab clears its split panes while preserving unread marks elsewhere", () => {
  const { view, cx } = fixture({ mode: "header" });
  model.panes.push({ pane: "remote/shell", tab: "remote/two-tab", terminal: "remote/shell", program: { agent: false } });
  const tabs = view.attentionTabs();
  model.shared[attentionStorageKey] = changeUnread(readAttention(null), tabs, true);
  const remote = tabs[1];
  model.shared[attentionStorageKey] = changeUnread(view.attention(), [remote.members[1]], true);
  model.spaces[0].active = false; model.spaces[1].active = true;
  click(view.render(cx), "repo-tab-remote/two-tab", cx);
  assert.equal(isUnread(remote, view.attention()), false);
  assert.equal(isUnread(tabs[0], view.attention()), true);
  assert.deepEqual(model.commands, [["tab.select", { id: "remote/two-tab" }]]);
});

test("new completed turns become unread and external focus changes mark them read", () => {
  const { view, cx } = fixture();
  model.agents = [{ pane: "p1", status: "done", seq: 10 }, { pane: "remote/p2", status: "done", seq: 20 }];
  assert.equal(view.unreadCount(view.attentionTabs()), 2);
  model.panes[1].focused = true;
  view.render(cx);
  assert.equal(view.unreadCount(view.attentionTabs()), 1);
  model.agents[1].seq = 21;
  assert.equal(view.unreadCount(view.attentionTabs()), 2);
});

test("focus-to-read updates do not request a re-render during the render phase", () => {
  const { view, cx } = fixture();
  model.agents = [{ pane: "remote/p2", status: "done", seq: 20 }];
  model.panes[1].focused = true;
  const renderContext = { ...cx, notify() { assert.fail("cx.notify() is forbidden during render"); } };
  assert.doesNotThrow(() => view.render(renderContext));
  assert.equal(view.unreadCount(view.attentionTabs()), 0);
  assert.doesNotThrow(() => view.render(renderContext));
});

test("folder clicks use the event context instead of the captured render context", () => {
  const { view, cx } = fixture();
  const root = view.render({ ...cx, notify() { assert.fail("Used the render context in a click handler"); } });
  const key = JSON.stringify([null, "/repo"]);
  let notifications = 0;
  click(root, `fold-${key}`, { ...cx, notify() { notifications++; } });
  assert.equal(view.folded.has(key), true);
  assert.equal(notifications, 1);
});

test("stale unread buttons cannot affect a replaced process and checks cannot write unread state", () => {
  const { view, cx } = fixture({ mode: "header" });
  const root = view.render(cx);
  model.terminals[0].foreground.pid = 999;
  click(root, "tab-unread-one-tab", cx);
  assert.deepEqual(model.writes, []);
  assert.match(model.notices.at(-1).title, /session changed/);
  const checked = fixture({ mode: "header" }, true);
  click(checked.view.render(checked.cx), "tab-unread-one-tab", checked.cx);
  assert.deepEqual(model.writes, []);
});

test("space search follows saved folders and opening preserves its qualified identity", () => {
  const { view } = fixture({ mode: "jump", overlay: "jump" });
  view.search.text = "remote";
  assert.deepEqual(view.matchingSpaces().map(space => space.id), ["remote/two"]);
  view.openSpace(view.matchingSpaces()[0]);
  assert.deepEqual(model.commands, [["layout.switch", { name: "repo-spaces" }], ["tab.select", { id: "remote/two-tab" }]]);
  assert.deepEqual(model.closed, ["jump"]);
});
