import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { test } from "node:test";
import { createGroup, isStandalone, isUnread, markUnread, readState, storageKey } from "../mods/work-groups/model.js";
import { worktreeGroups } from "../mods/work-groups/worktrees.js";
import { workGroups } from "../mods/work-groups/model.js";
import { repositoryCacheKey } from "../mods/work-groups/repos.js";

const moduleUrl = source => `data:text/javascript;base64,${Buffer.from(source).toString("base64")}`;
const stubs = moduleUrl(`
  export class View {}
  export const model = { props: null, checking: false, spaces: [], panes: [], terminals: [], agents: [], shared: {}, commands: [], overlays: [], closed: [], notices: [], writes: [] };
  function element(kind) {
    const tree = { kind, properties: {}, handlers: {}, children: [] };
    const proxy = new Proxy({}, { get(_target, name) {
      if (name === "tree") return tree;
      if (name === "child") return child => { tree.children.push(child); return proxy; };
      if (name === "children") return children => { tree.children.push(...children); return proxy; };
      if (name === "when") return (condition, callback) => condition ? callback(proxy) : proxy;
      return (...args) => { (name.startsWith("on_") ? tree.handlers : tree.properties)[name] = args; return proxy; };
    } });
    return proxy;
  }
  export const div = () => element("div"), svg = () => element("svg"), h_flex = () => element("row"), v_flex = () => element("column");
  export const ScrollHandle = { new: () => ({ items: [], scroll_to_item(index) { this.items.push(index); } }) };
  export const InputState = { new: options => ({ text: options.value || "", events: {}, on(event, callback) { this.events[event] = callback; }, focus() {}, value() { return this.text; }, set_value(value) { this.text = value; }, release() {} }) };
  export const Input = { new: () => element("Input") };
  export const props = () => model.props, checking = () => model.checking, theme = () => ({}), settings = () => ({ zoom: 1 });
  export const spaces = () => model.spaces, panes = () => model.panes, terminals = () => model.terminals, agents = () => model.agents;
  export const shared = key => model.shared[key], setShared = (key, value) => { model.writes.push(key); model.shared[key] = value; };
  export const run = (command, args) => model.commands.push([command, args]), setAgentOrder = () => {};
  export const openOverlay = value => model.overlays.push(value), closeOverlay = id => model.closed.push(id);
  export const notify = value => model.notices.push(value), nextCommand = () => new Promise(() => {});
  export const exec = (...args) => { model.execCalls.push(args); return model.exec(...args); };
  export const layout = () => model.layout;
  export const machines = () => model.machineList || [{ name: null, layout: "ready" }, { name: "remote", layout: "ready" }];
`);
let source = await readFile(new URL("../mods/work-groups/main.js", import.meta.url), "utf8");
for (const name of ["gpui-kit", "gpui-base", "herdr"]) source = source.replace(`from "${name}"`, `from "${stubs}"`);
source = source.replace('from "./model.js"', `from "${new URL("../mods/work-groups/model.js", import.meta.url).href}"`);
source = source.replace('from "./repos.js"', `from "${new URL("../mods/work-groups/repos.js", import.meta.url).href}"`);
source = source.replace('from "./drag.js"', `from "${new URL("../mods/work-groups/drag.js", import.meta.url).href}"`);
source = source.replace('from "./worktrees.js"', `from "${new URL("../mods/work-groups/worktrees.js", import.meta.url).href}"`);
source = source.replace('from "./jump.js"', `from "${new URL("../mods/work-groups/jump.js", import.meta.url).href}"`);
const { default: WorkGroups } = await import(moduleUrl(source));
const { model } = await import(stubs);
const elements = element => element?.tree ? [element.tree, ...element.tree.children.flatMap(elements)] : [];
const byId = (element, id) => elements(element).find(node => node.properties.id?.[0] === id);
const text = element => element?.tree ? element.tree.children.map(text).join(" ") : typeof element === "string" ? element : "";
function click(root, id, cx) {
  const node = byId(root, id); assert.ok(node, id);
  node.handlers.on_click[0]({}, cx);
}

function fixture(props = null, checking = false, configure = () => {}) {
  Object.assign(model, { props, checking, machineList: null, shared: {}, commands: [], overlays: [], closed: [], notices: [], writes: [],
    spaces: [
      { id: "s1", name: "Project", machine: null, tabs: [{ id: "tab1", name: "1" }] },
      { id: "remote/s2", name: "Project", machine: "remote", tabs: [{ id: "remote/tab2", name: "1" }] },
    ],
    panes: [
      { pane: "p1", tab: "tab1", terminal: "t1", focused: true, name: "Implementation", program: { agent: true } },
      { pane: "remote/p2", tab: "remote/tab2", terminal: "remote/t2", focused: false, name: "Investigation", program: { agent: true } },
    ],
    agents: [{ pane: "p1", status: "idle", seq: 1 }, { pane: "remote/p2", status: "idle", seq: 2 }],
    terminals: [{ address: "t1", pid: 10 }, { address: "remote/t2", pid: 20 }],
    layout: { id: "root", children: [{ id: "panel", hidden: true }, { id: "panel-body", active: "files" }] },
    execCalls: [], exec: () => { throw new Error("Unexpected Git lookup"); },
  });
  configure(model);
  const jobs = [];
  const cx = { focus_handle: () => ({ focus() {} }), timer: { every() {} }, notify() {}, stop_propagation() {}, spawn: callback => { jobs.push(callback(cx)); } };
  const view = new WorkGroups(); view.init(props, cx);
  return { view, cx, jobs };
}

test("the header only shows optional PR controls when the layout includes their panel", () => {
  const { view, cx } = fixture({ mode: "header" });
  assert.equal(byId(view.render(cx), "group-panel-prs"), undefined);
  model.layout.children.push({ id: "prs" });
  assert.ok(byId(view.render(cx), "group-panel-prs"));
});

test("top tabs expose unread toggles without changing focus and counts roll up to the checkout and repo", () => {
  const { view, cx } = fixture({ mode: "header" }, false, installCheckouts);
  const root = view.render(cx);
  assert.equal(text({ tree: byId(root, "tab-unread-p1") }), "○");
  assert.ok(byId(root, "tab-unread-second"));
  let stopped = false;
  click(root, "tab-unread-p1", { ...cx, stop_propagation() { stopped = true; } });
  assert.equal(stopped, true, "The unread button must not bubble into tab selection");
  const entry = view.entries().find(entry => entry.pane === "p1");
  assert.equal(isUnread(entry, view.state()), true);
  assert.equal(text({ tree: byId(view.render(cx), "tab-unread-p1") }), "●");
  model.props = null;
  const sidebar = view.render(cx), group = workGroups(view.entries(), view.state())[0];
  assert.equal(group.unread, 1);
  const section = worktreeGroups(group).find(section => section.entries.some(tab => tab.key === entry.key));
  assert.match(text({ tree: byId(sidebar, `worktree-${section.id}`) }), /1 unread/);
  assert.equal(isUnread(entry, view.state()), true, "Redrawing the focused tab preserves manual unread");
  model.props = { mode: "header" };
  click(root, "tab-unread-p1", cx);
  assert.equal(isUnread(entry, view.state()), false, "The toggle uses fresh state even before a redraw");
  assert.equal(workGroups(view.entries(), view.state())[0].unread, 0);
  assert.deepEqual(model.commands, []);
});

test("a top-tab read toggle clears all its split panes and preserves other tabs' unread flags", () => {
  const { view, cx } = fixture({ mode: "header" }, false, model => {
    installCheckouts(model);
    model.panes.push({ pane: "shell", tab: "second-tab", terminal: "shell-t", cwd: "/code/source", name: "Shell", program: { name: "zsh" } });
    model.terminals.push({ address: "shell-t", pid: 50 });
  });
  const entries = view.entries(), first = entries.find(entry => entry.pane === "p1"), second = entries.find(entry => entry.pane === "second");
  model.shared[storageKey] = markUnread(markUnread(view.state(), first), second.members.find(member => member.pane === "shell"));
  const root = view.render(cx);
  assert.equal(text({ tree: byId(root, "tab-unread-second") }), "●");
  click(root, "tab-unread-second", cx);
  assert.equal(isUnread(second, view.state()), false);
  assert.equal(isUnread(first, view.state()), true);
  assert.equal(workGroups(view.entries(), view.state())[0].unread, 1);
  assert.deepEqual(model.commands, []);
});

test("stale top-tab unread toggles cannot change a replacement session", () => {
  const { view, cx } = fixture({ mode: "header" });
  const root = view.render(cx);
  model.terminals[0].pid = 999;
  click(root, "tab-unread-p1", cx);
  assert.deepEqual(model.writes, []);
  assert.deepEqual(model.commands, []);
  assert.match(model.notices.at(-1).title, /tab changed/);
});

test("the preview sidebar lists both machines in one group and check mode writes nothing", () => {
  const { view, cx } = fixture(null, true, model => model.panes.forEach(pane => pane.cwd = "/repo"));
  const root = view.render(cx);
  assert.ok(byId(root, "work-session-p1"));
  assert.ok(byId(root, "work-session-remote/p2"));
  assert.match(text(root), /Repos → worktrees → tabs → panes/);
  assert.deepEqual(model.writes, []);
  assert.deepEqual(model.commands, []);
  assert.deepEqual(model.execCalls, []);
  assert.equal(byId(root, "general-sessions"), undefined);
});

test("marking the focused session unread neither focuses it nor clears the flag on redraw", () => {
  const { view, cx } = fixture();
  click(view.render(cx), "unread-p1", cx);
  const entry = view.entries()[0];
  assert.equal(isUnread(entry, view.state()), true);
  view.render(cx); view.render(cx);
  assert.equal(view.groupScroll.items.at(-1), 0, "Reordered unread groups are revealed instead of moving out of view");
  assert.equal(isUnread(entry, view.state()), true);
  assert.deepEqual(model.commands, []);
  assert.match(text(view.render(cx)), /1 unread/);
  click(view.render(cx), "work-session-p1", cx);
  assert.equal(isUnread(entry, view.state()), false);
  assert.deepEqual(model.commands.at(-1), ["tab.select", { id: "tab1" }]);
});

test("opening a remote session uses its exact qualified pane and marks only that conversation read", () => {
  const { view, cx } = fixture();
  const entries = view.entries();
  model.shared[storageKey] = entries.reduce((state, entry) => markUnread(state, entry), readState());
  click(view.render(cx), "work-session-remote/p2", cx);
  assert.deepEqual(model.commands, [["tab.select", { id: "remote/tab2" }]]);
  assert.equal(isUnread(entries[1], view.state()), false);
  assert.equal(isUnread(entries[0], view.state()), true);
});

test("the header separates unverified checkouts on different machines", () => {
  const { view, cx } = fixture({ mode: "header" });
  const root = view.render(cx);
  assert.ok(byId(root, "group-tab-p1"));
  assert.equal(byId(root, "group-tab-remote/p2"), undefined);
  assert.deepEqual(model.commands, []);
});

test("session menus change only preview assignments and new groups validate their names", () => {
  const { view, cx } = fixture();
  const entry = view.entries()[1];
  model.shared[storageKey] = createGroup(view.state(), view.entries(), "New effort", "custom:test");
  model.props = { mode: "assign", entryKey: entry.key, pane: entry.pane, overlay: "menu" };
  click(view.render(cx), "assign-custom:test", cx);
  assert.equal(view.state().assignments[entry.key], "custom:test");
  assert.deepEqual(model.commands, []);
  assert.deepEqual(model.closed, ["menu"]);
  model.props = { mode: "new", entryKey: entry.key, overlay: "dialog" };
  const dialog = new WorkGroups(); dialog.init(model.props, cx);
  dialog.input.text = "Project";
  click(dialog.render(cx), "create-group", cx);
  assert.match(dialog.error, /already exists/);
  dialog.input.text = "Cross-machine effort";
  click(dialog.render(cx), "create-group", cx);
  assert.ok(dialog.state().groups.some(group => group.name === "Cross-machine effort"));
  assert.equal(model.commands.length, 0);
});

test("tab menus open the native rename prompt for the exact local or remote tab without changing placement", () => {
  for (const machine of [null, "remote"]) {
    const { view, cx } = fixture();
    const entry = view.entries().find(entry => entry.machine === machine);
    model.props = { mode: "assign", entryKey: entry.key, pane: entry.pane, primaryKey: entry.primaryKey, overlay: "tab-menu" };
    const writes = model.writes.length;
    click(view.render(cx), "rename-tab", cx);
    assert.deepEqual(model.closed, ["tab-menu"]);
    assert.deepEqual(model.commands, [["tab.rename", { id: entry.tab }]]);
    assert.equal(model.writes.length, writes);
  }
});

test("a stale tab menu cannot rename a replacement session", () => {
  const { view, cx } = fixture();
  const entry = view.entries()[0];
  model.props = { mode: "assign", entryKey: entry.key, pane: entry.pane, primaryKey: entry.primaryKey, overlay: "tab-menu" };
  const menu = view.render(cx);
  model.terminals[0].pid = 999;
  click(menu, "rename-tab", cx);
  assert.deepEqual(model.commands, []);
  assert.deepEqual(model.closed, []);
  assert.equal(model.notices.length, 1);
});

test("stale session rows cannot focus a replacement or change its assignment", () => {
  const { view, cx } = fixture();
  const root = view.render(cx), writes = model.writes.length;
  model.terminals[0].pid = 999;
  click(root, "work-session-p1", cx);
  assert.equal(model.commands.length, 0);
  assert.equal(model.writes.length, writes);
  assert.equal(model.notices.length, 1);
});

test("returning through native navigation clears manual unread, while exit only switches layouts", () => {
  const { view, cx } = fixture();
  const entry = view.entries()[1];
  model.shared[storageKey] = markUnread(view.state(), entry);
  view.render(cx);
  model.panes[0].focused = false; model.panes[1].focused = true;
  view.render(cx);
  assert.equal(isUnread(entry, view.state()), false);
  click(view.render(cx), "exit-work-groups", cx);
  assert.deepEqual(model.commands, [["layout.switch", { name: "taskwarrior-terminals" }]]);
});

test("general sessions share a separated visual section, retain unread controls, and have no nested header tabs", () => {
  const { view, cx } = fixture();
  model.panes[0].name = "General Config";
  model.panes[1].name = "General DataDog Questions";
  const root = view.render(cx);
  const list = byId(root, "work-groups-list");
  assert.deepEqual(list.children.map(child => child.tree.properties.id?.[0]), ["general-sessions"]);
  const general = byId(root, "general-sessions");
  assert.ok(general);
  assert.match(text(list.children[0]), /GENERAL/);
  assert.ok(byId(list.children[0], "work-session-p1"));
  assert.ok(byId(list.children[0], "work-session-remote/p2"));
  assert.ok(general.properties.border_1);
  assert.deepEqual(byId(root, "work-session-remote/p2").properties.border_t, [1]);
  assert.equal(byId(root, "work-group-space-name:project"), undefined);
  click(root, "unread-p1", cx);
  assert.equal(isUnread(view.entries()[0], view.state()), true);
  model.props = { mode: "header" };
  assert.match(text(view.render(cx)), /General Config/);
  assert.equal(byId(view.render(cx), "group-tab-p1"), undefined);
});

test("scrolling counts the general section as one block before the repo groups", () => {
  const { view, cx } = fixture();
  model.panes[0].name = "General Config";
  model.panes[0].focused = false;
  model.panes[1].name = "General DataDog Questions";
  model.spaces[1].tabs.push({ id: "remote/tab3", name: "2" });
  model.panes.push({ ...model.panes[1], pane: "remote/p3", tab: "remote/tab3", terminal: "remote/t3", name: "Implementation", focused: true });
  model.terminals.push({ address: "remote/t3", pid: 30 });
  model.agents.push({ pane: "remote/p3", status: "idle", seq: 3 });
  view.render(cx);
  assert.equal(view.groupScroll.items.at(-1), 1);
});

test("a regular session can move to the top level and back to its repo through the menu", () => {
  const { view, cx } = fixture();
  const entry = view.entries()[0];
  model.props = { mode: "assign", entryKey: entry.key, pane: entry.pane, overlay: "menu" };
  click(view.render(cx), "standalone-session", cx);
  assert.equal(isStandalone(view.entries()[0], view.state()), true);
  assert.deepEqual(model.commands, []);
  click(view.render(cx), "use-repo-group", cx);
  assert.equal(isStandalone(view.entries()[0], view.state()), false);
  assert.deepEqual(model.commands, []);
});

test("repo discovery is deduplicated per machine/folder, cached, and shown as separate checkout rows", async () => {
  const { view, cx, jobs } = fixture({ mode: "header" });
  model.panes.forEach(pane => pane.cwd = "/code/source/nested");
  model.exec = async (_program, args) => ({ code: 0, stdout: args[0] === "rev-parse" ? "/code/source/.git\n/code/source\n/code/source/.git\n"
    : args[0] === "symbolic-ref" ? "main\n" : "https://github.com/example/source.git\n", stderr: "" });
  view.refreshRepositories(cx);
  view.refreshRepositories(cx);
  assert.equal(jobs.length, 1);
  await jobs[0];
  assert.equal(model.execCalls.length, 6);
  assert.equal(Object.keys(model.shared[repositoryCacheKey]).length, 2);
  view.refreshRepositories(cx);
  assert.equal(jobs.length, 1);
  model.props = null;
  const root = view.render(cx);
  assert.ok(byId(root, "work-group-repo:github.com/example/source"));
  assert.match(text(root), /Main checkout/);
  assert.equal(elements(root).filter(node => node.properties.id?.[0]?.startsWith("worktree-")).length, 2);
  assert.deepEqual(model.commands, []);
});

test("fresh legacy repository caches gain worktree metadata immediately and failed upgrades respect retry backoff", async () => {
  const { view, cx, jobs } = fixture({ mode: "header" }, false, installCheckouts);
  for (const value of Object.values(model.shared[repositoryCacheKey])) delete value.repo.worktree;
  model.exec = async (_program, args, options) => {
    const root = options.cwd.startsWith("/worktrees/") ? "/worktrees/operators" : "/code/source";
    return { code: 0, stderr: "", stdout: args[0] === "rev-parse" ? `/code/source/.git\n${root}\n${root}/.git\n`
      : args[0] === "symbolic-ref" ? "main\n" : "https://github.com/example/source.git\n" };
  };
  view.refreshRepositories(cx);
  await jobs[0];
  assert.equal(model.execCalls.length, 12);
  assert.ok(Object.values(model.shared[repositoryCacheKey]).every(value => value.repo.worktree.root));
  for (const value of Object.values(model.shared[repositoryCacheKey])) { delete value.repo.worktree; value.error = true; }
  view.refreshRepositories(cx);
  assert.equal(jobs.length, 1);
});

test("renaming a group prefills its current label and updates the sidebar, header, and assignment menu only", () => {
  const { view, cx } = fixture();
  click(view.render(cx), "rename-space-name:project", cx);
  model.props = { ...model.overlays.at(-1).props, overlay: "rename" };
  const dialog = new WorkGroups(); dialog.init(model.props, cx);
  assert.equal(dialog.input.value(), "Project");
  dialog.input.text = "Compatibility";
  click(dialog.render(cx), "save-group-name", cx);
  assert.deepEqual(model.closed, ["rename"]);
  assert.deepEqual(model.commands, []);
  model.props = null;
  assert.match(text(view.render(cx)), /Compatibility/);
  model.props = { mode: "header" };
  assert.match(text(view.render(cx)), /Compatibility/);
  const entry = view.entries()[0];
  model.props = { mode: "assign", entryKey: entry.key, pane: entry.pane };
  assert.match(text(view.render(cx)), /Compatibility/);
});

test("renaming General works and cancelling or invalid input does not change stored labels", () => {
  const { view, cx } = fixture({ mode: "rename", groupId: "section:general", overlay: "rename" });
  assert.equal(view.input.value(), "General");
  view.input.text = " ";
  click(view.render(cx), "save-group-name", cx);
  assert.match(view.error, /between 1 and 80/);
  assert.equal(model.writes.length, 0);
  view.input.text = "Everyday";
  click(view.render(cx), "save-group-name", cx);
  model.panes[0].name = "General Config";
  model.props = null;
  assert.match(text(view.render(cx)), /EVERYDAY/);
  model.props = { mode: "rename", groupId: "section:general", overlay: "cancel" };
  const cancel = new WorkGroups(); cancel.init(model.props, cx);
  cancel.input.text = "Discarded";
  const before = JSON.stringify(model.shared);
  click(cancel.render(cx), "cancel-group", cx);
  assert.equal(JSON.stringify(model.shared), before);
});

function prepareDrag(view, cx) {
  const root = view.render(cx), entries = view.entries();
  const bounds = { x: 0, y: 0, width: 350, height: 500 };
  byId(root, "work-groups-list").handlers.on_window_mouse_move[0]({ bounds }, cx);
  for (const [index, entry] of entries.entries()) {
    byId(root, `work-session-${entry.pane}`).handlers.on_window_mouse_move[0]({ bounds: { x: 0, y: 50 + index * 60, width: 350, height: 51 } }, cx);
  }
  return { root, entries, bounds };
}

test("real drag handlers reorder remote/local session rows, show a preview, and never focus or send to terminals", () => {
  const { view, cx } = fixture();
  const { root, entries, bounds } = prepareDrag(view, cx);
  byId(root, `drag-session-${entries[0].key}`).handlers.on_mouse_down[1]({ position: { x: 12, y: 65 } }, cx);
  root.tree.handlers.on_window_mouse_move[0]({ pressed_button: "left", position: { x: 20, y: 150 }, bounds }, cx);
  assert.ok(byId(view.render(cx), "work-drag-preview"));
  root.tree.handlers.on_window_mouse_up[1]({ position: { x: 20, y: 150 }, bounds }, cx);
  assert.deepEqual(view.state().sessionOrder[entries[0].defaultGroup], [entries[1].key, entries[0].key]);
  assert.deepEqual(model.commands, []);
});

test("dragging into General shows an empty drop zone and persists standalone placement", () => {
  const { view, cx } = fixture();
  const { root, entries, bounds } = prepareDrag(view, cx);
  view.startDrag({ type: "session", key: entries[0].key, pane: entries[0].pane, name: entries[0].name, isAgent: true }, { position: { x: 12, y: 65 } }, cx);
  view.moveDrag({ pressed_button: "left", position: { x: 25, y: 65 }, bounds }, cx);
  const active = view.render(cx);
  const general = byId(active, "general-sessions");
  assert.ok(general);
  general.handlers.on_window_mouse_move[0]({ bounds: { x: 0, y: 0, width: 350, height: 40 } }, cx);
  view.finishDrag({ position: { x: 20, y: 20 } }, cx);
  assert.equal(view.state().assignments[entries[0].key], null);
  assert.deepEqual(model.commands, []);
});

test("Escape, an outside drop, and a changed source session leave saved organization untouched", () => {
  for (const action of ["escape", "outside", "changed"]) {
    const { view, cx } = fixture();
    const { root, entries, bounds } = prepareDrag(view, cx), writes = model.writes.length;
    view.startDrag({ type: "session", key: entries[0].key, pane: entries[0].pane, name: entries[0].name, isAgent: true }, { position: { x: 12, y: 65 } }, cx);
    view.moveDrag({ pressed_button: "left", position: { x: 20, y: 150 }, bounds }, cx);
    if (action === "escape") root.tree.handlers.on_key_down[0]({ key: "escape" }, cx);
    if (action === "changed") model.terminals[0].pid = 99;
    view.finishDrag({ position: action === "outside" ? { x: 400, y: 150 } : { x: 20, y: 150 } }, cx);
    assert.equal(model.writes.length, writes, action);
    assert.deepEqual(model.commands, [], action);
  }
});

test("a split tab stays one item in the sidebar and top strip, and selecting it preserves pane focus", () => {
  const { view, cx } = fixture({ mode: "header" }, false, model => {
    model.panes[0].focused = false;
    model.panes.push({ pane: "shell", tab: "tab1", terminal: "shell-t", name: "Shell", focused: true, program: { name: "zsh" } });
    model.terminals.push({ address: "shell-t", pid: 30 });
  });
  const header = view.render(cx);
  assert.ok(byId(header, "group-tab-p1"));
  assert.equal(byId(header, "group-tab-remote/p2"), undefined);
  assert.equal(byId(header, "group-tab-shell"), undefined);
  click(header, "group-tab-p1", cx);
  assert.deepEqual(model.commands, [["tab.select", { id: "tab1" }]]);
  assert.equal(model.panes.find(pane => pane.pane === "shell").focused, true);
  model.props = null;
  const sidebar = view.render(cx);
  assert.ok(byId(sidebar, "work-session-p1"));
  assert.equal(byId(sidebar, "work-session-shell"), undefined);
  assert.match(text(sidebar), /2 panes/);
});

test("tab cycling stays in the active checkout and preserves split layouts", () => {
  const { view, cx } = fixture({ mode: "header" }, false, model => {
    model.spaces[0].tabs.push({ id: "tab3", name: "3" });
    model.panes.push({ pane: "p3", tab: "tab3", terminal: "t3", name: "Third", program: { agent: true } });
    model.terminals.push({ address: "t3", pid: 30 });
    model.agents.push({ pane: "p3", status: "idle", seq: 1 });
  });
  view.cycleTab(1, cx);
  view.cycleTab(-1, cx);
  assert.deepEqual(model.commands, [["tab.select", { id: "tab3" }], ["tab.select", { id: "tab3" }]]);
  model.commands = [];
  click(view.render(cx), "new-group-tab", cx);
  assert.deepEqual(model.commands, [["tab.new", undefined]]);
});

function installCheckouts(model) {
  model.spaces[0].tabs.push({ id: "feature-tab", name: "Feature", named: true }, { id: "second-tab", name: "Second", named: true });
  model.panes.push({ pane: "feature", tab: "feature-tab", terminal: "feature-t", name: "Feature agent", program: { agent: true } },
    { pane: "second", tab: "second-tab", terminal: "second-t", name: "Second agent", program: { agent: true } });
  model.terminals.push({ address: "feature-t", pid: 30 }, { address: "second-t", pid: 40 });
  model.shared[repositoryCacheKey] = {};
  for (const pane of model.panes) {
    const machine = pane.pane.startsWith("remote/") ? "remote" : null;
    const root = pane.pane === "feature" ? "/worktrees/operators" : "/code/source";
    pane.cwd = pane.pane === "second" ? `${root}/nested` : root;
    model.shared[repositoryCacheKey][JSON.stringify([machine, pane.cwd])] = { at: Date.now(),
      repo: { id: "github.com/example/source", name: "source", worktree: { root, isMain: root === "/code/source", branch: "main", head: null } } };
  }
}

test("worktree pencil edits only the checkout label and updates the sidebar and header", () => {
  const { view, cx } = fixture(null, false, installCheckouts);
  const group = workGroups(view.entries(), view.state())[0];
  const section = worktreeGroups(group).find(section => section.isMain && !section.machine);
  const originalEntries = structuredClone(view.entries());
  click(view.render(cx), `rename-worktree-${section.id}`, cx);
  assert.deepEqual(model.overlays.at(-1).props, { mode: "rename-worktree", groupId: group.id, worktreeId: section.id });
  model.props = { ...model.overlays.at(-1).props, overlay: "rename-checkout" };
  const dialog = new WorkGroups(); dialog.init(model.props, cx);
  assert.equal(dialog.input.value(), "Main checkout");
  assert.match(text(dialog.render(cx)), /Rename worktree grouping/);
  dialog.input.text = "SQL compatibility";
  click(dialog.render(cx), "save-group-name", cx);
  assert.deepEqual(model.closed, ["rename-checkout"]);
  assert.deepEqual(model.commands, []);
  assert.deepEqual(view.entries(), originalEntries);
  model.props = {};
  assert.match(text({ tree: byId(view.render(cx), `worktree-${section.id}`) }), /SQL compatibility/);
  model.props = { mode: "header" };
  assert.match(text(view.render(cx)), /source › SQL compatibility/);
});

test("worktree rename cancel discards drafts and stale checkouts cannot be renamed", () => {
  const { view, cx } = fixture(null, false, installCheckouts);
  const group = workGroups(view.entries(), view.state())[0], section = worktreeGroups(group)[0];
  model.props = { mode: "rename-worktree", groupId: group.id, worktreeId: section.id, overlay: "rename-checkout" };
  const dialog = new WorkGroups(); dialog.init(model.props, cx);
  const original = structuredClone(view.state());
  dialog.input.text = "Discard this";
  click(dialog.render(cx), "cancel-group", cx);
  assert.deepEqual(view.state(), original);
  dialog.input.text = "  ";
  click(dialog.render(cx), "save-group-name", cx);
  assert.match(dialog.error, /between 1 and 80/);
  for (const value of Object.values(model.shared[repositoryCacheKey])) value.repo.worktree.root = "/changed-checkout";
  dialog.input.text = "Stale label";
  click(dialog.render(cx), "save-group-name", cx);
  assert.match(dialog.error, /no longer available/);
  assert.deepEqual(view.state(), original);
  assert.deepEqual(model.commands, []);
});

test("the repo sidebar shows checkouts across machines while the top strip and cycling use only one checkout", () => {
  const { view, cx } = fixture(null, false, installCheckouts);
  const root = view.render(cx);
  const group = workGroups(view.entries(), view.state())[0], sections = worktreeGroups(group);
  assert.equal(sections.length, 3);
  for (const section of sections) assert.ok(byId(root, `worktree-${section.id}`));
  assert.equal(byId(root, "work-session-p1"), undefined, "Tab rows start collapsed beneath checkout rows");
  const main = sections.find(section => section.isMain && !section.machine);
  click(root, `expand-worktree-${main.id}`, cx);
  assert.ok(byId(view.render(cx), "work-session-p1"));
  assert.ok(byId(view.render(cx), "work-session-second"));
  const feature = sections.find(section => !section.isMain);
  click(root, `worktree-${feature.id}`, cx);
  assert.deepEqual(model.commands.pop(), ["tab.select", { id: "feature-tab" }]);
  model.props = { mode: "header" };
  const header = view.render(cx);
  assert.ok(byId(header, "group-tab-p1"));
  assert.ok(byId(header, "group-tab-second"));
  assert.equal(byId(header, "group-tab-feature"), undefined);
  assert.equal(byId(header, "group-tab-remote/p2"), undefined);
  view.cycleTab(1, cx);
  assert.deepEqual(model.commands.pop(), ["tab.select", { id: "second-tab" }]);
  click(header, "active-tab-menu", cx);
  assert.equal(model.overlays.at(-1).props.entryKey, view.entries()[0].key);
});

test("checkout selection restores its saved tab and safely falls back when that tab is closed", () => {
  const { view, cx } = fixture(null, false, model => {
    installCheckouts(model);
    model.panes[0].focused = false; model.panes[1].focused = true;
  });
  const section = worktreeGroups(workGroups(view.entries(), view.state())[0]).find(section => section.isMain && !section.machine);
  const second = section.entries.find(entry => entry.tab === "second-tab");
  model.shared[storageKey] = { ...view.state(), selectedTabs: { [section.id]: second.key } };
  view.openWorktree(section, cx);
  assert.deepEqual(model.commands.pop(), ["tab.select", { id: "second-tab" }]);
  model.panes = model.panes.filter(pane => pane.pane !== "second");
  view.openWorktree(section, cx);
  assert.deepEqual(model.commands.pop(), ["tab.select", { id: "tab1" }]);
  assert.deepEqual(view.state().selectedTabs[section.id], section.entries.find(entry => entry.tab === "tab1").key);
});

test("a stale checkout row cannot select a tab that moved to different working files", () => {
  const { view, cx } = fixture(null, false, installCheckouts);
  const root = view.render(cx);
  const section = worktreeGroups(workGroups(view.entries(), view.state())[0]).find(section => section.isMain && !section.machine);
  for (const [key, value] of Object.entries(model.shared[repositoryCacheKey])) {
    if (JSON.parse(key)[0] === null && value.repo.worktree.root === "/code/source") value.repo.worktree.root = "/another/checkout";
  }
  click(root, `worktree-${section.id}`, cx);
  assert.deepEqual(model.commands, []);
  assert.match(model.notices.at(-1).title, /worktree changed/);
});

function addRemoteShell(model) {
  model.panes.push({ pane: "remote/shell", tab: "remote/tab2", terminal: "remote/shell-t", name: "Database shell", program: { name: "zsh" } });
  model.terminals.push({ address: "remote/shell-t", pid: 30 });
}

test("quick jump searches split panes by name and focuses the exact remote shell from Tasks", () => {
  const { view, cx } = fixture({ mode: "jump", overlay: "jump" }, false, addRemoteShell);
  model.shared.layout = "taskwarrior-board";
  view.input.text = "Database shell";
  const root = view.render(cx);
  assert.match(text(root), /Investigation › Pane › remote/);
  click(root, "jump-tab-remote/tab2", cx);
  assert.deepEqual(model.commands, [["layout.switch", { name: "work-groups-preview" }], ["pane.focus", { pane: "remote/shell" }]]);
  assert.deepEqual(model.closed, ["jump"]);
});

test("quick jump navigates tabs with the keyboard, submits by Enter, and Escape changes no native focus", () => {
  const { view, cx } = fixture({ mode: "jump", overlay: "jump" });
  model.shared.layout = "work-groups-preview";
  const key = keystroke => view.render(cx).tree.handlers.on_key_down[0]({ keystroke }, cx);
  key("down");
  assert.equal(view.jumpAt, 1);
  key("down");
  assert.equal(view.jumpAt, 0);
  key("end");
  assert.equal(view.jumpAt, 1);
  key("home");
  assert.equal(view.jumpAt, 0);
  key("escape");
  assert.deepEqual(model.closed, ["jump"]);
  assert.deepEqual(model.commands, []);
  view.input.text = "Investigation";
  view.input.events.change({}, cx);
  view.render(cx);
  view.input.events.submit({}, cx);
  assert.deepEqual(model.commands, [["tab.select", { id: "remote/tab2" }]]);
});

test("Enter keeps the highlighted tab when a background status update changes result order", () => {
  const { view, cx } = fixture({ mode: "jump", overlay: "jump" });
  model.shared.layout = "work-groups-preview";
  view.render(cx).tree.handlers.on_key_down[0]({ keystroke: "down" }, cx);
  model.agents[1].status = "blocked";
  view.input.events.submit({}, cx);
  assert.deepEqual(model.commands, [["tab.select", { id: "remote/tab2" }]]);
});

test("stale quick-jump results cannot focus a replaced pane or a closed tab", () => {
  for (const change of ["replace-pane", "close-tab"]) {
    const { view, cx } = fixture({ mode: "jump", overlay: "jump" }, false, addRemoteShell);
    view.input.text = "Database shell";
    const root = view.render(cx);
    if (change === "replace-pane") model.terminals.find(terminal => terminal.address === "remote/shell-t").pid = 99;
    else model.spaces[1].tabs = [];
    click(root, "jump-tab-remote/tab2", cx);
    assert.deepEqual(model.commands, []);
    assert.deepEqual(model.writes, []);
    assert.deepEqual(model.closed, []);
    assert.equal(model.notices.length, 1);
  }
});

test("checking quick jump and empty searches do not send commands or write shared state", () => {
  const { view, cx } = fixture({ mode: "jump" }, true);
  view.input.text = "does-not-exist";
  const root = view.render(cx);
  assert.match(text(root), /No matching tabs or panes/);
  view.input.events.submit({}, cx);
  assert.deepEqual(model.execCalls, []);
  assert.deepEqual(model.commands, []);
  assert.deepEqual(model.writes, []);
});

test("an unavailable machine leaves repo grouping usable and reports unavailable metadata without native mutations", async () => {
  const { view, cx, jobs } = fixture({ mode: "header" });
  model.panes[1].cwd = "/remote/source";
  model.exec = async () => { throw new Error("Disconnected"); };
  view.refreshRepositories(cx);
  await jobs[0];
  assert.equal(view.entries()[1].repoStatus, "unavailable");
  model.props = null;
  assert.match(text(view.render(cx)), /Repo unavailable/);
  assert.deepEqual(model.commands, []);
});
