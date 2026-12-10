import assert from "node:assert/strict";
import { test } from "node:test";
import { readFile } from "node:fs/promises";
import { serializeSessionLinks } from "../mods/taskwarrior-board/sessions.js";
import { serializePullRequestLinks } from "../mods/taskwarrior-board/pull-requests.js";

const moduleUrl = source => `data:text/javascript;base64,${Buffer.from(source).toString("base64")}`;
const nativeStubs = moduleUrl(`
  export class View {}
  function element(kind) {
    const tree = { kind, properties: {}, handlers: {}, children: [] };
    const proxy = new Proxy({}, { get(_target, name) {
      if (name === "tree") return tree;
      if (name === "child" || name === "content") return child => { tree.children.push(child); return proxy; };
      if (name === "children") return children => { tree.children.push(...children); return proxy; };
      if (name === "when") return (condition, callback) => condition ? callback(proxy) : proxy;
      return (...args) => { (name.startsWith("on_") ? tree.handlers : tree.properties)[name] = args; return proxy; };
    } });
    return proxy;
  }
  function inputState(options) {
    return { text: options.value ?? "", focused: false, released: false,
      value() { return this.text; }, set_value(value) { this.text = value; }, on() {}, focus() { this.focused = true; }, release() { this.released = true; } };
  }
  export const div = () => element("div"), h_flex = () => element("row"), v_flex = () => element("column");
  export const InputState = { new: inputState }, TextareaState = { new: inputState };
  export const Input = { new: () => element("Input") }, Textarea = { new: () => element("Textarea") };
  export const Select = { new: id => element("Select").id(id) };
  export const Popup = { new: (id, trigger) => element("Popup").id(id).child(trigger) };
  export const ScrollHandle = { new: () => ({ scroll_to_item() {}, release() {} }) };
  export const checking = () => true, theme = () => ({}), settings = () => ({ zoom: 1 });
  export const terminals = () => [], spaces = () => [], appHome = () => "/unused";
  export const window = () => null;
  export const exec = () => { throw new Error("Unexpected external command in a board test"); };
  export const run = exec, pickFiles = exec, nextCommand = exec;
`);
let boardSource = await readFile(new URL("../mods/taskwarrior-board/main.js", import.meta.url), "utf8");
for (const name of ["gpui-kit", "gpui-base", "herdr"]) boardSource = boardSource.replace(`from "${name}"`, `from "${nativeStubs}"`);
for (const name of ["taskwarrior", "sessions", "list", "pull-requests"]) {
  boardSource = boardSource.replace(`from "./${name}.js"`, `from "${new URL(`../mods/taskwarrior-board/${name}.js`, import.meta.url).href}"`);
}
const { default: TaskwarriorBoard } = await import(moduleUrl(boardSource));

const session = { agent: "pi", id: "conversation", file: "/tmp/conversation.jsonl", cwd: "/tmp", machine: null, name: "Implementation" };
const task = { uuid: "b0e1def6-69fa-48f5-918d-025242cd8499", description: "Board task", status: "pending", stage: "todo", notes: "Keep these notes", session: serializeSessionLinks([session]) };

function fixture() {
  const jobs = [];
  const writes = [];
  const cx = { notify() {}, stop_propagation() {}, focus_handle: () => ({ released: false, focus() {}, release() { this.released = true; } }), spawn: callback => jobs.push(callback(cx)) };
  const board = new TaskwarriorBoard();
  board.init({}, cx);
  board.tasks = [{ ...task }];
  board.loaded = true;
  board.api = {
    list: async () => board.tasks,
    setStatus: async (uuid, stage) => {
      writes.push(["status", uuid, stage]);
      board.tasks = board.tasks.map(task => task.uuid === uuid ? { ...task, stage, status: "pending" } : task);
    },
    setCompleted: async (uuid, completed) => {
      writes.push(["complete", uuid, completed]);
      board.tasks = board.tasks.map(task => task.uuid === uuid ? { ...task, status: completed ? "completed" : "pending" } : task);
    },
    save: async () => assert.fail("Unexpected task edit"),
    linkSession: async () => assert.fail("Unexpected session link"),
  };
  return { board, cx, writes, settle: () => Promise.all(jobs) };
}

function elements(element) {
  if (!element?.tree) return [];
  return [element.tree, ...element.tree.children.flatMap(elements)];
}
function byId(element, id) { return elements(element).find(node => node.properties.id?.[0] === id); }
function click(element, id, cx) {
  const button = byId(element, id);
  assert.ok(button, `Missing button ${id}`);
  button.handlers.on_click[0]({}, cx);
}

test("clicking a row ID copies its full UUID without opening or changing the task", () => {
  const { board, cx, writes } = fixture();
  const copied = [];
  const timers = [];
  let stopped = 0;
  cx.write_to_clipboard = text => copied.push(text);
  cx.stop_propagation = () => stopped++;
  cx.timer = { after: (_delay, callback) => timers.push(callback) };
  const id = `copy-task-id-${task.uuid}`;
  const row = board.row(task);
  byId(row, id).handlers.on_mouse_down[1]({}, cx);
  click(row, id, cx);
  assert.deepEqual(copied, [task.uuid]);
  assert.equal(stopped, 2);
  assert.equal(row.tree.handlers.on_mouse_down, undefined);
  assert.equal(board.editor, null);
  assert.deepEqual(writes, []);
  assert.deepEqual(byId(board.row(task), id).children, ["Copied!"]);
  click(board.row(task), id, cx);
  timers[0](cx);
  assert.deepEqual(byId(board.row(task), id).children, ["Copied!"]);
  timers[1](cx);
  assert.deepEqual(byId(board.row(task), id).children, [task.uuid.slice(0, 8)]);
});

test("clicking a row opens read-only details with Edit, status, and session Open controls", () => {
  const { board, cx, writes } = fixture();
  board.row(task).tree.handlers.on_click[0]({}, cx);
  assert.equal(board.editor.editing, false);
  assert.equal(board.editor.inputs.description.focused, false);
  const panel = board.renderEditor();
  assert.ok(byId(panel, "edit-task"));
  assert.ok(byId(panel, "open-session-conversation"));
  assert.equal(byId(panel, "save-task"), undefined);
  assert.equal(byId(panel, "unlink-session-conversation"), undefined);
  assert.equal(byId(panel, "link-saved-session"), undefined);
  assert.equal(elements(panel).some(node => ["Input", "Textarea"].includes(node.kind)), false);
  assert.equal(elements(panel).some(node => node.properties.id?.[0]?.startsWith("move-")), false);
  board.save(cx);
  board.linkSession(cx, session);
  board.linkSavedSession(cx);
  assert.deepEqual(writes, []);
});

test("ticket PRs offer Open and Copy in both detail and edit modes without task writes", () => {
  const { board, cx, writes } = fixture();
  const url = "https://github.com/owner/repo/pull/123";
  const linked = { ...task, prs: serializePullRequestLinks([{ url, title: "Implementation" }]) };
  board.tasks = [linked, { ...task, uuid: "ebfb8e30-6315-47ac-90e3-860cc41a6e01" }];
  const opened = [], copied = [];
  cx.open_url = url => opened.push(url);
  cx.write_to_clipboard = url => copied.push(url);
  board.edit(linked, cx);
  let panel = board.renderEditor();
  assert.ok(byId(panel, "task-pr-0"));
  click(panel, "open-task-pr-0", cx);
  click(panel, "copy-task-pr-0", cx);
  assert.deepEqual(opened, [url]);
  assert.deepEqual(copied, [url]);
  click(panel, "edit-task", cx);
  panel = board.renderEditor();
  assert.ok(byId(panel, "open-task-pr-0"));
  assert.equal(byId(panel, "remove-task-pr-0"), undefined);
  assert.deepEqual(writes, []);
  board.edit(board.tasks[1], cx);
  assert.equal(byId(board.renderEditor(), "task-pr-0"), undefined);
});

test("malformed ticket PR data shows a warning without hiding the ticket or session links", () => {
  const { board, cx } = fixture();
  const malformed = { ...task, prs: "An existing incompatible value" };
  board.tasks = [malformed];
  board.edit(malformed, cx);
  const panel = board.renderEditor();
  assert.ok(byId(panel, "edit-task"));
  assert.ok(byId(panel, "open-session-conversation"));
  assert.equal(byId(panel, "open-task-pr-0"), undefined);
  assert.ok(elements(panel).some(node => node.children.some(child => typeof child === "string" && child.includes("left unchanged"))));
});

test("Edit unlocks fields and session changes; Cancel discards draft values", () => {
  const { board, cx } = fixture();
  board.edit(task, cx);
  click(board.renderEditor(), "edit-task", cx);
  assert.equal(board.editor.editing, true);
  assert.equal(board.editor.inputs.description.focused, true);
  const panel = board.renderEditor();
  assert.ok(byId(panel, "save-task"));
  assert.ok(byId(panel, "unlink-session-conversation"));
  assert.ok(byId(panel, "link-saved-session"));
  assert.equal(elements(panel).some(node => node.properties.id?.[0]?.startsWith("move-")), false);
  board.editor.inputs.description.text = "Unsaved draft";
  const oldInput = board.editor.inputs.description;
  click(panel, "cancel-edit", cx);
  assert.equal(oldInput.released, true);
  assert.equal(board.editor.editing, false);
  assert.equal(board.editor.inputs.description.value(), task.description);
  board.edit(null, cx);
  assert.equal(board.editor.editing, true);
  assert.ok(byId(board.renderEditor(), "save-task"));
});

test("column headings sort the task list without writes and Done stays collapsed at the bottom", () => {
  const { board, cx, writes } = fixture();
  board.tasks = [{ ...task, uuid: "low", priority: "L", urgency: 2 }, { ...task, uuid: "high", priority: "H", urgency: 10 }, { ...task, uuid: "done", status: "completed", urgency: 100 }];
  const rows = () => elements(board.render()).map(node => node.properties.id?.[0]).filter(id => ["task-high", "task-low", "task-done"].includes(id));
  assert.deepEqual(rows(), ["task-high", "task-low"]);
  click(board.render(), "sort-priority", cx);
  click(board.render(), "sort-priority", cx);
  assert.deepEqual(board.sort, { key: "priority", direction: "asc" });
  assert.deepEqual(rows(), ["task-low", "task-high"]);
  click(board.render(), "toggle-done", cx);
  assert.deepEqual(rows(), ["task-low", "task-high", "task-done"]);
  click(board.render(), "sort-status", cx);
  assert.deepEqual(board.sort, { key: "status", direction: "asc" });
  assert.deepEqual(writes, []);
});

test("the table fits the measured viewport and keeps a scrollable minimum width beside details", () => {
  const { board, cx } = fixture();
  byId(board.render(), "task-list").handlers.on_size_change[0]({ width: 1100 }, cx);
  assert.equal(byId(board.render(), "task-list-table").properties.w[0], 1098);
  byId(board.render(), "task-list").handlers.on_size_change[0]({ width: 500 }, cx);
  assert.equal(byId(board.render(), "task-list-table").properties.w[0], 900);
});

test("completion checkboxes save once without opening the editor, and completed rows can reopen", async () => {
  const { board, cx, writes, settle } = fixture();
  const root = board.render();
  click(root, `complete-task-${task.uuid}`, cx);
  click(root, `complete-task-${task.uuid}`, cx);
  await settle();
  assert.deepEqual(writes, [["complete", task.uuid, true]]);
  assert.equal(board.editor, null);
  assert.equal(byId(board.render(), `task-${task.uuid}`), undefined);
  click(board.render(), "toggle-done", cx);
  click(board.render(), `complete-task-${task.uuid}`, cx);
  await settle();
  assert.deepEqual(writes[1], ["complete", task.uuid, false]);
});

test("waiting and recurring completion controls are disabled without hiding the task", async () => {
  for (const fields of [{ status: "waiting" }, { recur: "daily" }]) {
    const { board, cx, writes, settle } = fixture();
    board.tasks = [{ ...task, ...fields }];
    click(board.render(), `complete-task-${task.uuid}`, cx);
    await settle();
    assert.deepEqual(writes, []);
    assert.ok(byId(board.render(), `task-${task.uuid}`));
  }
});

test("status controls change only status and preserve an unsaved field draft", async () => {
  const { board, cx, writes, settle } = fixture();
  board.edit(task, cx, true);
  board.editor.inputs.description.text = "Unsaved title";
  click(board.renderEditor(), "status-doing", cx);
  await settle();
  assert.deepEqual(writes, [["status", task.uuid, "doing"]]);
  assert.equal(board.tasks[0].description, task.description);
  assert.equal(board.editor.inputs.description.value(), "Unsaved title");
});

test("projects are deduplicated and sorted across lists and completed tasks, including the current draft", () => {
  const { board, cx } = fixture();
  board.tasks = [{ ...task, project: "zebra" }, { ...task, project: "alpha", status: "completed" },
    { ...task, project: "zebra", kanban: "other" }, { ...task, project: "nested.child" }];
  board.board = "work";
  board.query = "no matches";
  board.edit({ ...task, project: "retained" }, cx, true);
  assert.deepEqual(board.projectOptions().map(option => option.value), ["", "alpha", "nested.child", "retained", "zebra", null]);
  board.edit(task, cx);
  assert.equal(byId(board.renderEditor(), "project-select"), undefined);
});

test("choosing a project or No project updates only the draft until Save", async () => {
  const { board, cx, writes, settle } = fixture();
  board.tasks.push({ ...task, uuid: "other", project: "config" });
  board.edit(task, cx, true);
  click(board.renderEditor(), "project-trigger", cx);
  assert.equal(board.editor.projectOpen, true);
  click(board.renderEditor(), "project-option-1", cx);
  assert.equal(board.editor.inputs.project.value(), "config");
  assert.equal(board.editor.projectOpen, false);
  assert.deepEqual(writes, []);
  click(board.renderEditor(), "cancel-edit", cx);
  assert.equal(board.editor.original.project, undefined);
  click(board.renderEditor(), "edit-task", cx);
  board.chooseProject({ value: "config" }, cx);
  board.chooseProject({ value: "" }, cx);
  const saved = [];
  board.api.save = async (...args) => saved.push(args);
  click(board.renderEditor(), "save-task", cx);
  await settle();
  assert.equal(saved[0][1].project, "");
  assert.equal("newProject" in saved[0][1], false);
});

test("new projects require a name, trim whitespace, and are saved with the new task", async () => {
  const { board, cx, writes, settle } = fixture();
  board.edit(null, cx);
  board.editor.inputs.description.set_value("New task");
  click(board.renderEditor(), "project-trigger", cx);
  click(board.renderEditor(), "project-option-1", cx);
  assert.equal(board.editor.addingProject, true);
  assert.equal(board.editor.inputs.newProject.focused, true);
  const saved = [];
  board.api.save = async (...args) => saved.push(args);
  board.editor.inputs.newProject.set_value("   ");
  click(board.renderEditor(), "save-task", cx);
  assert.match(board.error, /Enter a new project name/);
  assert.deepEqual(saved, []);
  assert.deepEqual(writes, []);
  board.editor.inputs.newProject.set_value("  new.project  ");
  click(board.renderEditor(), "save-task", cx);
  await settle();
  assert.equal(saved[0][0], null);
  assert.equal(saved[0][1].project, "new.project");
  assert.equal(board.editor, null);
});

test("project dropdown supports arrow navigation, Home, End, confirmation, and dismissal", () => {
  const { board, cx, writes } = fixture();
  board.tasks.push({ ...task, project: "config" });
  board.edit(task, cx, true);
  click(board.renderEditor(), "project-trigger", cx);
  const key = keystroke => byId(board.renderEditor(), "project-options").handlers.on_key_down[0]({ keystroke }, cx);
  key("down");
  assert.equal(board.editor.projectIndex, 1);
  key("end");
  assert.equal(board.editor.projectIndex, 2);
  key("down");
  assert.equal(board.editor.projectIndex, 0);
  key("up");
  assert.equal(board.editor.projectIndex, 2);
  key("home");
  key("down");
  byId(board.renderEditor(), "project-select").handlers.on_confirm[0]({}, cx);
  assert.equal(board.editor.inputs.project.value(), "config");
  assert.equal(board.editor.projectOpen, false);
  click(board.renderEditor(), "project-trigger", cx);
  key("down");
  byId(board.renderEditor(), "project-select").handlers.on_open_change[0](false, cx);
  assert.equal(board.editor.inputs.project.value(), "config");
  assert.equal(board.editor.addingProject, false);
  assert.deepEqual(writes, []);
});

test("cancel discards a new project draft and releases editor resources; busy controls cannot change projects", () => {
  const { board, cx } = fixture();
  board.edit(task, cx, true);
  board.chooseProject({ value: null }, cx);
  board.editor.inputs.newProject.set_value("discard-me");
  const editor = board.editor;
  board.saving = true;
  board.chooseProject({ value: "blocked-change" }, cx);
  assert.equal(board.editor.inputs.project.value(), "");
  assert.equal(board.editor.projectOpen, false);
  board.saving = false;
  click(board.renderEditor(), "cancel-edit", cx);
  assert.equal(board.editor.addingProject, false);
  assert.equal(board.editor.inputs.newProject.value(), "");
  assert.ok(Object.values(editor.inputs).every(input => input.released));
  assert.equal(editor.projectFocus.released, true);
  assert.equal(editor.projectListFocus.released, true);
  assert.equal(board.projectOptions().some(option => option.value === "discard-me"), false);
});

test("priority edits are drafts until Save and Cancel restores the original priority", async () => {
  const { board, cx, settle } = fixture();
  board.edit(task, cx, true);
  click(board.renderEditor(), "priority-H", cx);
  assert.equal(board.editor.priority, "H");
  click(board.renderEditor(), "cancel-edit", cx);
  assert.equal(board.editor.priority, "");
  click(board.renderEditor(), "edit-task", cx);
  click(board.renderEditor(), "priority-M", cx);
  const saved = [];
  board.api.save = async (...args) => saved.push(args);
  click(board.renderEditor(), "save-task", cx);
  await settle();
  assert.equal(saved[0][1].priority, "M");
  assert.equal(board.editor, null);
});
