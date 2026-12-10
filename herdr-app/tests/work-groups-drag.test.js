import assert from "node:assert/strict";
import { test } from "node:test";
import { dragTarget, updateDrag } from "../mods/work-groups/drag.js";
import { generalSectionId, isUnread, markUnread, moveSession, readState, renameGroup, reorderGroup, standaloneSessions, workGroups } from "../mods/work-groups/model.js";

const entry = (key, group, extra = {}) => ({ key, pane: key, name: key, machine: null, isAgent: true, status: "idle", seq: 1, spaceName: group, defaultGroup: group, defaultGroupName: group, ...extra });
const entries = [entry("a", "source"), entry("b", "source", { machine: "remote" }), entry("tool", "source", { isAgent: false }), entry("c", "planner"), entry("general-a", "source", { defaultStandalone: true }), entry("general-b", "source", { defaultStandalone: true })];

test("dragging reorders groups persistently without changing membership, names, or core addresses", () => {
  const before = JSON.stringify(entries);
  let state = renameGroup(readState(), entries, "source", "Source effort");
  state = readState(JSON.parse(JSON.stringify(reorderGroup(state, entries, "source", "planner"))));
  assert.deepEqual(workGroups(entries, state).map(group => group.id), ["source", "planner"]);
  assert.equal(workGroups(entries, state)[0].name, "Source effort");
  const changed = entries.map(item => ({ ...item, status: item.key === "c" ? "blocked" : item.status }));
  assert.deepEqual(workGroups(changed, state).map(group => group.id), ["source", "planner"], "Manual order takes priority over attention sorting");
  state = reorderGroup(state, entries, "source", "planner", true);
  assert.deepEqual(workGroups(entries, state).map(group => group.id), ["planner", "source"]);
  assert.equal(JSON.stringify(entries), before);
});

test("sessions reorder within a group, with agents remaining above related tools", () => {
  let state = moveSession(readState(), entries, "b", "source", "a");
  assert.deepEqual(workGroups(entries, state).find(group => group.id === "source").entries.map(item => item.key), ["b", "a", "tool"]);
  state = moveSession(state, entries, "tool", "source", "b");
  assert.deepEqual(workGroups(entries, state).find(group => group.id === "source").entries.map(item => item.key), ["b", "a", "tool"]);
});

test("a remote session can move into another effort or General without changing identity or unread", () => {
  const original = markUnread(readState(), entries[1]);
  let state = moveSession(original, entries, "b", "planner", "c", true);
  assert.deepEqual(workGroups(entries, state).find(group => group.id === "planner").entries.map(item => item.key), ["c", "b"]);
  assert.equal(isUnread(entries[1], state), true);
  state = moveSession(state, entries, "b", generalSectionId, "general-a");
  assert.equal(state.assignments.b, null);
  assert.deepEqual(standaloneSessions(entries, state).map(item => item.key), ["b", "general-a", "general-b"]);
  state = moveSession(state, entries, "general-a", "planner");
  assert.equal(state.assignments["general-a"], "planner");
  assert.equal(entries[1].machine, "remote");
  assert.equal(isUnread(entries[1], state), true);
});

test("invalid and stale drops fail without changing state; manual order survives serialization", () => {
  const state = readState();
  assert.throws(() => reorderGroup(state, entries, "gone", "source"), /no longer available/);
  assert.throws(() => moveSession(state, entries, "gone", "planner"), /no longer available/);
  assert.throws(() => moveSession(state, entries, "a", "gone"), /no longer available/);
  assert.throws(() => moveSession(state, entries, "a", "planner", "missing"), /target changed/);
  const moved = readState(JSON.parse(JSON.stringify(moveSession(state, entries, "general-b", generalSectionId, "general-a"))));
  assert.deepEqual(standaloneSessions(entries, moved).map(item => item.key), ["general-b", "general-a"]);
  assert.deepEqual(state, readState());
});

const viewport = { x: 0, y: 0, width: 350, height: 400 };
const targets = [
  { type: "group", id: "source", bounds: { x: 0, y: 0, width: 350, height: 200 } },
  { type: "group", id: generalSectionId, general: true, bounds: { x: 0, y: 200, width: 350, height: 100 } },
  { type: "session", key: "b", groupId: "source", isAgent: true, bounds: { x: 0, y: 50, width: 350, height: 50 } },
  { type: "session", key: "tool", groupId: "source", isAgent: false, bounds: { x: 0, y: 100, width: 350, height: 35 } },
];

test("a drag needs deliberate movement and is cancelled when the mouse is no longer held", () => {
  const initial = { type: "session", key: "a", isAgent: true, start: { x: 10, y: 10 }, active: false };
  assert.equal(updateDrag(initial, { pressed_button: "left", position: { x: 12, y: 12 } }).active, false);
  const active = updateDrag(initial, { pressed_button: "left", position: { x: 10, y: 20 } });
  assert.equal(active.active, true);
  assert.equal(updateDrag(active, { pressed_button: null, position: { x: 10, y: 20 } }), null);
});

test("row hit testing supplies before/after slots; section backgrounds accept membership drops", () => {
  const drag = { type: "session", key: "a", isAgent: true, active: true };
  assert.deepEqual(dragTarget(drag, { x: 20, y: 55 }, viewport, targets), { type: "session", key: "b", groupId: "source", after: false });
  assert.deepEqual(dragTarget(drag, { x: 20, y: 95 }, viewport, targets), { type: "session", key: "b", groupId: "source", after: true });
  assert.deepEqual(dragTarget(drag, { x: 20, y: 120 }, viewport, targets), { type: "group", id: "source" });
  assert.equal(dragTarget(drag, { x: 400, y: 55 }, viewport, targets), null);
  assert.equal(dragTarget({ ...drag, key: "b" }, { x: 20, y: 55 }, viewport, targets), null);
  assert.equal(dragTarget({ type: "group", id: "planner", active: true }, { x: 20, y: 250 }, viewport, targets), null);
});
