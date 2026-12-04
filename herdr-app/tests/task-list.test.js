import assert from "node:assert/strict";
import { test } from "node:test";
import { priorityName, taskDate, taskSections, taskStatus } from "../mods/taskwarrior-board/list.js";

const task = (uuid, fields = {}) => ({ uuid, description: uuid, status: "pending", ...fields });
const ids = tasks => tasks.map(task => task.uuid);

test("the task list defaults to highest urgency and always separates recent completions at the bottom", () => {
  const tasks = [task("normal", { urgency: 2 }), task("important", { urgency: 15 }), task("old", { status: "completed", urgency: 100, end: "20260101T000000Z" }), task("recent", { status: "completed", end: "20260201T000000Z" }), task("template", { status: "recurring" })];
  const before = JSON.stringify(tasks);
  assert.deepEqual(ids(taskSections(tasks).active), ["important", "normal"]);
  assert.deepEqual(ids(taskSections(tasks).done), ["recent", "old"]);
  assert.equal(JSON.stringify(tasks), before);
});

test("priority sorting uses High, Medium, Low with unset values last in both directions", () => {
  const tasks = [task("unset"), task("low", { priority: "L" }), task("high", { priority: "H" }), task("medium", { priority: "M" })];
  assert.deepEqual(ids(taskSections(tasks, "priority", "desc").active), ["high", "medium", "low", "unset"]);
  assert.deepEqual(ids(taskSections(tasks, "priority", "asc").active), ["low", "medium", "high", "unset"]);
  assert.equal(priorityName("H"), "High");
  assert.equal(priorityName("custom"), "custom");
});

test("status sorting puts In progress first and retains waiting and custom stages", () => {
  const tasks = [task("todo"), task("waiting", { status: "waiting", stage: "doing" }), task("review", { stage: "review" }), task("doing", { stage: "doing" }), task("custom", { stage: "custom" })];
  assert.deepEqual(ids(taskSections(tasks, "status", "asc").active), ["doing", "review", "todo", "waiting", "custom"]);
  assert.equal(taskStatus(tasks[1]), "Waiting");
  assert.equal(taskStatus(tasks[3]), "In progress");
  assert.equal(taskStatus(tasks[4]), "custom");
});

test("due dates accept Taskwarrior and ISO formats and keep missing/invalid dates last", () => {
  const tasks = [task("none"), task("late", { due: "20261212T100000Z" }), task("early", { due: "2026-12-01T10:00:00Z" }), task("invalid", { due: "not a date" })];
  assert.deepEqual(ids(taskSections(tasks, "due", "asc").active), ["early", "late", "invalid", "none"]);
  assert.deepEqual(ids(taskSections(tasks, "due", "desc").active), ["late", "early", "invalid", "none"]);
  assert.equal(taskDate("20261212T100000Z").toISOString(), "2026-12-12T10:00:00.000Z");
});

test("project and title sorting are case-insensitive, numeric-aware, and stable between refreshes", () => {
  const tasks = [task("none"), task("b", { project: "Work10", urgency: 3, description: "Task 10" }), task("a", { project: "work2", urgency: 3, description: "task 2" })];
  assert.deepEqual(ids(taskSections(tasks, "project", "asc").active), ["a", "b", "none"]);
  assert.deepEqual(ids(taskSections(tasks, "description", "asc").active), ["none", "a", "b"]);
  assert.deepEqual(ids(taskSections([task("b", { urgency: 3 }), task("a", { urgency: 3 })]).active), ["a", "b"]);
});
