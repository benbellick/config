import assert from "node:assert/strict";
import { test } from "node:test";
import { mkdtemp, writeFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "node:child_process";
import { createTaskwarrior } from "../mods/taskwarrior-board/taskwarrior.js";

const uuid = "b0e1def6-69fa-48f5-918d-025242cd8499";

test("completion and status changes reread Taskwarrior and refuse newly waiting or recurring tasks", async () => {
  let task = { uuid, description: "Current task", status: "waiting" };
  const writes = [];
  const api = createTaskwarrior(async (_command, args) => {
    if (args.at(-1) === "export") return { code: 0, stdout: JSON.stringify([task]) };
    writes.push(args);
    return { code: 0, stdout: "" };
  });
  await assert.rejects(api.setStatus(uuid, "doing"), /waiting/);
  await assert.rejects(api.setCompleted(uuid, true), /waiting/);
  task = { ...task, status: "pending", recur: "daily" };
  await assert.rejects(api.setCompleted(uuid, true), /recurring/);
  assert.equal(writes.length, 0);
  task = { ...task, status: "completed", stage: "custom" };
  await api.setCompleted(uuid, false);
  assert.deepEqual(writes.at(-1).slice(-3), [uuid, "modify", "status:pending"], "Reopening must preserve the original stage");
  writes.length = 0;
  task = { ...task, status: "pending", recur: undefined };
  await api.setCompleted(uuid, false);
  assert.deepEqual(writes, [], "A stale unchecked row must not change an already open task");
});

test("priority edits validate changes and preserve unknown priorities when editing other fields", async () => {
  const writes = [];
  const api = createTaskwarrior(async (_command, args) => { writes.push(args); return { code: 0, stdout: "" }; });
  const original = { description: "Existing", priority: "H" };
  await api.save(uuid, { description: "Changed" }, original);
  assert.equal(writes[0].some(value => value.startsWith("priority:")), false);
  await api.save(uuid, { ...original, priority: "M" }, original);
  assert.equal(writes[1].at(-1), 'priority:"M"');
  await assert.rejects(api.save(uuid, { ...original, priority: "urgent" }, original), /priority/);
  await api.save(uuid, { description: "Changed", priority: "custom" }, { description: "Existing", priority: "custom" });
  assert.equal(writes[2].some(value => value.startsWith("priority:")), false);
});

test("task-list actions round-trip against an isolated Taskwarrior database and preserve other fields", async () => {
  const directory = await mkdtemp(join(tmpdir(), "herdr-task-list-"));
  try {
    const taskrc = join(directory, "taskrc");
    await writeFile(taskrc, [`data.location=${directory}`, "news.version=3.6.0", "hooks=off", "uda.stage.type=string", "uda.kanban.type=string", "uda.notes.type=string", "uda.session.type=string", "uda.prs.type=string"].join("\n"));
    const api = createTaskwarrior(async (command, args) => {
      const result = spawnSync(command, args, { encoding: "utf8", env: { ...process.env, TASKRC: taskrc, TASKDATA: directory } });
      if (result.error) throw result.error;
      return { code: result.status, stdout: result.stdout, stderr: result.stderr };
    });
    await api.save(null, { description: "List task", priority: "H", notes: "Keep", kanban: "work" });
    let [task] = await api.list();
    assert.equal(task.priority, "H");
    await api.setStatus(task.uuid, "doing");
    await api.setCompleted(task.uuid, true);
    [task] = await api.list();
    assert.equal(task.status, "completed");
    assert.equal(task.stage, "doing");
    await api.setCompleted(task.uuid, false);
    [task] = await api.list();
    assert.equal(task.status, "pending");
    assert.equal(task.stage, "doing");
    assert.equal(task.priority, "H");
    assert.equal(task.notes, "Keep");
    assert.equal(task.kanban, "work");
    await api.save(task.uuid, { ...task, priority: "" }, task);
    assert.equal((await api.list())[0].priority, undefined);
    [task] = await api.list();
    await api.save(task.uuid, { ...task, project: "new.project" }, task);
    [task] = await api.list();
    assert.equal(task.project, "new.project");
    assert.equal(task.notes, "Keep");
    await api.save(task.uuid, { ...task, project: "" }, task);
    assert.equal((await api.list())[0].project, undefined);
  } finally { await rm(directory, { recursive: true, force: true }); }
});
