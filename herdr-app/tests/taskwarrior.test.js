import assert from "node:assert/strict";
import { test } from "node:test";
import { mkdtemp, writeFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "node:child_process";
import { createTaskwarrior, taskColumn, hasUnknownStage, visibleTasks } from "../mods/taskwarrior-board/taskwarrior.js";
import { parseSessionLinks } from "../mods/taskwarrior-board/sessions.js";
import { parsePullRequestLinks } from "../mods/taskwarrior-board/pull-requests.js";

const uuid = "b0e1def6-69fa-48f5-918d-025242cd8499";

test("columns use completed status first and retain unknown stages", () => {
  assert.equal(taskColumn({ status: "completed", stage: "doing" }), "done");
  assert.equal(taskColumn({ status: "pending" }), "todo");
  assert.equal(taskColumn({ status: "pending", stage: "doing" }), "doing");
  assert.equal(taskColumn({ status: "pending", stage: "review" }), "review");
  assert.equal(taskColumn({ status: "pending", stage: "custom" }), "todo");
  assert.equal(hasUnknownStage({ status: "pending", stage: "custom" }), true);
});

test("filters include unassigned and waiting tasks but exclude deleted and recurring templates", () => {
  const tasks = [
    { uuid: "a", status: "pending", description: "Unassigned" },
    { uuid: "b", status: "waiting", description: "Later", kanban: "work", tags: ["backend"] },
    { uuid: "c", status: "completed", description: "Finished", kanban: "work" },
    { uuid: "d", status: "deleted", description: "Deleted" },
    { uuid: "e", status: "recurring", description: "Template" },
  ];
  assert.equal(visibleTasks(tasks).length, 3);
  assert.equal(visibleTasks(tasks, "work").length, 2);
  assert.equal(visibleTasks(tasks, "", "BACKEND")[0].uuid, "b");
});

test("failed exports and invalid task lists surface errors", async () => {
  await assert.rejects(createTaskwarrior(async () => ({ code: 1, stdout: "", stderr: "Database unavailable" })).list(), /Database unavailable/);
  await assert.rejects(createTaskwarrior(async () => ({ code: 0, stdout: "{}" })).list(), /invalid task list/);
});

test("edits send only changed fields and reject invalid input", async () => {
  const calls = [];
  const api = createTaskwarrior(async (...args) => { calls.push(args); return { code: 0, stdout: "" }; });
  const original = { description: "Existing", notes: "Keep", project: "Work" };
  await api.save(uuid, { ...original, description: "Updated" }, original);
  assert.deepEqual(calls[0][1].slice(-3), [uuid, "modify", 'description:"Updated"']);
  await api.save(uuid, original, original);
  assert.equal(calls.length, 1);
  await assert.rejects(api.save(uuid, { description: " " }), /title/);
  await assert.rejects(api.move({ uuid: "1", status: "pending" }, "doing"), /UUID/);
  await assert.rejects(api.move({ uuid, status: "pending" }, "bogus"), /status/);
  await assert.rejects(api.move({ uuid, status: "waiting" }, "doing"), /waiting/);
  await assert.rejects(api.move({ uuid, status: "pending", recur: "daily" }, "done"), /recurring/);
  assert.equal(calls.length, 1);
});

test("real Taskwarrior round-trip uses an isolated database", async () => {
  const directory = await mkdtemp(join(tmpdir(), "herdr-taskwarrior-test-"));
  try {
    const taskrc = join(directory, "taskrc");
    await writeFile(taskrc, [
      `data.location=${directory}`,
      "news.version=3.6.0",
      "hooks=off",
      "uda.kanban.type=string",
      "uda.stage.type=string",
      "uda.notes.type=string",
      "uda.session.type=string",
      "uda.prs.type=string",
    ].join("\n"));
    const exec = async (command, args) => {
      const result = spawnSync(command, args, { encoding: "utf8", env: { ...process.env, TASKRC: taskrc, TASKDATA: directory } });
      if (result.error) throw result.error;
      return { code: result.status, stdout: result.stdout, stderr: result.stderr };
    };
    const api = createTaskwarrior(exec);
    const fields = {
      description: 'A "quoted" task \\ path +tag status:completed $(touch nope)',
      project: "Work",
      kanban: "local work",
      notes: 'First line\nSecond "quoted" line \\ end',
    };
    await api.save(null, fields);
    let [task] = await api.list();
    assert.equal(task.status, "pending");
    for (const key of Object.keys(fields)) assert.equal(task[key], fields[key], key);
    assert.equal(task.stage, "todo");
    await exec("task", ["rc.confirmation=off", task.uuid, "annotate", "Keep this annotation"]);
    await exec("task", ["rc.confirmation=off", task.uuid, "modify", "session:existing-session"]);
    await api.save(task.uuid, { ...fields, description: "Renamed" }, task);
    await api.move(task, "doing");
    [task] = await api.list();
    assert.equal(task.description, "Renamed");
    assert.equal(task.stage, "doing");
    assert.equal(task.session, "existing-session");
    assert.equal(task.annotations[0].description, "Keep this annotation");
    const session = { agent: "pi", id: "first-session", file: '/tmp/saved "conversation" \\ path.jsonl', cwd: "/tmp", machine: null, name: 'Board "implementation" \\ path' };
    await assert.rejects(api.linkSession(task.uuid, session), /left unchanged/);
    assert.equal((await api.list())[0].session, "existing-session");
    await exec("task", ["rc.confirmation=off", task.uuid, "modify", "session:"]);
    await api.linkSession(task.uuid, session);
    assert.deepEqual(parseSessionLinks((await api.list())[0].session), [session]);
    const second = { ...session, id: "second-session", name: "Investigation" };
    await api.linkSession(task.uuid, second);
    await api.linkSession(task.uuid, { ...session, name: "Renamed session" });
    [task] = await api.list();
    assert.equal(parseSessionLinks(task.session).length, 2);
    assert.equal(task.stage, "doing");
    assert.equal(task.description, "Renamed");
    assert.equal(task.notes, fields.notes);
    assert.equal(task.annotations[0].description, "Keep this annotation");
    const firstPr = "https://github.com/owner/repo/pull/123";
    const secondPr = "https://github.com/owner/another/pull/456";
    const prTitle = 'Review "quoted" PR \\ path\nSecond line';
    await exec("task", ["rc.confirmation=off", task.uuid, "modify", "prs:existing-pr-value"]);
    await assert.rejects(api.linkPullRequest(task.uuid, firstPr), /left unchanged/);
    assert.equal((await api.list())[0].prs, "existing-pr-value");
    await exec("task", ["rc.confirmation=off", task.uuid, "modify", "prs:"]);
    await api.linkPullRequest(task.uuid, `${firstPr}/files`, prTitle);
    await api.linkPullRequest(task.uuid, secondPr);
    await api.linkPullRequest(task.uuid, firstPr, prTitle);
    assert.equal((await api.pullRequests(task.uuid)).length, 2);
    assert.equal((await api.pullRequests(task.uuid)).find(pr => pr.url === firstPr).title, prTitle);
    await api.unlinkSession(task.uuid, session);
    assert.deepEqual(parseSessionLinks((await api.list())[0].session), [second]);
    await api.unlinkSession(task.uuid, second);
    [task] = await api.list();
    assert.equal(task.session, undefined);
    assert.equal(parsePullRequestLinks(task.prs).length, 2);
    assert.equal(task.annotations[0].description, "Keep this annotation");
    assert.equal(task.notes, fields.notes);
    await api.move(task, "review");
    [task] = await api.list();
    assert.equal(task.stage, "review");
    await api.move(task, "done");
    [task] = await api.list();
    assert.equal(task.status, "completed");
    assert.equal(taskColumn(task), "done");
    await api.save(task.uuid, { ...fields, description: "Edited after completion" }, task);
    [task] = await api.list();
    assert.equal(task.status, "completed");
    assert.equal(task.description, "Edited after completion");
    await api.move(task, "todo");
    [task] = await api.list();
    assert.equal(task.status, "pending");
    assert.equal(task.stage, "todo");
    await api.save(task.uuid, { ...fields, description: "Renamed", notes: "", kanban: "", project: "" }, task);
    [task] = await api.list();
    assert.equal(task.notes, undefined);
    assert.equal(task.kanban, undefined);
    assert.equal(task.project, undefined);
    assert.equal(parsePullRequestLinks(task.prs).length, 2);

    await api.save(null, { description: "Another ticket" });
    const otherTask = (await api.list()).find(other => other.uuid !== task.uuid);
    await api.linkSession(task.uuid, session);
    await api.linkSession(otherTask.uuid, session);
    assert.deepEqual(await api.pullRequests(otherTask.uuid), []);
    await api.linkPullRequest(otherTask.uuid, firstPr);
    assert.equal((await api.list()).find(other => other.uuid === otherTask.uuid).description, "Another ticket");
    await api.unlinkPullRequest(task.uuid, firstPr);
    assert.deepEqual((await api.pullRequests(task.uuid)).map(pr => pr.url), [secondPr]);
    assert.deepEqual((await api.pullRequests(otherTask.uuid)).map(pr => pr.url), [firstPr]);
    await api.unlinkSession(task.uuid, session);
    assert.deepEqual((await api.pullRequests(task.uuid)).map(pr => pr.url), [secondPr]);
    await api.unlinkPullRequest(task.uuid, secondPr);
    const updatedTask = (await api.list()).find(other => other.uuid === task.uuid);
    assert.equal(updatedTask.prs, undefined);
    assert.equal(updatedTask.description, "Renamed");
    assert.equal(updatedTask.annotations[0].description, "Keep this annotation");
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
});
