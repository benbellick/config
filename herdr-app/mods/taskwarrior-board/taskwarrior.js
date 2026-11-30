import { parseSessionLinks, serializeSessionLinks, sameSession, validateSession } from "./sessions.js";

export const columns = [
  { id: "todo", title: "Todo" },
  { id: "doing", title: "Doing" },
  { id: "review", title: "In Review" },
  { id: "done", title: "Done" },
];

const options = ["rc.confirmation=off", "rc.recurrence.confirmation=off", "rc.bulk=0", "rc.context=", "rc.verbose=nothing"];
const uuidPattern = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i;

export function taskColumn(task) {
  if (task.status === "completed") return "done";
  return ["todo", "doing", "review"].includes(task.stage) ? task.stage : "todo";
}

export function hasUnknownStage(task) {
  return task.status !== "completed" && Boolean(task.stage) && !["todo", "doing", "review"].includes(task.stage);
}

export function visibleTasks(tasks, board = "", search = "") {
  const query = search.trim().toLowerCase();
  return tasks.filter(task => ["pending", "waiting", "completed"].includes(task.status))
    .filter(task => !board || task.kanban === board)
    .filter(task => !query || [task.description, task.project, task.kanban, ...(task.tags ?? [])]
      .some(value => String(value ?? "").toLowerCase().includes(query)))
    .sort((a, b) => Number(b.urgency ?? 0) - Number(a.urgency ?? 0) || a.uuid.localeCompare(b.uuid));
}

function attribute(name, value) {
  // Taskwarrior strips the outer quotes; argv values bypass shell escaping.
  return `${name}:"${String(value)}"`;
}

function validateUuid(uuid) {
  if (!uuidPattern.test(uuid)) throw new Error("A valid task UUID is required.");
}

export function createTaskwarrior(exec) {
  async function command(args) {
    const result = await exec("task", [...options, ...args], { timeout: 15000 });
    if (result.code !== 0) throw new Error(result.stderr.trim() || result.stdout.trim() || `Taskwarrior exited with code ${result.code}.`);
    return result.stdout;
  }

  async function updateSessions(uuid, update) {
    validateUuid(uuid);
    const tasks = JSON.parse(await command([uuid, "export"]));
    const task = tasks.find(task => task.uuid === uuid);
    if (!task || !["pending", "waiting", "completed"].includes(task.status)) throw new Error("This task is no longer available. Refresh the board.");
    const value = serializeSessionLinks(update(parseSessionLinks(task.session)));
    if (value !== (task.session ?? "")) await command([uuid, "modify", attribute("session", value)]);
  }

  return {
    async linkSession(uuid, session) {
      validateSession(session);
      await updateSessions(uuid, current => [...current.filter(link => !sameSession(link, session)), session]);
    },
    async unlinkSession(uuid, session) {
      validateSession(session);
      await updateSessions(uuid, current => current.filter(link => !sameSession(link, session)));
    },
    async list() {
      const tasks = JSON.parse(await command(["rc.json.array=on", "export"]));
      if (!Array.isArray(tasks) || tasks.some(task => !uuidPattern.test(task.uuid) || typeof task.description !== "string")) {
        throw new Error("Taskwarrior returned an invalid task list.");
      }
      return tasks;
    },
    async save(uuid, fields, original = {}) {
      if (!fields.description.trim()) throw new Error("Enter a task title.");
      if (uuid) validateUuid(uuid);
      const attributes = ["description", "project", "kanban", "notes"]
        .filter(name => String(fields[name] ?? "") !== String(original[name] ?? ""))
        .map(name => attribute(name, fields[name] ?? ""));
      if (uuid && attributes.length === 0) return;
      await command(uuid ? [uuid, "modify", ...attributes] : ["add", ...attributes, "stage:todo"]);
    },
    async move(task, column) {
      validateUuid(task.uuid);
      if (!columns.some(item => item.id === column)) throw new Error("Unknown board column.");
      if (!["pending", "completed"].includes(task.status)) {
        throw new Error("This task is waiting or unavailable. Update it in Taskwarrior before moving it.");
      }
      if (task.status === "pending" && column === "done") {
        if (task.recur) throw new Error("Complete recurring tasks in Taskwarrior so you can review its recurrence prompts.");
        await command([task.uuid, "done"]);
      } else if (column !== "done") {
        await command([task.uuid, "modify", `stage:${column}`, ...(task.status === "completed" ? ["status:pending"] : [])]);
      }
    },
  };
}
