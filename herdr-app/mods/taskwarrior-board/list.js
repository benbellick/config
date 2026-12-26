const priorityRanks = { H: 3, M: 2, L: 1 };
const statusRanks = { doing: 0, review: 1, todo: 2, waiting: 3 };

export function taskStatus(task) {
  if (task.status === "completed") return "Done";
  if (task.status === "waiting") return "Waiting";
  return { todo: "Todo", doing: "In progress", review: "In review" }[task.stage || "todo"] || task.stage;
}

export function priorityName(priority) {
  return { H: "High", M: "Medium", L: "Low" }[priority] || priority || "—";
}

export function taskDate(value) {
  if (!value) return null;
  const date = new Date(value.replace(/^(\d{4})(\d{2})(\d{2})T(\d{2})(\d{2})(\d{2})Z$/, "$1-$2-$3T$4:$5:$6Z"));
  return Number.isFinite(date.getTime()) ? date : null;
}

function urgency(task) {
  return task.urgency != null && task.urgency !== "" && Number.isFinite(Number(task.urgency)) ? Number(task.urgency) : null;
}

function sortValue(task, key) {
  if (key === "priority") return priorityRanks[task.priority] ?? null;
  if (key === "status") return statusRanks[task.status === "waiting" ? "waiting" : task.stage || "todo"] ?? 4;
  if (key === "due") return taskDate(task.due)?.getTime() ?? null;
  if (key === "project") return task.project || null;
  if (key === "description") return task.description;
  return urgency(task);
}

function compareValues(left, right, direction) {
  if (left == null && right == null) return 0;
  if (left == null) return 1;
  if (right == null) return -1;
  const difference = typeof left === "string" ? left.localeCompare(right, undefined, { numeric: true, sensitivity: "base" }) : left - right;
  return direction === "desc" ? -difference : difference;
}

/** Keep completed tasks below the active list, with the most recent completions first. */
export function taskSections(tasks, key = "urgency", direction = "desc") {
  const tieBreak = (a, b) => compareValues(urgency(a), urgency(b), "desc") || a.uuid.localeCompare(b.uuid);
  return {
    active: tasks.filter(task => ["pending", "waiting"].includes(task.status)).sort((a, b) =>
      compareValues(sortValue(a, key), sortValue(b, key), direction) || tieBreak(a, b)),
    done: tasks.filter(task => task.status === "completed").sort((a, b) =>
      compareValues(taskDate(a.end)?.getTime(), taskDate(b.end)?.getTime(), "desc") || a.uuid.localeCompare(b.uuid)),
  };
}
