import type { ExtensionAPI, ExtensionContext } from "@earendil-works/pi-coding-agent";
import { Type } from "typebox";

type ScheduledTask = {
	id: string;
	prompt: string;
	intervalMs: number;
	recurring: boolean;
	nextRunAt: number;
	createdAt: number;
};

const ENTRY_TYPE = "ben.scheduler";
const STATUS_KEY = "scheduler";
const MAX_TIMEOUT_MS = 2_147_483_647;
const MIN_INTERVAL_MS = 1_000;
const MAX_INTERVAL_MS = 30 * 24 * 60 * 60 * 1_000;

const UNIT_MS: Record<string, number> = {
	s: 1_000,
	m: 60_000,
	h: 3_600_000,
	d: 86_400_000,
};

export function parseDuration(raw: string | undefined): number {
	const value = raw?.trim().toLowerCase();
	if (!value) {
		throw new Error('Provide an interval like "30s", "15m", "1h", or "1h30m".');
	}
	const tokenPattern = /(\d+)\s*([smhd])/g;
	let total = 0;
	let consumed = 0;
	for (const match of value.matchAll(tokenPattern)) {
		if (match.index !== consumed) {
			throw new Error(`Invalid interval "${raw}". Use combinations of s, m, h, d (e.g. "15m", "1h30m").`);
		}
		consumed = match.index + match[0].length;
		total += Number(match[1]) * UNIT_MS[match[2]];
	}
	if (consumed !== value.length || total <= 0) {
		throw new Error(`Invalid interval "${raw}". Use combinations of s, m, h, d (e.g. "15m", "1h30m").`);
	}
	if (total < MIN_INTERVAL_MS || total > MAX_INTERVAL_MS) {
		throw new Error("Interval must be between 1s and 30d.");
	}
	return total;
}

export function formatDuration(ms: number): string {
	if (ms < 1_000) return "<1s";
	const parts: string[] = [];
	let remaining = Math.floor(ms / 1_000);
	for (const [unit, size] of [["d", 86_400], ["h", 3_600], ["m", 60], ["s", 1]] as const) {
		if (remaining >= size) {
			parts.push(`${Math.floor(remaining / size)}${unit}`);
			remaining %= size;
		}
	}
	return parts.join("");
}

function validatePrompt(raw: string | undefined): string {
	const prompt = raw?.trim();
	if (!prompt) {
		throw new Error("Provide a non-empty prompt to run when the schedule fires.");
	}
	return prompt;
}

function readTasks(ctx: ExtensionContext): ScheduledTask[] {
	for (const entry of ctx.sessionManager.getBranch().slice().reverse()) {
		if (entry.type === "custom" && entry.customType === ENTRY_TYPE) {
			const data = entry.data as { tasks?: ScheduledTask[] } | undefined;
			if (Array.isArray(data?.tasks)) {
				return data.tasks.map((task) => ({ ...task }));
			}
		}
	}
	return [];
}

function formatTaskLine(task: ScheduledTask, now: number): string {
	const kind = task.recurring ? `every ${formatDuration(task.intervalMs)}` : `once (${formatDuration(task.intervalMs)})`;
	const inText = task.nextRunAt > now ? `in ${formatDuration(task.nextRunAt - now)}` : "due now";
	return `${task.id} [${kind}, next ${inText}]: ${task.prompt}`;
}

export default function scheduler(pi: ExtensionAPI) {
	const timers = new Map<string, ReturnType<typeof setTimeout>>();
	let tasks: ScheduledTask[] = [];
	let currentCtx: ExtensionContext | undefined;
	let generation = 0;
	let nextId = 1;

	function clearAllTimers(): void {
		for (const timer of timers.values()) {
			clearTimeout(timer);
		}
		timers.clear();
	}

	function updateStatus(ctx: ExtensionContext | undefined = currentCtx): void {
		if (!ctx?.hasUI) return;
		ctx.ui.setStatus(STATUS_KEY, tasks.length ? `⏱ ${tasks.length} scheduled` : undefined);
	}

	function persist(): void {
		pi.appendEntry(ENTRY_TYPE, { tasks: tasks.map((task) => ({ ...task })) });
		updateStatus();
	}

	function armTask(task: ScheduledTask, expectedGeneration: number): void {
		const existing = timers.get(task.id);
		if (existing) clearTimeout(existing);

		const remaining = Math.max(0, task.nextRunAt - Date.now());
		const delay = Math.min(remaining, MAX_TIMEOUT_MS);

		const timer = setTimeout(() => {
			timers.delete(task.id);
			if (generation !== expectedGeneration) return;

			const active = tasks.find((candidate) => candidate.id === task.id);
			if (!active) return;

			if (active.nextRunAt - Date.now() > 50) {
				armTask(active, expectedGeneration);
				return;
			}

			if (active.recurring) {
				active.nextRunAt = Date.now() + active.intervalMs;
				persist();
				armTask(active, expectedGeneration);
			} else {
				tasks = tasks.filter((candidate) => candidate.id !== active.id);
				persist();
			}

			const header = active.recurring
				? `[Scheduled recurring task ${active.id} (${formatDuration(active.intervalMs)})]`
				: `[Scheduled reminder ${active.id}]`;

			pi.sendMessage(
				{
					customType: ENTRY_TYPE,
					content: `${header}\n${active.prompt}`,
					display: true,
					details: { taskId: active.id, recurring: active.recurring, intervalMs: active.intervalMs },
				},
				{ triggerTurn: true, deliverAs: "followUp" },
			);
		}, delay);

		timer.unref?.();
		timers.set(task.id, timer);
	}

	function hydrate(ctx: ExtensionContext): void {
		generation += 1;
		clearAllTimers();
		currentCtx = ctx;

		const now = Date.now();
		const loaded = readTasks(ctx);
		const active: ScheduledTask[] = [];
		let changed = false;

		for (const task of loaded) {
			const numericId = Number(task.id.replace(/^t/, ""));
			if (Number.isInteger(numericId) && numericId >= nextId) {
				nextId = numericId + 1;
			}
			if (task.nextRunAt <= now) {
				changed = true;
				if (!task.recurring) continue;
				task.nextRunAt = now + task.intervalMs;
			}
			active.push(task);
		}

		tasks = active;
		if (changed) {
			persist();
		} else {
			updateStatus(ctx);
		}
		for (const task of tasks) {
			armTask(task, generation);
		}
	}

	function createTask(interval: string | undefined, prompt: string | undefined, recurring: boolean, ctx: ExtensionContext): ScheduledTask {
		currentCtx = ctx;
		const intervalMs = parseDuration(interval);
		const cleanPrompt = validatePrompt(prompt);
		const now = Date.now();
		const task: ScheduledTask = {
			id: `t${nextId++}`,
			prompt: cleanPrompt,
			intervalMs,
			recurring,
			nextRunAt: now + intervalMs,
			createdAt: now,
		};
		tasks = [...tasks, task];
		persist();
		armTask(task, generation);
		return task;
	}

	function cancelTask(id: string | undefined, ctx: ExtensionContext): ScheduledTask {
		currentCtx = ctx;
		const trimmed = id?.trim();
		if (!trimmed) throw new Error("Provide the task id to cancel.");
		const existing = tasks.find((task) => task.id === trimmed);
		if (!existing) throw new Error(`No scheduled task with id "${trimmed}".`);
		const timer = timers.get(existing.id);
		if (timer) {
			clearTimeout(timer);
			timers.delete(existing.id);
		}
		tasks = tasks.filter((task) => task.id !== existing.id);
		persist();
		return existing;
	}

	function clearTasks(ctx: ExtensionContext): number {
		currentCtx = ctx;
		const count = tasks.length;
		clearAllTimers();
		tasks = [];
		if (count > 0) persist();
		else updateStatus(ctx);
		return count;
	}

	pi.on("session_start", (_event, ctx) => hydrate(ctx));
	pi.on("session_tree", (_event, ctx) => hydrate(ctx));
	pi.on("session_shutdown", () => {
		generation += 1;
		clearAllTimers();
		tasks = [];
		updateStatus();
		currentCtx = undefined;
	});

	pi.registerTool({
		name: "schedule",
		label: "Schedule",
		description:
			"Schedule one-shot reminders or recurring prompts that wake this session on a timer. Actions: create (interval, prompt, recurring?), list, cancel (id), clear. Intervals use s/m/h/d (e.g. '30s', '15m', '1h', '1h30m'). Tasks run only while this session stays open.",
		promptSnippet: "Schedule one-shot or recurring prompts to wake this session on a timer.",
		promptGuidelines: [
			"Use schedule when the user asks to check something periodically, poll on an interval, or set a reminder in this session.",
			"When a recurring scheduled task fires and its stop condition is satisfied, cancel it with schedule(action: 'cancel', id).",
		],
		parameters: Type.Object({
			action: Type.Union([
				Type.Literal("create"),
				Type.Literal("list"),
				Type.Literal("cancel"),
				Type.Literal("clear"),
			]),
			interval: Type.Optional(Type.String({ description: "Delay or repeat interval, e.g. '30s', '15m', '1h', '1h30m'. Required for create." })),
			prompt: Type.Optional(Type.String({ description: "Instruction to run when the timer fires. Required for create." })),
			recurring: Type.Optional(Type.Boolean({ description: "Repeat on the given interval (default: false for a one-shot reminder)." })),
			id: Type.Optional(Type.String({ description: "Task ID to cancel (e.g. 't1'). Required for cancel." })),
		}),
		executionMode: "sequential",
		async execute(_toolCallId, params, _signal, _onUpdate, ctx) {
			currentCtx = ctx;
			if (params.action === "list") {
				const now = Date.now();
				const text = tasks.length ? tasks.map((task) => formatTaskLine(task, now)).join("\n") : "No scheduled tasks.";
				return { content: [{ type: "text", text }], details: { tasks: tasks.map((task) => ({ ...task })) } };
			}
			if (params.action === "create") {
				const task = createTask(params.interval, params.prompt, params.recurring ?? false, ctx);
				return {
					content: [{ type: "text", text: `Scheduled ${formatTaskLine(task, Date.now())}` }],
					details: { task },
				};
			}
			if (params.action === "cancel") {
				const removed = cancelTask(params.id, ctx);
				return {
					content: [{ type: "text", text: `Cancelled ${removed.id}: ${removed.prompt}` }],
					details: { task: removed },
				};
			}
			const count = clearTasks(ctx);
			return {
				content: [{ type: "text", text: count ? `Cancelled ${count} scheduled task(s).` : "No scheduled tasks to cancel." }],
				details: { cleared: count },
			};
		},
	});

	pi.registerCommand("schedule", {
		description: "Manage scheduled prompts: /schedule [list | <interval> <prompt> | once <interval> <prompt> | cancel <id> | clear]",
		handler: async (args, ctx) => {
			const trimmed = args.trim();
			if (!trimmed || trimmed === "list") {
				const now = Date.now();
				const msg = tasks.length ? tasks.map((task) => formatTaskLine(task, now)).join("\n") : "No scheduled tasks.";
				ctx.ui.notify(msg, "info");
				return;
			}
			const [first, ...rest] = trimmed.split(/\s+/);
			try {
				if (first === "clear") {
					const count = clearTasks(ctx);
					ctx.ui.notify(count ? `Cancelled ${count} scheduled task(s).` : "No scheduled tasks.", "info");
					return;
				}
				if (first === "cancel") {
					const removed = cancelTask(rest[0], ctx);
					ctx.ui.notify(`Cancelled ${removed.id}: ${removed.prompt}`, "info");
					return;
				}
				if (first === "once") {
					const [interval, ...promptParts] = rest;
					const task = createTask(interval, promptParts.join(" "), false, ctx);
					ctx.ui.notify(`Scheduled ${formatTaskLine(task, Date.now())}`, "info");
					return;
				}
				const task = createTask(first, rest.join(" "), true, ctx);
				ctx.ui.notify(`Scheduled ${formatTaskLine(task, Date.now())}`, "info");
			} catch (error) {
				ctx.ui.notify(error instanceof Error ? error.message : String(error), "warning");
			}
		},
	});
}
