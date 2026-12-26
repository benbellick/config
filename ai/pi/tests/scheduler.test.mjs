import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pathToFileURL, fileURLToPath } from "node:url";
import test from "node:test";

const packageRoot = process.env.PI_PACKAGE_ROOT ?? join(execFileSync("npm", ["root", "-g"], { encoding: "utf8" }).trim(), "@earendil-works/pi-coding-agent");
const { loadExtensions, createExtensionRuntime } = await import(pathToFileURL(join(packageRoot, "dist/core/extensions/loader.js")));
const { SessionManager } = await import(pathToFileURL(join(packageRoot, "dist/core/session-manager.js")));
const extensionPath = fileURLToPath(new URL("../extensions/scheduler.ts", import.meta.url));

async function setup(sessionManager = SessionManager.inMemory()) {
	const runtime = createExtensionRuntime();
	const sentMessages = [];
	runtime.appendEntry = (type, data) => sessionManager.appendCustomEntry(type, data);
	runtime.sendMessage = (message, options) => sentMessages.push({ message, options });
	const result = await loadExtensions([extensionPath], process.cwd(), undefined, runtime);
	assert.deepEqual(result.errors, []);
	const extension = result.extensions[0];
	const tool = extension.tools.get("schedule").definition;
	const notifications = [];
	const statuses = [];
	const ctx = {
		hasUI: true,
		mode: "tui",
		sessionManager,
		ui: {
			notify: (...args) => notifications.push(args),
			setStatus: (key, value) => statuses.push([key, value]),
		},
	};
	const emit = async (eventName, event = {}) => {
		for (const handler of extension.handlers.get(eventName) ?? []) {
			await handler(event, ctx);
		}
	};
	await emit("session_start", { type: "session_start", reason: "startup" });
	return {
		ctx,
		extension,
		sentMessages,
		notifications,
		statuses,
		emit,
		call: (params) => tool.execute("test", params, undefined, undefined, ctx),
		command: (args) => extension.commands.get("schedule").handler(args, ctx),
	};
}

test("create, list, cancel, and clear tasks with status updates", async () => {
	const { call, statuses, emit } = await setup();
	try {
		assert.deepEqual((await call({ action: "list" })).details.tasks, []);

		const created = await call({ action: "create", interval: "1h30m", prompt: "Check Slack thread", recurring: true });
		assert.equal(created.details.task.id, "t1");
		assert.equal(created.details.task.intervalMs, 5_400_000);
		assert.equal(created.details.task.recurring, true);
		assert.deepEqual(statuses.at(-1), ["scheduler", "⏱ 1 scheduled"]);

		await call({ action: "create", interval: "15m", prompt: "Ping reviewer" });
		assert.deepEqual(statuses.at(-1), ["scheduler", "⏱ 2 scheduled"]);
		assert.equal((await call({ action: "list" })).details.tasks.length, 2);

		await call({ action: "cancel", id: "t1" });
		assert.equal((await call({ action: "list" })).details.tasks.length, 1);
		assert.deepEqual(statuses.at(-1), ["scheduler", "⏱ 1 scheduled"]);

		await assert.rejects(call({ action: "cancel", id: "missing" }), /No scheduled task/);

		const cleared = await call({ action: "clear" });
		assert.equal(cleared.details.cleared, 1);
		assert.deepEqual(statuses.at(-1), ["scheduler", undefined]);
	} finally {
		await emit("session_shutdown", { type: "session_shutdown", reason: "quit" });
	}
});

test("rejects invalid intervals and empty prompts", async () => {
	const { call, emit } = await setup();
	try {
		for (const interval of [undefined, "", "0s", "abc", "5x", "31d", "-5m"]) {
			await assert.rejects(call({ action: "create", interval, prompt: "Check" }), /interval/i);
		}
		for (const prompt of [undefined, "", "   "]) {
			await assert.rejects(call({ action: "create", interval: "1m", prompt }), /prompt/i);
		}
		assert.deepEqual((await call({ action: "list" })).details.tasks, []);
	} finally {
		await emit("session_shutdown", { type: "session_shutdown", reason: "quit" });
	}
});

test("one-shot task fires sendMessage and removes itself", async () => {
	const { call, sentMessages, emit } = await setup();
	try {
		await call({ action: "create", interval: "1s", prompt: "Check CI", recurring: false });
		await new Promise((resolve) => setTimeout(resolve, 1_150));

		assert.equal(sentMessages.length, 1);
		assert.equal(sentMessages[0].message.customType, "ben.scheduler");
		assert.match(sentMessages[0].message.content, /Check CI/);
		assert.deepEqual(sentMessages[0].options, { triggerTurn: true, deliverAs: "followUp" });
		assert.deepEqual((await call({ action: "list" })).details.tasks, []);
	} finally {
		await emit("session_shutdown", { type: "session_shutdown", reason: "quit" });
	}
});

test("recurring task fires repeatedly until shutdown", async () => {
	const { call, sentMessages, emit } = await setup();
	await call({ action: "create", interval: "1s", prompt: "Poll thread", recurring: true });
	await new Promise((resolve) => setTimeout(resolve, 1_150));
	assert.equal(sentMessages.length, 1);
	assert.equal((await call({ action: "list" })).details.tasks.length, 1);

	await emit("session_shutdown", { type: "session_shutdown", reason: "quit" });
	await new Promise((resolve) => setTimeout(resolve, 1_150));
	assert.equal(sentMessages.length, 1);
});

test("scheduled tasks survive disk resume and follow branch history", async () => {
	const directory = mkdtempSync(join(tmpdir(), "pi-scheduler-"));
	try {
		const manager = SessionManager.create(process.cwd(), directory);
		manager.appendMessage({ role: "user", content: "hello", timestamp: Date.now() });
		const first = await setup(manager);
		await first.call({ action: "create", interval: "1h", prompt: "First check", recurring: true });
		const savedLeaf = manager.getLeafId();
		await first.call({ action: "create", interval: "2h", prompt: "Second check", recurring: true });
		manager.branch(savedLeaf);
		await first.emit("session_tree", { type: "session_tree" });
		assert.equal((await first.call({ action: "list" })).details.tasks.length, 1);
		assert.equal((await first.call({ action: "list" })).details.tasks[0].prompt, "First check");
		await first.emit("session_shutdown", { type: "session_shutdown", reason: "quit" });

		const resumed = await setup(SessionManager.open(manager.getSessionFile()));
		try {
			const tasks = (await resumed.call({ action: "list" })).details.tasks;
			assert.equal(tasks.length, 2);
			assert.equal(tasks[0].prompt, "First check");
		} finally {
			await resumed.emit("session_shutdown", { type: "session_shutdown", reason: "quit" });
		}
	} finally {
		rmSync(directory, { recursive: true, force: true });
	}
});

test("/schedule command supports recurring, once, list, cancel, and clear", async () => {
	const { command, call, notifications, emit } = await setup();
	try {
		await command("1h Check Slack thread");
		await command("once 10m Follow up");
		assert.equal((await call({ action: "list" })).details.tasks.length, 2);

		await command("list");
		assert.match(notifications.at(-1)[0], /Check Slack thread/);
		assert.match(notifications.at(-1)[0], /Follow up/);

		await command("cancel t1");
		assert.equal((await call({ action: "list" })).details.tasks.length, 1);

		await command("clear");
		assert.equal((await call({ action: "list" })).details.tasks.length, 0);
	} finally {
		await emit("session_shutdown", { type: "session_shutdown", reason: "quit" });
	}
});
