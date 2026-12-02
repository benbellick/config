import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import test from "node:test";

const packageRoot = process.env.PI_PACKAGE_ROOT ?? join(execFileSync("npm", ["root", "-g"], { encoding: "utf8" }).trim(), "@earendil-works/pi-coding-agent");
const { loadExtensions, createExtensionRuntime } = await import(pathToFileURL(join(packageRoot, "dist/core/extensions/loader.js")));
const { SessionManager } = await import(pathToFileURL(join(packageRoot, "dist/core/session-manager.js")));
const { AgentSession } = await import(pathToFileURL(join(packageRoot, "dist/core/agent-session.js")));
const extensionPath = fileURLToPath(new URL("../extensions/undo.ts", import.meta.url));

function user(manager, content) {
	return manager.appendMessage({ role: "user", content, timestamp: Date.now() });
}

function assistant(manager, text = "Reply") {
	return manager.appendMessage({ role: "assistant", content: [{ type: "text", text }], api: "openai-responses", provider: "openai", model: "test", usage: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, totalTokens: 0, cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, total: 0 } }, stopReason: "stop", timestamp: Date.now() });
}

async function setup(manager = SessionManager.inMemory()) {
	const runtime = createExtensionRuntime();
	runtime.appendEntry = (type, data) => manager.appendCustomEntry(type, data);
	const result = await loadExtensions([extensionPath], process.cwd(), undefined, runtime);
	assert.deepEqual(result.errors, []);
	const command = result.extensions[0].commands.get("undo");
	const state = { idle: true, pending: false, cancelled: false, error: null, gate: null, editor: "", notifications: [], navigations: [] };

	// Exercise Pi's real navigation and context projection without starting an agent or loading tools/providers.
	const session = Object.assign(Object.create(AgentSession.prototype), {
		sessionManager: manager,
		agent: { state: { isStreaming: false, messages: manager.buildSessionProjection().messages } },
		_entryIdsByMessage: new WeakMap(),
		_extensionRunner: { hasHandlers: () => state.cancelled, emit: async () => ({ cancel: state.cancelled }) },
		_restoreToolsFromTranscript() {},
		_resolveIdleWaitIfIdle() {},
	});
	const ctx = {
		hasUI: true,
		sessionManager: manager,
		isIdle: () => state.idle,
		hasPendingMessages: () => state.pending,
		ui: { notify: (...args) => state.notifications.push(args), setEditorText: text => { state.editor = text; } },
		navigateTree: async (target, options) => {
			state.navigations.push({ target, options });
			if (state.error) throw new Error(state.error);
			if (state.gate) await state.gate;
			return session.navigateTree(target, options);
		},
	};
	return { manager, session, state, ctx, undo: (args = "") => command.handler(args, ctx) };
}

const prompts = manager => manager.buildSessionProjection().messages.filter(message => message.role === "user").map(message => message.content);

test("undo removes the latest prompt, responses, and tool results from active context and restores the prompt", async () => {
	const manager = SessionManager.inMemory();
	user(manager, "First prompt"); assistant(manager, "First reply");
	const target = user(manager, "Second prompt\nwith another line");
	assistant(manager, "Working on it");
	manager.appendMessage({ role: "toolResult", toolCallId: "call", toolName: "write", content: [{ type: "text", text: "Wrote file" }], isError: false, timestamp: Date.now() });
	const oldLeaf = assistant(manager, "Done");
	manager.appendCustomEntry("saved-metadata", { value: true });
	const { undo, state, session } = await setup(manager);
	await undo();
	assert.deepEqual(state.navigations, [{ target, options: { summarize: false } }]);
	assert.equal(state.editor, "Second prompt\nwith another line");
	assert.deepEqual(prompts(manager), ["First prompt"]);
	assert.equal(session.agent.state.messages.some(message => message.role === "toolResult"), false);
	assert.ok(manager.getEntry(oldLeaf));
	manager.branch(oldLeaf);
	assert.deepEqual(prompts(manager), ["First prompt", "Second prompt\nwith another line"]);
});

test("undo works for the first turn, an unanswered prompt at the current leaf, and consecutive prompts", async () => {
	for (const hasReply of [true, false]) {
		const { manager, undo, state } = await setup();
		user(manager, "Only prompt");
		if (hasReply) assistant(manager);
		await undo();
		assert.deepEqual(prompts(manager), []);
		assert.equal(state.editor, "Only prompt");
		await undo();
		assert.equal(state.notifications.at(-1)[0], "Nothing to undo.");
	}
	const { manager, undo, state } = await setup();
	user(manager, "Earlier prompt");
	user(manager, "Latest steering prompt");
	await undo();
	assert.deepEqual(prompts(manager), ["Earlier prompt"]);
	assert.equal(state.editor, "Latest steering prompt");
});

test("repeated undo follows only the active branch, including across compaction", async () => {
	const manager = SessionManager.inMemory();
	const first = user(manager, "First prompt"); assistant(manager);
	user(manager, "Second prompt"); assistant(manager);
	const originalLeaf = manager.getLeafId();
	manager.appendCompaction("Summary", first, 100);
	const { undo, state } = await setup(manager);
	await undo();
	assert.deepEqual(prompts(manager), ["First prompt"]);
	assert.equal(state.editor, "Second prompt");
	await undo();
	assert.deepEqual(prompts(manager), []);
	assert.equal(state.editor, "First prompt");
	manager.branch(originalLeaf);
	user(manager, "Alternate branch"); assistant(manager);
	await undo();
	assert.equal(state.editor, "Alternate branch");
	assert.deepEqual(prompts(manager), ["First prompt", "Second prompt"]);
});

test("busy runs, queued messages, unsupported modes, and arguments leave the branch alone", async () => {
	const { manager, undo, state, ctx } = await setup();
	user(manager, "Prompt"); assistant(manager);
	const leaf = manager.getLeafId();
	state.idle = false; await undo();
	state.idle = true; state.pending = true; await undo();
	state.pending = false; ctx.hasUI = false; await undo();
	ctx.hasUI = true; await undo("2");
	assert.equal(manager.getLeafId(), leaf);
	assert.equal(state.navigations.length, 0);
	assert.equal(state.editor, "");
});

test("cancelled or failed navigation does not replace the editor and the command can be retried", async () => {
	const { manager, undo, state } = await setup();
	user(manager, "Prompt"); assistant(manager);
	const leaf = manager.getLeafId();
	state.editor = "Existing draft";
	state.cancelled = true; await undo();
	assert.equal(manager.getLeafId(), leaf);
	assert.equal(state.editor, "Existing draft");
	state.cancelled = false; state.error = "Compaction in progress"; await undo();
	assert.equal(manager.getLeafId(), leaf);
	assert.equal(state.editor, "Existing draft");
	assert.match(state.notifications.at(-1)[0], /Could not undo: Compaction in progress/);
	state.error = null; await undo();
	assert.deepEqual(prompts(manager), []);
	assert.equal(state.editor, "Prompt");
});

test("overlapping undo commands cannot rewind two turns", async () => {
	const { manager, undo, state } = await setup();
	user(manager, "First"); assistant(manager);
	user(manager, "Second"); assistant(manager);
	let finish;
	state.gate = new Promise(resolve => { finish = resolve; });
	const running = undo();
	await undo();
	finish(); await running;
	assert.equal(state.navigations.length, 1);
	assert.deepEqual(prompts(manager), ["First"]);
});

test("image prompts restore their text and warn that images must be reattached", async () => {
	const { manager, undo, state } = await setup();
	user(manager, [{ type: "text", text: "Look at " }, { type: "image", mimeType: "image/png", data: "image" }, { type: "text", text: "this" }]);
	assistant(manager);
	await undo();
	assert.equal(state.editor, "Look at this");
	assert.match(state.notifications.at(-1)[0], /Reattach any images/);
	assert.deepEqual(prompts(manager), []);
});

test("undo survives disk resume while preserving old history and project files", async () => {
	const directory = mkdtempSync(join(tmpdir(), "pi-undo-"));
	try {
		const path = join(directory, "project.txt");
		writeFileSync(path, "Keep the changes Pi made\n");
		const manager = SessionManager.create(directory, directory);
		user(manager, "First"); assistant(manager);
		user(manager, "Second");
		const oldLeaf = assistant(manager);
		const { undo } = await setup(manager);
		await undo();
		const resumed = SessionManager.open(manager.getSessionFile());
		assert.deepEqual(prompts(resumed), ["First"]);
		assert.ok(resumed.getEntry(oldLeaf));
		assert.equal(readFileSync(path, "utf8"), "Keep the changes Pi made\n");
	} finally {
		rmSync(directory, { recursive: true, force: true });
	}
});
