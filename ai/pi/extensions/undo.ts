import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

export default function (pi: ExtensionAPI) {
	let isUndoing = false;

	pi.registerCommand("undo", {
		description: "Undo the latest conversation turn and restore its prompt. Files stay unchanged.",
		handler: async (args, ctx) => {
			if (args.trim()) {
				ctx.ui.notify("Usage: /undo", "warning");
				return;
			}
			if (!ctx.hasUI) return;
			if (isUndoing || !ctx.isIdle() || ctx.hasPendingMessages()) {
				ctx.ui.notify("Wait for Pi to finish, or press Escape to stop it, then run /undo.", "warning");
				return;
			}

			const entry = ctx.sessionManager.getBranch().findLast(entry => entry.type === "message" && entry.message.role === "user");
			if (entry?.type !== "message" || entry.message.role !== "user") {
				ctx.ui.notify("Nothing to undo.", "info");
				return;
			}

			isUndoing = true;
			try {
				// Pi treats navigation to the current leaf as a no-op, even for an unanswered user prompt.
				if (ctx.sessionManager.getLeafId() === entry.id) pi.appendEntry("ben.undo", { entryId: entry.id });
				const result = await ctx.navigateTree(entry.id, { summarize: false });
				if (result.cancelled) return;
				// Tree navigation changes an in-memory pointer; an entry makes that position survive restart.
				pi.appendEntry("ben.undo", { entryId: entry.id });

				const content = entry.message.content;
				ctx.ui.setEditorText(typeof content === "string" ? content : content.filter(part => part.type === "text").map(part => part.text).join(""));
				ctx.ui.notify("Last conversation turn undone. Files are unchanged. Use /tree to recover the old turn.", "info");
				if (Array.isArray(content) && content.some(part => part.type === "image")) {
					ctx.ui.notify("Reattach any images before resending. The originals remain in /tree.", "warning");
				}
			} catch (error) {
				ctx.ui.notify(`Could not undo: ${error instanceof Error ? error.message : String(error)}`, "error");
			} finally {
				isUndoing = false;
			}
		},
	});
}
