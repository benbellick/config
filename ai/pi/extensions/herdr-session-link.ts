import type { ExtensionAPI, ExtensionContext } from "@earendil-works/pi-coding-agent";
import { sessionLabel } from "../../../herdr-app/mods/taskwarrior-board/sessions.js";
import { savedPullRequests } from "../../../herdr-app/mods/session-prs/links.js";

/** Publishes the saved Pi conversation behind a Herdr terminal for task links. */
export default function herdrSessionLink(pi: ExtensionAPI) {
  const terminal = process.env.HC_TERMINAL_ID;
  if (!terminal) return;

  async function publish(ctx: ExtensionContext, clear = false) {
    if (ctx.mode !== "tui") return;
    const file = ctx.sessionManager.getSessionFile();
    const id = ctx.sessionManager.getSessionId();
    const session = file && !clear ? {
      agent: "pi",
      id,
      file,
      cwd: ctx.cwd,
      machine: null,
      name: ctx.sessionManager.getSessionName() || `Pi · ${id.slice(0, 8)}`,
    } : null;
    try {
      const value = session ? JSON.stringify({ session, pid: process.pid, prs: savedPullRequests(ctx.sessionManager.getBranch()) }) : "";
      const result = await pi.exec("hc", ["label", terminal!, `${sessionLabel}=${value}`], { timeout: 3000 });
      if (result.code !== 0) throw new Error(result.stderr.trim() || "herdr-core rejected the session label");
    } catch (error) {
      if (!clear) ctx.ui.notify(`Herdr session tracking failed. ${error instanceof Error ? error.message : String(error)}`, "warning");
    }
  }

  pi.on("session_start", async (_event, ctx) => { await publish(ctx); });
  pi.on("session_info_changed", async (_event, ctx) => { await publish(ctx); });
  pi.on("agent_start", async (_event, ctx) => { await publish(ctx); });
  pi.on("agent_end", async (_event, ctx) => { await publish(ctx); });
  pi.on("session_tree", async (_event, ctx) => { await publish(ctx); });
  pi.on("tool_result", async (event, ctx) => { if (event.toolName === "saved_links") await publish(ctx); });
  pi.on("session_shutdown", async (_event, ctx) => { await publish(ctx, true); });
}
