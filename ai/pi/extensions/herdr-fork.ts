import { SessionManager, type ExtensionAPI } from "@earendil-works/pi-coding-agent";
import { randomUUID } from "node:crypto";
import { access } from "node:fs/promises";
import { setTimeout as delay } from "node:timers/promises";
import { parseForkRequest, parseForkResult, requestLabel, resultLabel, requestLifetime } from "../../../herdr-app/mods/board-navigation/fork/protocol.js";

/** Forks the active conversation into a new Herdr pane without switching this session. */
export default function herdrFork(pi: ExtensionAPI) {
  let pending: { controller: AbortController; finished: Promise<void> } | undefined;

  pi.on("session_shutdown", async () => {
    const active = pending;
    active?.controller.abort();
    await active?.finished;
  });

  pi.registerCommand("herdr-fork", {
    description: "Fork this conversation into a new Herdr pane on the same machine",
    handler: async (args, ctx) => {
      if (args.trim()) return ctx.ui.notify("Usage: /herdr-fork", "warning");
      if (ctx.mode !== "tui") return ctx.ui.notify("Use /herdr-fork in an interactive Herdr terminal.", "warning");
      const terminal = process.env.HC_TERMINAL_ID;
      if (!terminal) return ctx.ui.notify("This session is not running inside herdr-core.", "warning");
      if (pending) return ctx.ui.notify("A fork request is already pending.", "warning");
      if (!ctx.isIdle() || ctx.hasPendingMessages()) return ctx.ui.notify("Wait for Pi to finish and clear queued prompts before forking.", "warning");
      const sourceFile = ctx.sessionManager.getSessionFile();
      const leaf = ctx.sessionManager.getLeafId();
      if (!sourceFile || !leaf) return ctx.ui.notify("Send a prompt first so there is a saved conversation to fork.", "warning");

      const controller = new AbortController();
      let finish = () => {};
      const job = { controller, finished: new Promise<void>(resolve => { finish = resolve; }) };
      pending = job;
      let request: ReturnType<typeof parseForkRequest> = null;
      const hc = async (args: string[], signal?: AbortSignal) => {
        const result = await pi.exec("hc", args, { signal, timeout: 5000, maxBuffer: 262144 });
        if (result.code !== 0 || result.truncated) throw new Error(result.stderr.trim() || "herdr-core did not respond");
        return result.stdout;
      };
      try {
        const current = JSON.parse(await hc(["get", terminal], controller.signal));
        if (current.state !== "live" || !current.labels?.["herdr.space"] || !current.labels?.["herdr.tab"]) {
          throw new Error("Use a Herdr-managed pane connected to the Herdr app.");
        }
        await access(sourceFile);
        // Use a separate manager so creating the fork never replaces this session's file or leaf.
        const fork = SessionManager.open(sourceFile, ctx.sessionManager.getSessionDir(), ctx.cwd);
        const forkFile = fork.createBranchedSession(leaf);
        if (!forkFile) throw new Error("This conversation is not saved to disk.");
        fork.appendSessionInfo(`${ctx.sessionManager.getSessionName() || "Pi"} (fork)`);
        await access(forkFile);
        controller.signal.throwIfAborted();
        request = parseForkRequest(JSON.stringify({
          version: 1, id: randomUUID(), createdAt: Date.now(), sourcePid: process.pid,
          sourceSessionId: ctx.sessionManager.getSessionId(), sourceFile,
          forkSessionId: fork.getSessionId(), forkFile, cwd: ctx.cwd,
          nodeExecutable: process.execPath, loginShell: process.env.SHELL || "/bin/sh",
        }));
        if (!request) throw new Error("Forking requires macOS or Linux, Node.js, a POSIX login shell, and absolute session paths.");
        await hc(["label", terminal, `${requestLabel}=${JSON.stringify(request)}`, `${resultLabel}=`], controller.signal);
        ctx.ui.notify("Opening the fork in Herdr…", "info");
        while (Date.now() - request.createdAt < requestLifetime) {
          controller.signal.throwIfAborted();
          const terminalInfo = JSON.parse(await hc(["get", terminal], controller.signal));
          const result = parseForkResult(terminalInfo.labels?.[resultLabel], request.id);
          if (result?.status === "opened") {
            ctx.ui.notify("Fork opened in a new Herdr pane. Your original conversation is unchanged.", "info");
            return;
          }
          if (result?.status === "error") throw new Error(String(result.message || "Herdr could not open the fork"));
          await delay(500, undefined, { signal: controller.signal });
        }
        throw new Error(`Herdr did not confirm the fork. Check its panes before retrying; it may still open. The saved fork is ${request.forkFile}. Make sure a custom Herdr layout is open.`);
      } catch (error) {
        if (!controller.signal.aborted) ctx.ui.notify(`Could not fork into Herdr. ${error instanceof Error ? error.message : String(error)}`, "error");
      } finally {
        if (request) {
          try {
            const current = JSON.parse(await hc(["get", terminal]));
            if (JSON.parse(current.labels?.[requestLabel] || "null")?.id === request.id) {
              await hc(["label", terminal, `${requestLabel}=`, `${resultLabel}=`]);
            }
          } catch { /* A disconnected core cannot confirm cleanup; the request expires. */ }
        }
        if (pending === job) pending = undefined;
        finish();
      }
    },
  });
}
