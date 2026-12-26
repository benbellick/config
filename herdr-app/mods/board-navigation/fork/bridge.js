import { parseForkRequest, requestLabel, resultLabel } from "./protocol.js";

/** Validates both session headers and atomically claims a request on its own machine. */
export const claimScript = String.raw`
const fs = require("node:fs");
const request = JSON.parse(process.argv[1]);
function header(file) {
  const fd = fs.openSync(file, "r");
  try {
    const buffer = Buffer.alloc(32768);
    const size = fs.readSync(fd, buffer, 0, buffer.length, 0);
    const text = buffer.subarray(0, size).toString("utf8");
    const end = text.indexOf("\n");
    if (end < 0) throw new Error("Session header is missing or too large");
    return JSON.parse(text.slice(0, end));
  } finally { fs.closeSync(fd); }
}
const source = header(request.sourceFile), fork = header(request.forkFile);
if (source.type !== "session" || source.id !== request.sourceSessionId ||
    fork.type !== "session" || fork.id !== request.forkSessionId ||
    fork.parentSession !== request.sourceFile || fork.cwd !== request.cwd) {
  throw new Error("The fork no longer matches its source conversation");
}
if (!fs.statSync(request.cwd).isDirectory()) throw new Error("The working directory is unavailable");
try {
  const fd = fs.openSync(request.forkFile + ".herdr-fork-claim", "wx", 0o600);
  try { fs.writeFileSync(fd, JSON.stringify({ id: request.id, at: Date.now() })); }
  finally { fs.closeSync(fd); }
  console.log(JSON.stringify({ claimed: true }));
} catch (error) {
  if (error.code !== "EEXIST") throw error;
  console.log(JSON.stringify({ claimed: false }));
}
`;

export async function openFork(address, raw, api) {
  const request = parseForkRequest(raw);
  if (!request) return null;
  let target;
  let opened;
  let dispatched = false;
  function currentTarget() {
    const terminal = api.terminals().find(terminal => terminal.address === address);
    const candidates = api.panes().filter(pane => pane.terminal === address);
    if (candidates.length > 1) throw new Error("The source terminal is shown in multiple panes. Fork from a terminal with one pane.");
    const pane = candidates[0];
    const space = api.spaces().find(space => space.tabs.some(tab => tab.id === pane?.tab));
    if (!terminal || terminal.state !== "live" || !pane || !space || terminal.labels?.[requestLabel] !== raw) {
      throw new Error("The source pane or fork request changed. Run /herdr-fork again.");
    }
    const machine = space.machine ?? null;
    if (machine && !address.startsWith(`${machine}/`)) throw new Error("The source machine does not match the terminal");
    return { pane: pane.pane, machine };
  }
  async function execute(command, args, on, timeout = 5000) {
    const result = await api.exec(command, args, { on, timeout });
    if (result.code !== 0) throw new Error((result.stderr || result.stdout || `${command} failed`).trim().slice(-1500));
    return JSON.parse(result.stdout);
  }
  async function verifySource() {
    const current = currentTarget();
    if (target && (target.pane !== current.pane || target.machine !== current.machine)) throw new Error("The source pane moved during the fork request");
    const terminal = await execute("hc", ["get", address], null);
    if (!parseForkRequest(raw) || terminal.state !== "live" || terminal.foreground?.pid !== request.sourcePid || terminal.labels?.[requestLabel] !== raw) {
      throw new Error("The source Pi process or fork request changed. Run /herdr-fork again.");
    }
    return current;
  }
  async function report(result) {
    const current = await execute("hc", ["get", address], null);
    if (current.labels?.[requestLabel] !== raw) return;
    await execute("hc", ["label", address, `${resultLabel}=${JSON.stringify({ version: 1, id: request.id, ...result })}`], null);
  }
  try {
    target = currentTarget();
    await verifySource();
    const claim = await execute(request.nodeExecutable, ["-e", claimScript, JSON.stringify(request)], target.machine);
    if (!claim.claimed) return null;
    await verifySource();
    currentTarget();
    dispatched = true;
    const split = await execute("env", [
      `HERDR_APP_HOME=${api.appHome()}`, "herdr-app", "do", "pane.split", JSON.stringify({
        pane: target.pane, direction: "right",
        argv: [request.loginShell, "-lic", 'cd "$1" && exec pi --session "$2"', "herdr-fork", request.cwd, request.forkFile],
      }),
    ], null, 15000);
    if (split.error) throw new Error(split.error);
    if (!split.pane || !split.terminal || split.pane === target.pane || split.terminal === address ||
        (target.machine && (!split.pane.startsWith(`${target.machine}/`) || !split.terminal.startsWith(`${target.machine}/`)))) {
      throw new Error("Herdr did not confirm the new pane. Check its panes before trying again.");
    }
    opened = split;
    await report({ status: "opened", pane: split.pane, terminal: split.terminal });
    return split;
  } catch (error) {
    const outcome = opened ? "The fork pane opened, but confirmation failed. " : dispatched ? "Herdr may have opened the fork. Check its panes before retrying. " : "";
    const message = outcome + (error instanceof Error ? error.message : String(error));
    if (target && !opened) {
      try { await report({ status: "error", message }); } catch { /* The source may have disconnected. */ }
    }
    throw new Error(message);
  }
}
