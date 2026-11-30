export const sessionLabel = "taskwarrior.pi.session";

export function validateSession(session) {
  if (!session || session.agent !== "pi" || typeof session.id !== "string" || !session.id.trim()
    || typeof session.file !== "string" || !session.file.startsWith("/") || !session.file.endsWith(".jsonl")
    || typeof session.cwd !== "string" || !session.cwd.startsWith("/")
    || session.machine !== null || typeof session.name !== "string" || !session.name.trim()) {
    throw new Error("A local, saved Pi session with an ID, file, working directory, and name is required.");
  }
  return session;
}

export function parseSessionLinks(value) {
  if (!value) return [];
  let document;
  try { document = JSON.parse(value); } catch { throw new Error("The existing session field is not a board session list. It has been left unchanged."); }
  if (document?.version !== 1 || !Array.isArray(document.sessions)) {
    throw new Error("Unsupported session field format. It has been left unchanged.");
  }
  return document.sessions.map(validateSession);
}

export function serializeSessionLinks(sessions) {
  if (!sessions.length) return "";
  return JSON.stringify({ version: 1, sessions: sessions.map(validateSession) });
}

export function sameSession(left, right) {
  return left.agent === right.agent && left.id === right.id && left.machine === right.machine;
}

export function linkedSessionState(task) {
  try { return { sessions: parseSessionLinks(task.session), error: "" }; }
  catch (error) { return { sessions: [], error: error.message }; }
}

export function terminalSession(terminal) {
  if (terminal.state !== "live" || typeof terminal.address !== "string" || terminal.address.includes("/")) return null;
  const report = terminal.report ?? terminal.status;
  if (report?.app !== "pi" && terminal.program?.key !== "pi") return null;
  try {
    const label = JSON.parse(terminal.labels?.[sessionLabel] ?? "null");
    if (!Number.isInteger(label?.pid) || label.pid <= 0) return null;
    if (terminal.foreground && terminal.foreground.pid !== label.pid) return null;
    return { ...validateSession(label.session), terminal: terminal.address, pid: label.pid };
  } catch { return null; }
}

export function findSessionTerminal(session, terminals) {
  return terminals.find(terminal => {
    const candidate = terminalSession(terminal);
    return candidate && sameSession(candidate, session);
  }) ?? null;
}

export function createSessionOpener({ exec, run, getTerminals, getSpaces, readSession }) {
  let opening = false;
  const resumes = new Map();
  return async session => {
    validateSession(session);
    if (opening) return;
    opening = true;
    try {
      const candidate = findSessionTerminal(session, getTerminals());
      if (candidate) {
        const result = await exec("hc", ["get", candidate.address, "--json"], { timeout: 5000 });
        if (result.code !== 0) throw new Error(result.stderr.trim() || "Could not verify the running session. Refresh and try again.");
        const fresh = JSON.parse(result.stdout);
        const live = terminalSession(fresh);
        if (live && !fresh.foreground) throw new Error("Could not verify the Pi process. Refresh and try again.");
        if (live && sameSession(live, session)) {
          run("layout.switch", { name: "taskwarrior-terminals" });
          run("agent.focus", { terminal: candidate.address });
          return;
        }
      }
      if (Date.now() - (resumes.get(session.id) ?? 0) < 15000) throw new Error("Resume was already requested. Wait for Pi to open before trying again.");
      const saved = await readSession(session.file);
      if (!sameSession(saved, session)) throw new Error("The saved file belongs to a different session. Relink the correct file.");
      const localSpaces = getSpaces().filter(space => space.machine === null);
      const space = localSpaces.find(space => space.folder === saved.cwd) ?? localSpaces.find(space => space.active) ?? localSpaces[0];
      const args = { name: session.name, folder: saved.cwd, argv: ["pi", "--session", session.file] };
      if (space) run("tab.new", { ...args, space: space.id });
      else run("space.new", { ...args, name: session.name, tab: session.name, machine: "" });
      resumes.set(session.id, Date.now());
      run("layout.switch", { name: "taskwarrior-terminals" });
    } finally {
      opening = false;
    }
  };
}
