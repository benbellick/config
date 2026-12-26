export function pullRequestLink(input, title = "") {
  const match = /^https:\/\/github\.com\/([\w.-]+)\/([\w.-]+)\/pull\/([1-9]\d*)(?:\/(?:files|commits|checks))?\/?(?:[?#][^\s]*)?$/i.exec(String(input).trim());
  if (!match || [match[1], match[2]].some(part => part === "." || part === "..")) {
    throw new Error("Enter a GitHub PR URL such as https://github.com/owner/repo/pull/123.");
  }
  if (typeof title !== "string") throw new Error("A PR label must be text.");
  return { url: `https://github.com/${match[1]}/${match[2]}/pull/${match[3]}`, title: title.trim() || `${match[1]}/${match[2]}#${match[3]}` };
}

/** Projects the current branch's saved bookmarks into a deduplicated PR list. */
export function savedPullRequests(branch) {
  const entry = branch.slice().reverse().find(entry => entry.type === "custom" && entry.customType === "ben.saved-links");
  if (!entry) return [];
  if (!Array.isArray(entry.data?.links)) throw new Error("The saved-link entry has an invalid format.");
  const prs = new Map();
  for (const link of entry.data.links) {
    try {
      const pr = pullRequestLink(link.url, link.name?.replace(/^PR:\s*/i, ""));
      prs.set(pr.url.toLowerCase(), pr);
    } catch { continue; }
  }
  return [...prs.values()];
}

export function selectedSession(focus, agents, terminals) {
  const address = focus?.shown ?? focus?.terminal ?? focus?.agent ?? agents.find(agent => agent.focused)?.address;
  const terminal = terminals.find(terminal => terminal.address === address);
  if (!terminal || terminal.state !== "live") return null;
  const report = terminal.report ?? terminal.status;
  if (report?.app !== "pi" && terminal.program?.key !== "pi") return null;
  try {
    const label = JSON.parse(terminal.labels?.["taskwarrior.pi.session"] ?? "null");
    if (!Number.isInteger(label?.pid) || label.pid <= 0 || (terminal.foreground && terminal.foreground.pid !== label.pid)) return null;
    const session = label.session;
    if (session?.agent !== "pi" || session.machine !== null || typeof session.id !== "string" || !session.id.trim()) return null;
    const prs = (label.prs ?? []).map(pr => pullRequestLink(pr.url, pr.title));
    return { ...session, name: session.name || `Pi · ${session.id.slice(0, 8)}`, prs };
  } catch { return null; }
}
