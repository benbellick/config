export const storageKey = "repo-spaces.v1";
export const folderKey = (machine, folder) => JSON.stringify([machine ?? null, folder]);

export function readFolders(value) {
  if (value?.version !== 1 || !Array.isArray(value.folders)) return [];
  const folders = new Map();
  for (const entry of value.folders) {
    if (entry && (entry.machine === null || typeof entry.machine === "string") && typeof entry.folder === "string" && entry.folder.startsWith("/")) {
      folders.set(folderKey(entry.machine, entry.folder), { machine: entry.machine, folder: entry.folder });
    }
  }
  return [...folders.values()];
}

/** Group by Pi session roots supplied by sessionSpaces, independently of live pane directories. */
export function machineGroups(allMachines, allSpaces, folders = []) {
  const machines = new Map(allMachines.map(machine => [machine.name, { ...machine, folders: [] }]));
  const groups = new Map();
  for (const entry of [...folders, ...allSpaces]) {
    const machine = entry.machine ?? null;
    if (!machines.has(machine)) machines.set(machine, { name: machine, layout: "unavailable", folders: [] });
    const folder = entry.folder || "";
    const key = folderKey(machine, folder);
    if (!groups.has(key)) {
      const group = { key, machine, folder, spaces: [] };
      groups.set(key, group);
      machines.get(machine).folders.push(group);
    }
    if (entry.id) groups.get(key).spaces.push(entry);
  }
  for (const machine of machines.values()) machine.folders.sort((a, b) => a.folder.localeCompare(b.folder));
  return [...machines.values()];
}

function trackedSession(terminal) {
  if (terminal?.state !== "live") return null;
  try {
    const identity = JSON.parse(terminal.labels?.["taskwarrior.pi.session"] || "null");
    return typeof identity?.session?.id === "string" && identity.session.id.trim() && identity.pid === terminal.foreground?.pid ? identity.session : null;
  } catch { return null; }
}

/** Project legacy spaces with different Pi roots into separate sidebar rows, keeping native tabs intact. */
export function sessionSpaces(allSpaces, allPanes, allTerminals) {
  const terminals = new Map(allTerminals.map(terminal => [terminal.address, terminal]));
  const roots = new Map();
  for (const pane of allPanes) {
    const session = trackedSession(terminals.get(pane.terminal));
    if (pane.program?.agent && typeof session?.cwd === "string" && session.cwd.startsWith("/") && !roots.has(pane.tab)) roots.set(pane.tab, session.cwd);
  }
  return allSpaces.flatMap(space => {
    const knownRoots = [...new Set(space.tabs.map(tab => roots.get(tab.id)).filter(Boolean))];
    const groups = new Map();
    for (const tab of space.tabs) {
      const root = roots.get(tab.id) || (knownRoots.length === 1 ? knownRoots[0] : "");
      if (!groups.has(root)) groups.set(root, []);
      groups.get(root).push(tab);
    }
    if (!space.tabs.length) groups.set("", []);
    return [...groups].map(([folder, tabs]) => ({ ...space, folder, tabs,
      rowId: groups.size > 1 ? JSON.stringify([space.id, folder]) : space.id,
      active: space.active && tabs.some(tab => tab.active),
    }));
  });
}

/** Keep the two general-purpose conversations reachable outside repository groups. */
export function generalSessions(allSpaces, allPanes, allTerminals) {
  const tabs = new Map(allSpaces.flatMap(space => space.tabs.map(tab => [tab.id, { space, tab }])));
  const terminals = new Map(allTerminals.map(terminal => [terminal.address, terminal]));
  return allPanes.flatMap(pane => {
    const context = tabs.get(pane.tab), terminal = terminals.get(pane.terminal);
    if (!context || !pane.program?.agent || terminal?.state !== "live") return [];
    const session = trackedSession(terminal);
    const names = [pane.name, session?.name, context.tab.named ? context.tab.name : null, context.space.name];
    const name = names.find(name => typeof name === "string" && /^general (?:config|datadog questions?)(?: \(fork\))?$/i.test(name.trim()));
    if (!name) return [];
    const kind = /general config/i.test(name) ? "config" : "datadog";
    return [{ key: JSON.stringify([context.space.machine, pane.terminal, terminal.pid, terminal.foreground?.pid, session?.id]),
      kind, name: kind === "config" ? "General Config" : "General Datadog Questions", title: name,
      machine: context.space.machine, space: context.space.id, tab: pane.tab, pane: pane.pane,
      status: pane.status, focused: pane.focused }];
  }).sort((a, b) => a.kind.localeCompare(b.kind) || a.key.localeCompare(b.key));
}

export const attentionStorageKey = "work-groups.preview.v1";

/** Use the existing work-groups identities so unread marks survive switching layouts. */
export function attentionTabs(allSpaces, allPanes, allTerminals, allAgents) {
  const contexts = new Map(allSpaces.flatMap(space => space.tabs.map(tab => [tab.id, { space, tab }])));
  const terminals = new Map(allTerminals.map(terminal => [terminal.address, terminal]));
  const agents = new Map(allAgents.map(agent => [agent.pane, agent]));
  const tabs = new Map();
  for (const pane of allPanes) {
    const context = contexts.get(pane.tab);
    if (!context) continue;
    const { space } = context, machine = space.machine ?? null;
    const terminal = terminals.get(pane.terminal), tracked = trackedSession(terminal), agent = agents.get(pane.pane);
    const session = typeof tracked?.name === "string" && tracked.name.trim() ? tracked : null;
    const key = JSON.stringify(session ? [machine, "pi", session.id] : pane.terminal
      ? [machine, "terminal", pane.terminal, terminal?.pid ?? null] : [machine, "pane", pane.pane]);
    const tabKey = JSON.stringify([machine, "tab", pane.tab]);
    if (!tabs.has(tabKey)) tabs.set(tabKey, { key: tabKey, tab: pane.tab, members: [] });
    tabs.get(tabKey).members.push({ key, pane: pane.pane, process: JSON.stringify([terminal?.pid, terminal?.foreground?.pid]),
      status: agent?.status ?? pane.status ?? "idle", seq: agent?.seq ?? 0, focused: Boolean(pane.focused) });
  }
  return [...tabs.values()].map(tab => ({ ...tab, focused: tab.members.some(member => member.focused),
    seq: Math.max(...tab.members.map(member => member.seq)) }));
}

export function readAttention(value) {
  const state = value?.version === 1 ? value : { version: 1 };
  return { ...state, attention: state.attention && typeof state.attention === "object" && !Array.isArray(state.attention) ? state.attention : {} };
}

export function isUnread(entry, state) {
  if (!entry) return false;
  const attention = state.attention[entry.key];
  if (entry.members) return attention?.unread === true || entry.members.some(member => isUnread(member, state));
  return attention?.unread === true || (entry.status === "done" && attention?.seenSeq !== entry.seq);
}

export function changeUnread(state, entries, unread) {
  const attention = { ...state.attention };
  for (const entry of entries) {
    if (unread) attention[entry.key] = { ...attention[entry.key], unread: true };
    else for (const member of [entry, ...(entry.members || [])]) attention[member.key] = { unread: false, seenSeq: member.seq };
  }
  return { ...state, attention };
}

export const attentionIdentity = entry => JSON.stringify(entry.members.map(member => [member.key, member.pane, member.process]).sort());

export function checkedName(value) {
  const name = value.trim();
  if (!name || name.length > 100 || /[\x00-\x1f\x7f]/.test(name)) throw new Error("Enter a space name between 1 and 100 characters.");
  return name;
}

export function launchArguments(machine, folder, name, allMachines) {
  if (!allMachines.some(candidate => candidate.name === machine && candidate.layout === "ready")) throw new Error("This machine is unavailable. Reconnect it first.");
  if (typeof folder !== "string" || !folder.startsWith("/") || /[\x00-\x1f\x7f]/.test(folder)) throw new Error("Choose an absolute launch folder first.");
  return { machine: machine ?? "", folder, name: checkedName(name), argv: ["pi"] };
}

/** Expand only a leading ~/ and let the target machine verify its own directory. */
export async function resolveFolder(exec, machine, value) {
  const folder = value.trim();
  if ((!folder.startsWith("/") && folder !== "~" && !folder.startsWith("~/")) || /[\x00-\x1f\x7f]/.test(folder)) {
    throw new Error("Enter an absolute path or a path starting with ~/.");
  }
  const result = await exec("sh", ["-c", 'folder=$1; case "$folder" in "~") folder=$HOME ;; "~/"*) folder=$HOME/${folder#\"~/\"} ;; esac; cd -- "$folder" && pwd -P', "repo-spaces", folder], { on: machine });
  if (result.code !== 0) throw new Error("Cannot open that folder on this machine. Check the path and permissions.");
  const resolved = result.stdout.replace(/\n$/, "");
  if (!resolved.startsWith("/") || /[\x00-\x1f\x7f]/.test(resolved)) throw new Error("The machine returned an invalid folder path.");
  return resolved;
}
