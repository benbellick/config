import { repositoryLocation } from "./repos.js";
import { tabWorktree } from "./worktrees.js";

export const storageKey = "work-groups.preview.v1";
export const generalSectionId = "section:general";
export const generalSectionName = state => state.names?.[generalSectionId] || "General";

const record = value => value && typeof value === "object" && !Array.isArray(value);
export const groupNameKey = name => name.trim().toLowerCase().replace(/\s+/g, " ");

export function readState(value) {
  if (!record(value) || value.version !== 1) return { version: 1, groups: [], assignments: {}, attention: {}, names: {}, groupOrder: [], sessionOrder: {}, selectedTabs: {} };
  return {
    version: 1,
    groups: Array.isArray(value.groups) ? value.groups.filter(group => typeof group?.id === "string" && typeof group.name === "string" && group.name.trim()) : [],
    assignments: record(value.assignments) ? value.assignments : {},
    attention: record(value.attention) ? value.attention : {},
    selectedTabs: record(value.selectedTabs) ? Object.fromEntries(Object.entries(value.selectedTabs).filter(([, key]) => typeof key === "string")) : {},
    names: record(value.names) ? Object.fromEntries(Object.entries(value.names).filter(([, name]) => typeof name === "string" && name.trim() && name.length <= 80)) : {},
    groupOrder: Array.isArray(value.groupOrder) ? value.groupOrder.filter(id => typeof id === "string") : [],
    sessionOrder: record(value.sessionOrder) ? Object.fromEntries(Object.entries(value.sessionOrder).filter(([, order]) => Array.isArray(order)).map(([id, order]) => [id, order.filter(key => typeof key === "string")])) : {},
  };
}

function piSession(terminal) {
  try {
    const identity = JSON.parse(terminal?.labels?.["taskwarrior.pi.session"] || "null");
    if (terminal.state !== "live" || typeof identity?.session?.id !== "string" || !identity.session.id.trim()
      || typeof identity.session.name !== "string" || !identity.session.name.trim() || identity.pid !== terminal.foreground?.pid) return null;
    return identity.session;
  } catch { return null; }
}

function sessionTitle(pane, tab, session) {
  if (pane.name) return pane.name;
  if (session?.name) return session.name;
  if (tab.named) return pane.program?.agent ? tab.name : `${pane.program?.name || pane.mod || "Terminal"} · ${tab.name}`;
  const title = (pane.title || "").replace(/^[✦⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏\s·-]+/u, "").trim();
  if (title && !/^[~/]|^[A-Za-z]:\\/.test(title) && title !== pane.terminal && title !== pane.program?.name) return title;
  return pane.program?.name || pane.mod || tab.name || "Terminal";
}

/** Project native panes into machine-independent work groups without changing their placement. */
export function sessionEntries(allSpaces, allPanes, allAgents, allTerminals, repositories = {}, { preservePanes = false } = {}) {
  const tabs = new Map(allSpaces.flatMap(space => space.tabs.map(tab => [tab.id, { tab, space }])));
  const agents = new Map(allAgents.map(agent => [agent.pane, agent]));
  const terminals = new Map(allTerminals.map(terminal => [terminal.address, terminal]));
  const entries = new Map();
  for (const pane of allPanes) {
    const context = tabs.get(pane.tab);
    if (!context) continue;
    const { tab, space } = context;
    const agent = agents.get(pane.pane);
    const terminal = terminals.get(pane.terminal);
    const session = piSession(terminal);
    const key = JSON.stringify(session ? [space.machine, "pi", session.id] : pane.terminal
      ? [space.machine, "terminal", pane.terminal, terminal?.pid ?? null] : [space.machine, "pane", pane.pane]);
    const cwd = pane.cwd || session?.cwd || terminal?.cwd || null;
    const machine = space.machine ?? null;
    const cached = repositories[repositoryLocation({ machine, cwd })];
    const repo = typeof cached?.repo?.id === "string" && typeof cached.repo.name === "string" && cached.repo.id && cached.repo.name
      ? cached.repo : cached?.repo === null ? null : undefined;
    const name = sessionTitle(pane, tab, session);
    const isAgent = Boolean(agent || pane.program?.agent);
    const entry = {
      key, pane: pane.pane, terminal: pane.terminal, machine, cwd, repo,
      repoStatus: repo ? "known" : cached?.error ? "unavailable" : repo === null || !cwd ? "none" : "pending",
      space: space.id, spaceName: space.name, tab: tab.id, tabName: tab.name, tabNamed: Boolean(tab.named),
      defaultGroup: repo ? `repo:${repo.id}` : `space-name:${groupNameKey(space.name)}`,
      defaultGroupName: repo?.name || space.name,
      defaultStandalone: isAgent && /^(general config|general datadog questions?)$/.test(groupNameKey(name)),
      name, isAgent, programName: pane.program?.name || "",
      status: agent?.status ?? pane.status ?? "idle", seq: agent?.seq ?? 0,
      pinned: agent?.pinned ?? false, focused: Boolean(pane.focused),
    };
    const identity = preservePanes ? JSON.stringify([machine, pane.pane]) : key;
    if (!entries.has(identity) || entry.focused) entries.set(identity, entry);
  }
  return [...entries.values()];
}

/** Keep each native tab and its split panes together in the work-group projection. */
export function tabEntries(entries) {
  const tabs = new Map();
  for (const entry of entries) {
    const key = JSON.stringify([entry.machine, "tab", entry.tab]);
    if (!tabs.has(key)) tabs.set(key, []);
    tabs.get(key).push(entry);
  }
  return [...tabs].map(([key, members]) => {
    const primary = members.find(entry => entry.isAgent) || members[0];
    const repository = (primary.repo && primary) || members.find(entry => entry.repo) || primary;
    const status = ["blocked", "working", "done", "idle"].find(status => members.some(entry => entry.status === status)) || primary.status;
    return { ...primary, key, members, worktree: tabWorktree(members, key), primaryKey: primary.key, name: primary.tabNamed ? primary.tabName : primary.name,
      repo: repository.repo, defaultGroup: repository.defaultGroup, defaultGroupName: repository.defaultGroupName,
      defaultStandalone: members.some(entry => entry.defaultStandalone),
      focused: members.some(entry => entry.focused), pinned: members.some(entry => entry.pinned), status,
      seq: Math.max(...members.map(entry => entry.seq)) };
  });
}

function entryKeys(entry) {
  return [...new Set([entry.key, entry.primaryKey, ...(entry.members || []).map(member => member.key)].filter(key => typeof key === "string"))];
}

function assignment(state, entry) {
  const key = entryKeys(entry).find(key => Object.hasOwn(state.assignments, key));
  return key === undefined ? undefined : state.assignments[key];
}

export function isUnread(entry, state) {
  const attention = state.attention[entry.key];
  if (entry.members) return attention?.unread === true || entry.members.some(member => isUnread(member, state));
  return attention?.unread === true || (entry.status === "done" && attention?.seenSeq !== entry.seq);
}

export function markRead(state, entry) {
  const attention = { ...state.attention };
  for (const member of [entry, ...(entry.members || [])]) attention[member.key] = { unread: false, seenSeq: member.seq };
  return { ...state, attention };
}

export function markUnread(state, entry) {
  return { ...state, attention: { ...state.attention, [entry.key]: { ...state.attention[entry.key], unread: true } } };
}

export function assignGroup(state, entry, groupId) {
  return { ...state, assignments: { ...state.assignments, [entry.key]: groupId } };
}

export function resetPlacement(state, entry) {
  const assignments = { ...state.assignments };
  for (const key of entryKeys(entry)) delete assignments[key];
  return { ...state, assignments };
}

export function isStandalone(entry, state) {
  const assigned = assignment(state, entry);
  return assigned === null || (assigned === undefined && entry.defaultStandalone === true);
}

export function standaloneSessions(entries, state) {
  return sortedSessions(entries.filter(entry => isStandalone(entry, state)), state, generalSectionId);
}

export function sessionPriority(entry, state) {
  return (entry.isAgent ? 10 : 0) + (entry.status === "blocked" ? 4 : isUnread(entry, state) ? 3 : entry.status === "working" ? 2 : 0);
}

function manualOrder(order = [], a, b) {
  const left = order.indexOf(a), right = order.indexOf(b);
  if (left < 0 && right < 0) return 0;
  if (left < 0) return 1;
  if (right < 0) return -1;
  return left - right;
}

function sortedSessions(entries, state, groupId) {
  const order = (state.sessionOrder?.[groupId] || []).map(key => entries.find(entry => entryKeys(entry).includes(key))?.key || key);
  return entries.sort((a, b) => Number(b.isAgent) - Number(a.isAgent)
    || manualOrder(order, a.key, b.key)
    || sessionPriority(b, state) - sessionPriority(a, state) || Number(b.pinned) - Number(a.pinned)
    || a.name.localeCompare(b.name) || a.key.localeCompare(b.key));
}

export function workGroups(entries, state) {
  const groups = new Map(entries.map(entry => [entry.defaultGroup, { id: entry.defaultGroup, name: entry.defaultGroupName, kind: entry.repo ? "repo" : "group", entries: [] }]));
  const previousDefaults = new Map(entries.map(entry => [`space-name:${groupNameKey(entry.spaceName)}`, entry.spaceName]));
  for (const assigned of Object.values(state.assignments)) {
    if (previousDefaults.has(assigned) && !groups.has(assigned)) groups.set(assigned, { id: assigned, name: previousDefaults.get(assigned), kind: "group", entries: [] });
  }
  for (const group of state.groups) groups.set(group.id, { ...group, kind: "group", entries: [] });
  for (const entry of entries) {
    if (isStandalone(entry, state)) continue;
    const assigned = assignment(state, entry);
    const id = typeof assigned === "string" && groups.has(assigned) ? assigned : entry.defaultGroup;
    if (!groups.has(id)) groups.set(id, { id, name: entry.spaceName, entries: [] });
    groups.get(id).entries.push(entry);
  }
  for (const group of groups.values()) {
    group.name = state.names?.[group.id] || group.name;
    sortedSessions(group.entries, state, group.id);
    group.unread = group.entries.filter(entry => isUnread(entry, state)).length;
    group.blocked = group.entries.filter(entry => entry.status === "blocked").length;
    group.working = group.entries.filter(entry => entry.status === "working").length;
    group.priority = group.blocked ? 3 : group.unread ? 2 : group.working ? 1 : 0;
  }
  const explicit = new Set(state.groups.map(group => group.id));
  return [...groups.values()].filter(group => group.entries.length || explicit.has(group.id))
    .sort((a, b) => manualOrder(state.groupOrder, a.id, b.id) || b.priority - a.priority || a.name.localeCompare(b.name) || a.id.localeCompare(b.id));
}

function insertRelative(order, source, target, after) {
  const next = order.filter(id => id !== source);
  const index = target == null ? next.length : next.indexOf(target);
  if (index < 0) throw new Error("The drop target changed. Try dragging again.");
  next.splice(index + (target != null && after ? 1 : 0), 0, source);
  return next;
}

export function reorderGroup(state, entries, source, target, after = false) {
  const ids = workGroups(entries, state).map(group => group.id);
  if (!ids.includes(source) || !ids.includes(target)) throw new Error("This group is no longer available.");
  if (source === target) return state;
  return { ...state, groupOrder: insertRelative(ids, source, target, after) };
}

export function moveSession(state, entries, source, groupId, target = null, after = false) {
  const entry = entries.find(entry => entry.key === source);
  if (!entry) throw new Error("This session is no longer available.");
  const group = workGroups(entries, state).find(group => group.id === groupId);
  if (groupId !== generalSectionId && !group) throw new Error("This group is no longer available.");
  const peers = groupId === generalSectionId ? standaloneSessions(entries, state) : group.entries;
  if (source === target) return state;
  const order = insertRelative(peers.map(entry => entry.key), source, target, after);
  const next = assignGroup(state, entry, groupId === generalSectionId ? null : groupId);
  return { ...next, sessionOrder: { ...state.sessionOrder, [groupId]: order } };
}

function checkedGroupName(state, entries, name, exceptId) {
  name = name.trim();
  if (!name || name.length > 80) throw new Error("Enter a group name between 1 and 80 characters.");
  const groups = [...workGroups(entries, state), { id: generalSectionId, name: generalSectionName(state) }];
  if (groups.some(group => group.id !== exceptId && groupNameKey(group.name) === groupNameKey(name))) throw new Error("That group name already exists. Choose another name.");
  return name;
}

export function createGroup(state, entries, name, id) {
  name = checkedGroupName(state, entries, name);
  return { ...state, groups: [...state.groups, { id, name }] };
}

export function renameGroup(state, entries, id, name) {
  if (id !== generalSectionId && !workGroups(entries, state).some(group => group.id === id)) throw new Error("This group is no longer available.");
  name = checkedGroupName(state, entries, name, id);
  return { ...state, names: { ...state.names, [id]: name } };
}
