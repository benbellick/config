/** Identify the working files of a tab without separating its native split panes. */
export function tabWorktree(members, tabKey) {
  const locations = new Map();
  for (const member of members) {
    const worktree = member.repo?.worktree;
    if (typeof worktree?.root !== "string" || !worktree.root.startsWith("/")) continue;
    const id = JSON.stringify([member.machine ?? null, member.repo.id, worktree.root]);
    locations.set(id, { ...worktree, id, machine: member.machine ?? null });
  }
  if (locations.size > 1) return { id: `mixed:${tabKey}`, name: "Mixed worktrees", mixed: true,
    machine: members[0].machine ?? null, roots: [...locations.values()].map(location => location.root) };
  if (locations.size === 1) {
    const worktree = [...locations.values()][0];
    return { ...worktree, name: worktree.isMain ? "Main checkout" : worktree.branch || `${worktree.root.split("/").pop()} (detached)` };
  }
  const primary = members.find(member => member.isAgent) || members[0];
  return { id: JSON.stringify([primary.machine ?? null, "space", primary.space]), machine: primary.machine ?? null,
    name: primary.repo ? "Worktree unavailable" : primary.spaceName, pending: primary.repoStatus === "pending" };
}

/** Subdivide a repository or custom group by machine-qualified worktree roots. */
export function worktreeGroups(group, state = {}) {
  if (!group) return [];
  const sections = new Map();
  for (const entry of group.entries) {
    const worktree = entry.worktree || tabWorktree(entry.members || [entry], entry.key);
    if (!sections.has(worktree.id)) sections.set(worktree.id, { ...worktree, name: state.names?.[`worktree:${worktree.id}`] || worktree.name, groupId: group.id, entries: [] });
    sections.get(worktree.id).entries.push(entry);
  }
  const values = [...sections.values()];
  const labels = values.map(section => JSON.stringify([section.machine, section.name]));
  for (const section of values) {
    if (!section.root || labels.filter(label => label === JSON.stringify([section.machine, section.name])).length < 2) continue;
    const suffix = section.root.split("/").slice(-2).join("/");
    const repeated = values.some(other => other.id !== section.id && other.machine === section.machine && other.root?.endsWith(`/${suffix}`));
    section.name = `${section.name} · ${repeated ? section.root : suffix}`;
  }
  return values.sort((a, b) => Number(Boolean(b.isMain)) - Number(Boolean(a.isMain))
    || a.name.localeCompare(b.name) || (a.machine || "").localeCompare(b.machine || "") || a.id.localeCompare(b.id));
}

/** Save a display label without changing checkout identity or its tabs. */
export function renameWorktree(state, group, id, name) {
  if (!worktreeGroups(group).some(section => section.id === id)) throw new Error("This worktree is no longer available.");
  name = name.trim();
  if (!name || name.length > 80) throw new Error("Enter a worktree label between 1 and 80 characters.");
  return { ...state, names: { ...state.names, [`worktree:${id}`]: name } };
}

export function rememberWorktreeTab(state, tab) {
  return { ...state, selectedTabs: { ...state.selectedTabs, [tab.worktree.id]: tab.key } };
}
