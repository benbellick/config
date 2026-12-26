import { generalSectionName, standaloneSessions, workGroups } from "./model.js";
import { worktreeGroups } from "./worktrees.js";

/** Search tabs by their group and names, targeting a specific pane when only that pane matches. */
export function jumpTargets(entries, state, query = "") {
  const words = query.toLowerCase().trim().split(/\s+/).filter(Boolean);
  const matches = values => words.every(word => values.join(" ").toLowerCase().includes(word));
  const standalone = standaloneSessions(entries, state);
  const groups = [...(standalone.length ? [{ name: generalSectionName(state), entries: standalone }] : []), ...workGroups(entries, state)];
  return groups.flatMap(group => worktreeGroups(group, state).flatMap(section => section.entries.flatMap(tab => {
    const context = [group.name, section.name, section.root || "", section.branch || "", tab.name, tab.spaceName, tab.repo?.id || "", tab.machine || "This Mac"];
    const tabMatches = matches(context);
    const panes = tab.members.filter(member => matches([...context, member.name, member.programName || "", member.terminal || "", member.repo?.worktree?.root || "", member.repo?.worktree?.branch || ""]));
    if (!tabMatches && !panes.length) return [];
    const pane = !tabMatches && panes.length === 1 ? panes[0] : null;
    return [{ tab, pane, name: pane?.name || tab.name,
      detail: [group.name, section.name, tab.name, pane ? "Pane" : `${tab.members.length} pane${tab.members.length === 1 ? "" : "s"}`, tab.machine || "This Mac"].join(" › ") }];
  })));
}
