export function latestAttentionAgent(agents) {
  let latest = null;
  for (const agent of agents) {
    if (agent.status !== "blocked" && agent.status !== "done") continue;
    if (!latest || agent.seq > latest.seq) latest = agent;
  }
  return latest;
}
