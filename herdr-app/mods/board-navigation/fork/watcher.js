import { appHome, checking, exec, notify, panes, run, shared, spaces, terminals } from "herdr";
import { openFork } from "./bridge.js";
import { parseForkRequest, requestLabel } from "./protocol.js";

export function watchForkRequests(seen, cx) {
  if (checking()) return;
  for (const terminal of terminals()) {
    const raw = terminal.labels?.[requestLabel];
    const request = parseForkRequest(raw);
    if (!request) continue;
    const key = `${terminal.address}:${request.id}`;
    if (seen.has(key)) continue;
    seen.add(key);
    cx.spawn(async () => {
      try {
        const opened = await openFork(terminal.address, raw, { appHome, exec, panes, spaces, terminals });
        if (!opened) return;
        if (shared("layout") === "taskwarrior-board") run("layout.switch", { name: "taskwarrior-terminals" });
        run("pane.focus", { pane: opened.pane });
      } catch (error) {
        notify({ title: "Could not open the Pi fork", body: String(error.message || error), level: "error" });
      }
    });
  }
}
