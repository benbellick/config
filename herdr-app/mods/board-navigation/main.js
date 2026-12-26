import { View } from "gpui-kit";
import { h_flex } from "gpui-base";
import { agents, checking, nextCommand, notify, theme, run, shared, setShared, window, openOverlay } from "herdr";
import { latestAttentionAgent } from "./attention.js";
import { watchForkRequests } from "./fork/watcher.js";

const terminalLayoutKey = "repo-spaces.return-layout";

export default class BoardNavigation extends View {
  init(_props, cx) {
    this.forkRequests = new Set();
    if (checking()) return;
    const active = shared("layout");
    if (["repo-spaces", "work-groups-preview", "taskwarrior-terminals"].includes(active)) setShared(terminalLayoutKey, active);
    cx.spawn(async () => {
      for (;;) {
        const command = await nextCommand();
        if (command === "attention") this.focusAttention();
        if (command === "toggle-view") this.toggleView();
        if (command === "quick-jump") openOverlay({ mod: this.terminalLayout() === "repo-spaces" ? "repo-spaces" : "work-groups", kind: "dialog", width: 620, height: 520, props: { mode: "jump" } });
      }
    });
  }

  terminalLayout() {
    const active = shared("layout"), saved = shared(terminalLayoutKey);
    if (active === "repo-spaces" || saved === "repo-spaces") return "repo-spaces";
    return "work-groups-preview";
  }

  toggleView() {
    run("layout.switch", { name: shared("layout") === "taskwarrior-board" ? this.terminalLayout() : "taskwarrior-board" });
  }

  focusAttention() {
    const agent = latestAttentionAgent(agents());
    if (!agent) {
      notify({ title: "No agents need attention" });
      return;
    }
    if (shared("layout") === "taskwarrior-board") {
      run("layout.switch", { name: this.terminalLayout() });
    }
    run("agent.focus", { terminal: agent.address });
  }

  render(cx) {
    watchForkRequests(this.forkRequests, cx);
    const t = theme();
    const activeLayout = shared("layout"), terminalLayout = this.terminalLayout();
    const tabs = [
      { label: "Terminals", layout: terminalLayout },
      { label: "Tasks", layout: "taskwarrior-board" },
    ];
    return h_flex().size_full().px(12).py(7).gap(6).items_center().bg(t.chrome)
      .when(window()?.platform === "macos" && !window()?.fullscreen, el => el.pl(96))
      .border_b(1).border_color(t.border)
      .children(tabs.map(tab => {
        const selected = activeLayout === tab.layout || (tab.layout === terminalLayout && activeLayout === "taskwarrior-terminals");
        return h_flex().id(`navigate-${tab.layout}`).h(32).flex_none().px(16)
          .items_center().justify_center().rounded(7).border_1()
          .border_color(selected ? t.accent : t.border)
          .bg(selected ? t.selected : t.chrome)
          .text_color(selected ? t.foreground : t.muted).text_size(13)
          .when(selected, el => el.font_semibold()).cursor_pointer()
          .hover(style => style.bg(selected ? t.selected : t.hover))
          .on_mouse_down("left", (_event, cx) => cx.stop_propagation())
          .on_click(() => { if (activeLayout !== tab.layout) run("layout.switch", { name: tab.layout }); })
          .child(tab.label);
      }));
  }
}
