import { View } from "gpui-kit";
import { h_flex } from "gpui-base";
import { theme, run, shared, window } from "herdr";

export default class BoardNavigation extends View {
  render() {
    const t = theme();
    const activeLayout = shared("layout");
    const tabs = [
      { label: "Terminals", layout: "taskwarrior-terminals" },
      { label: "Board", layout: "taskwarrior-board" },
    ];
    return h_flex().size_full().px(12).py(7).gap(6).items_center().bg(t.chrome)
      .when(window()?.platform === "macos" && !window()?.fullscreen, el => el.pl(96))
      .border_b(1).border_color(t.border)
      .children(tabs.map(tab => {
        const selected = activeLayout === tab.layout;
        return h_flex().id(`navigate-${tab.layout}`).h(32).flex_none().px(16)
          .items_center().justify_center().rounded(7).border_1()
          .border_color(selected ? t.accent : t.border)
          .bg(selected ? t.selected : t.chrome)
          .text_color(selected ? t.foreground : t.muted).text_size(13)
          .when(selected, el => el.font_semibold()).cursor_pointer()
          .hover(style => style.bg(selected ? t.selected : t.hover))
          .on_mouse_down("left", (_event, cx) => cx.stop_propagation())
          .on_click(() => { if (!selected) run("layout.switch", { name: tab.layout }); })
          .child(tab.label);
      }));
  }
}
