import { View, div } from "gpui-kit";
import { v_flex, h_flex } from "gpui-base";
import { focused, agents, terminals, theme } from "herdr";
import { selectedSession } from "./links.js";

export default class SessionPullRequests extends View {
  button(id, label, action, primary = false) {
    const t = theme();
    return h_flex().id(id).h(28).px(9).flex_none().items_center().rounded(6).border_1().border_color(primary ? t.accent : t.border)
      .bg(primary ? t.selected : t.raised).text_size(12).cursor_pointer().hover(style => style.bg(t.hover))
      .on_click((_event, cx) => action(cx)).child(label);
  }

  render() {
    const t = theme();
    const session = selectedSession(focused(), agents(), terminals());
    const prs = session?.prs ?? [];
    return v_flex().id("session-prs").size_full().min_h(0).rounded(10).overflow_hidden().bg(t.background)
      .border_1().border_color(t.border).text_color(t.foreground).text_size(13)
      .child(h_flex().h(42).flex_none().px(14).gap(8).items_center().border_b(1).border_color(t.border)
        .child(div().font_semibold().child("PRs"))
        .child(div().flex_1().min_w(0).truncate().text_right().text_size(11).text_color(t.dim).child(session ? `${prs.length} linked` : "No session")))
      .child(v_flex().id("session-pr-list").flex_1().min_h(0).p(12).gap(12).overflow_y_scrollbar()
        .when(!session, el => el.child(div().text_size(12).text_color(t.muted).child("Select a Pi terminal with the Herdr tracking hook. Run /reload after installing or updating the hook.")))
        .when(Boolean(session), el => el
          .child(div().text_size(12).font_medium().child(session?.name ?? ""))
          .child(div().text_size(10).text_color(t.dim).child(`Pi · ${session?.id.slice(0, 8)} · PRs from this conversation`)))
        .children(prs.map((pr, index) => v_flex().id(`pr-${index}`).gap(8).p(10).rounded(6).border_1().border_color(t.border)
          .child(div().text_size(12).font_medium().child(pr.title))
          .child(div().truncate().text_size(10).text_color(t.dim).child(pr.url))
          .child(h_flex().gap(6)
            .child(this.button(`open-pr-${index}`, "Open", cx => cx.open_url(pr.url), true))
            .child(this.button(`copy-pr-${index}`, "Copy", cx => cx.write_to_clipboard(pr.url))))))
        .when(Boolean(session) && !prs.length, el => el.child(div().text_size(12).text_color(t.muted)
          .child("No PRs yet. Your assistant maintains this list as it creates or works on PRs. You do not need to add links here."))));
  }
}
