import { View, div } from "gpui-kit";
import { h_flex, v_flex, Input, InputState, ScrollHandle } from "gpui-base";
import { agents, checking, closeOverlay, exec, home, machines, nextCommand, notify, openOverlay, panes, props, run, setShared, shared, spaces, terminals, theme } from "herdr";
import { attentionIdentity, attentionStorageKey, attentionTabs, changeUnread, checkedName, folderKey, generalSessions, isUnread, launchArguments, machineGroups, readAttention, readFolders, resolveFolder, sessionSpaces, storageKey } from "./model.js";

const machineName = machine => machine ?? "This Mac";
const statusColor = (status, t) => t[status] || t.dim;

export default class RepoSpaces extends View {
  init(_props, cx) {
    this.folded = new Set();
    this.lastFocusedTab = this.attentionTabs().find(tab => tab.focused)?.key ?? null;
    this.scroll = ScrollHandle.new();
    this.tabScroll = ScrollHandle.new();
    this.machine = props()?.machine ?? null;
    this.input = InputState.new({ value: props()?.folder || "", placeholder: "~/dd/dd-source" });
    this.nameInput = InputState.new({ placeholder: "e.g. Investigate query failure" });
    this.search = InputState.new({ placeholder: "Find a space…" });
    for (const input of [this.input, this.nameInput, this.search]) input.on("change", (_event, cx) => { this.error = ""; cx.notify(); });
    this.input.on("submit", (_event, cx) => this.submit(cx));
    this.nameInput.on("submit", (_event, cx) => this.submit(cx));
    this.search.on("submit", () => { const space = this.matchingSpaces()[0]; if (space) this.openSpace(space); });
    if (!checking()) {
      if (props()?.mode === "folder") this.input.focus();
      if (props()?.mode === "new") this.nameInput.focus();
      if (props()?.mode === "jump") this.search.focus();
      if (!props()?.mode) cx.spawn(async () => {
        for (;;) {
          const command = await nextCommand();
          if (command === "new-tab") this.newTab();
          if (command === "new-space") {
            const space = this.rootSpaces().find(space => space.active);
            this.dialog(space?.folder ? "new" : "folder", space?.machine ?? null, space?.folder || "");
          }
        }
      });
    }
  }

  rootSpaces() {
    return sessionSpaces(spaces(), panes(), terminals());
  }

  attentionTabs() {
    return attentionTabs(spaces(), panes(), terminals(), agents());
  }

  attention() {
    return readAttention(shared(attentionStorageKey));
  }

  spaceTabs(space) {
    const ids = new Set(space.tabs.map(tab => tab.id));
    return this.attentionTabs().filter(tab => ids.has(tab.tab));
  }

  unreadCount(entries) {
    const state = this.attention();
    return entries.filter(entry => isUnread(entry, state)).length;
  }

  markRead(entries, cx) {
    if (checking() || !entries.length) return;
    setShared(attentionStorageKey, changeUnread(this.attention(), entries, false));
    cx?.notify();
  }

  toggleUnread(entries, cx) {
    if (checking() || !entries.length) return;
    const current = this.attentionTabs();
    const targets = entries.map(entry => current.find(candidate => candidate.key === entry.key && attentionIdentity(candidate) === attentionIdentity(entry)));
    if (targets.some(entry => !entry)) {
      notify({ title: "This session changed", body: "Choose it again from the updated list." });
      return;
    }
    const state = this.attention();
    setShared(attentionStorageKey, changeUnread(state, targets, !targets.some(entry => isUnread(entry, state))));
    cx.notify();
  }

  unreadButton(id, entries) {
    const unread = this.unreadCount(entries) > 0;
    return this.button(id, unread ? "●" : "○", cx => this.toggleUnread(entries, cx))
      .text_color(unread ? theme().accent : theme().dim).tooltip(unread ? "Mark read" : "Mark unread");
  }

  newTab() {
    const space = this.rootSpaces().find(space => space.active);
    if (!space) return;
    try {
      const { folder } = launchArguments(space.machine, space.folder, "Terminal", machines());
      run("tab.new", { space: space.id, folder });
    } catch (error) { notify({ title: "Cannot open tab", body: error.message }); }
  }

  header() {
    const t = theme(), space = spaces().find(space => space.active);
    return h_flex().size_full().px(8).gap(5).items_center().bg(t.chrome)
      .child(h_flex().id("repo-space-tabs").flex_1().min_w(0).gap(5).items_center().overflow_x_scrollbar().track_scroll(this.tabScroll)
      .children((space?.tabs || []).map(tab => {
        const entry = this.attentionTabs().find(entry => entry.tab === tab.id);
        return h_flex().id(`repo-tab-${tab.id}`).flex_none().h(30).px(8).gap(7).items_center().rounded(6)
          .bg(tab.active ? t.selected : t.chrome).hover(style => style.bg(t.hover)).cursor_pointer()
          .on_click((_event, cx) => {
            const current = this.attentionTabs().find(entry => entry.tab === tab.id);
            if (!spaces().some(candidate => candidate.tabs.some(current => current.id === tab.id))) return;
            this.markRead(current ? [current] : [], cx);
            run("tab.select", { id: tab.id });
          })
          .child(div().text_size(12).text_color(t.foreground).when(isUnread(entry, this.attention()), el => el.font_semibold()).child(tab.name))
          .when(Boolean(entry), el => el.child(this.unreadButton(`tab-unread-${tab.id}`, [entry])))
          .child(this.button(`close-repo-tab-${tab.id}`, "×", () => {
            if (spaces().some(candidate => candidate.tabs.some(current => current.id === tab.id))) run("tab.close", { id: tab.id });
          }));
      })))
      .child(this.button("new-shell-tab", "+", () => this.newTab()).tooltip("Open a shell in this session root"))
      .child(this.button("session-prs-toggle", "PRs", () => run("layout.toggle", { id: "panel" })).tooltip("Show or hide this Pi conversation's PR links"));
  }

  folders() {
    return readFolders(shared(storageKey));
  }

  generalSessions() {
    return generalSessions(spaces(), panes(), terminals());
  }

  openGeneral(session) {
    const current = this.generalSessions().find(candidate => candidate.key === session.key && candidate.pane === session.pane);
    if (!current || !machines().some(machine => machine.name === current.machine && machine.layout === "ready")) {
      notify({ title: "This general session changed", body: "Choose it again from the updated list." });
      return;
    }
    this.markRead(this.attentionTabs().filter(tab => tab.tab === current.tab));
    run("pane.focus", { pane: current.pane });
  }

  generalSection(sessions) {
    const t = theme();
    return v_flex().id("general-sessions").flex_none().px(12).pb(12).gap(4).border_b(1).border_color(t.border)
      .child(div().px(4).py(5).text_size(11).font_semibold().text_color(t.muted).child("General"))
      .children(sessions.map(session => h_flex().id(`general-session-${session.pane}`).px(8).py(8).gap(8).items_center().rounded(6)
        .bg(session.focused ? t.selected : t.chrome).hover(style => style.bg(t.hover)).cursor_pointer()
        .tooltip(`${session.title} · ${machineName(session.machine)}`)
        .on_click(() => this.openGeneral(session))
        .child(div().text_color(statusColor(session.status, t)).child("●"))
        .child(div().flex_1().truncate().text_size(12).when(this.unreadCount(this.attentionTabs().filter(tab => tab.tab === session.tab)) > 0, el => el.font_semibold()).child(session.name))
        .child(this.unreadButton(`general-unread-${session.pane}`, this.attentionTabs().filter(tab => tab.tab === session.tab)))));
  }

  button(id, label, action) {
    const t = theme();
    return div().id(id).px(8).h(26).flex_none().flex().items_center().justify_center().rounded(5).text_size(12)
      .text_color(t.muted).hover(style => style.bg(t.hover).text_color(t.foreground)).cursor_pointer()
      .on_mouse_down("left", (_event, cx) => cx.stop_propagation())
      .on_click((_event, cx) => { cx.stop_propagation(); action(cx); }).child(label);
  }

  dialog(mode, machine, folder = "") {
    openOverlay({ mod: "repo-spaces", kind: "dialog", width: 500, height: 330, props: { mode, machine, folder } });
  }

  openSpace(space) {
    const current = this.rootSpaces().find(candidate => candidate.id === space.id && candidate.machine === space.machine && candidate.folder === space.folder);
    if (!current) {
      notify({ title: "This space is no longer available" });
      return;
    }
    if (props()?.overlay) closeOverlay(props().overlay);
    if (shared("layout") !== "repo-spaces") run("layout.switch", { name: "repo-spaces" });
    const tab = current.tabs.find(tab => tab.active) || current.tabs[0];
    if (tab) {
      this.markRead(this.attentionTabs().filter(entry => entry.tab === tab.id));
      run("tab.select", { id: tab.id });
    }
    else run("space.select", { id: current.id });
  }

  submit(cx) {
    if (this.busy || checking() || !["folder", "new"].includes(props()?.mode)) return;
    this.busy = true;
    this.error = "";
    cx.notify();
    const machine = this.machine, value = this.input.value(), mode = props().mode, overlay = props().overlay;
    cx.spawn(async cx => {
      try {
        const name = mode === "new" ? checkedName(this.nameInput.value()) : null;
        if (!machines().some(candidate => candidate.name === machine && candidate.layout === "ready")) throw new Error("This machine is unavailable. Reconnect it first.");
        const folder = await resolveFolder(exec, machine, value);
        if (this.closed) return;
        if (!machines().some(candidate => candidate.name === machine && candidate.layout === "ready")) throw new Error("This machine is unavailable. Reconnect it first.");
        if (mode === "new") run("space.new", launchArguments(machine, folder, name, machines()));
        const folders = this.folders().filter(entry => folderKey(entry.machine, entry.folder) !== folderKey(machine, folder));
        setShared(storageKey, { version: 1, folders: [...folders, { machine, folder }] });
        closeOverlay(overlay);
      } catch (error) {
        if (!this.closed) this.error = error.message;
      } finally {
        this.busy = false;
        if (!this.closed) cx.notify();
      }
    });
  }

  field(input, id) {
    const t = theme();
    return Input.new(input).id(id).w_full().h(36).px(10).rounded(6).border_1().border_color(t.input).bg(t.background).text_size(13);
  }

  form() {
    const t = theme(), isNew = props().mode === "new";
    return v_flex().id("repo-space-form").size_full().p(18).gap(12).bg(t.surface).text_color(t.foreground)
      .child(div().text_size(17).font_semibold().child(isNew ? "New Pi space" : "Add session root"))
      .child(h_flex().gap(6).children(machines().map(machine => this.button(`choose-machine-${machine.name}`, `${machine.name === this.machine ? "● " : ""}${machineName(machine.name)}`, cx => {
        if (this.busy || isNew) return;
        this.machine = machine.name; this.error = ""; cx.notify();
      }))))
      .child(div().text_size(11).text_color(t.muted).child(isNew ? `Pi session root · ${props().folder}` : "Folder on the selected machine"))
      .when(!isNew, el => el.child(this.field(this.input, "session-root")))
      .when(isNew, el => el.child(this.field(this.nameInput, "space-name")))
      .child(div().text_size(11).text_color(t.muted).child(isNew ? "Starts Pi here with no prompt. Repo instructions control worktree use." : "Use an absolute path or ~/. Adding a folder does not start Pi."))
      .when(Boolean(this.error), el => el.child(div().text_size(12).text_color(t.blocked).child(this.error)))
      .child(div().flex_1())
      .child(h_flex().justify_end().gap(8)
        .child(this.button("cancel-repo-space", "Cancel", () => closeOverlay(props().overlay)))
        .child(this.button("save-repo-space", this.busy ? "Checking…" : isNew ? "Start Pi" : "Add folder", cx => this.submit(cx))));
  }

  matchingSpaces() {
    const query = this.search.value().trim().toLowerCase();
    return this.rootSpaces().filter(space => `${space.name} ${space.folder} ${machineName(space.machine)}`.toLowerCase().includes(query));
  }

  jump() {
    const t = theme();
    return v_flex().size_full().p(16).gap(10).bg(t.surface).text_color(t.foreground)
      .child(div().text_size(17).font_semibold().child("Go to space"))
      .child(this.field(this.search, "find-space"))
      .child(v_flex().id("space-search-results").flex_1().min_h(0).gap(4).overflow_y_scrollbar()
        .children(this.matchingSpaces().map(space => v_flex().id(`find-${space.rowId || space.id}`).p(9).rounded(6).hover(style => style.bg(t.hover)).cursor_pointer()
          .on_click(() => this.openSpace(space))
          .child(div().text_size(13).child(space.name))
          .child(div().text_size(10).text_color(t.muted).child(`${machineName(space.machine)} · ${space.folder || "~"}`)))))
      .child(this.button("close-space-search", "Close", () => closeOverlay(props().overlay)));
  }

  folderLabel(folder, machine) {
    const localHome = machine === null ? home() : null;
    if (!folder) return "Pi session root unavailable";
    return localHome && (folder === localHome || folder.startsWith(`${localHome}/`)) ? `~${folder.slice(localHome.length)}` : folder;
  }

  spaceRow(space, available) {
    const t = theme(), entries = this.spaceTabs(space), unread = this.unreadCount(entries);
    return h_flex().id(`repo-space-${space.rowId || space.id}`).ml(16).px(8).py(6).gap(7).items_center().rounded(6)
      .bg(space.active ? t.selected : t.chrome).hover(style => style.bg(t.hover)).cursor_pointer()
      .on_click(() => { if (available) this.openSpace(space); })
      .child(div().text_color(statusColor(space.status, t)).child("●"))
      .child(div().flex_1().min_w(0).truncate().text_size(12).text_color(space.active ? t.foreground : t.muted).when(unread > 0, el => el.font_semibold()).child(space.name))
      .when(unread > 0, el => el.child(div().text_size(10).text_color(t.accent).child(`${unread} unread`)))
      .when(entries.length > 0, el => el.child(this.unreadButton(`space-unread-${space.rowId || space.id}`, entries)))
      .child(div().text_size(10).text_color(t.dim).child(String(space.tabs.length)))
      .child(this.button(`rename-space-${space.rowId || space.id}`, "✎", () => {
        if (available && spaces().some(candidate => candidate.id === space.id)) run("space.rename", { id: space.id });
      }).tooltip("Rename space"));
  }

  folderSection(group, available) {
    const t = theme(), folded = this.folded.has(group.key);
    const unread = this.unreadCount(group.spaces.flatMap(space => this.spaceTabs(space)));
    return v_flex().id(`repo-folder-${group.key}`).flex_none().gap(3)
      .child(h_flex().items_center().gap(4)
        .child(div().id(`fold-${group.key}`).flex_1().min_w(0).px(7).py(7).text_size(11).text_color(t.foreground).cursor_pointer().truncate()
          .tooltip(group.folder || "Pi has not published a verified session root. Reload its session-link extension.")
          .on_click((_event, cx) => { folded ? this.folded.delete(group.key) : this.folded.add(group.key); cx.notify(); })
          .child(`${folded ? "▸" : "▾"} ${this.folderLabel(group.folder, group.machine)}`))
        .when(unread > 0, el => el.child(div().id(`folder-unread-${group.key}`).text_size(10).text_color(t.accent).child(`${unread} unread`)))
        .when(available && Boolean(group.folder), el => el.child(this.button(`new-space-${group.key}`, "+", () => this.dialog("new", group.machine, group.folder)).tooltip("New Pi space in this folder"))))
      .when(!folded, el => el.children(group.spaces.map(space => this.spaceRow(space, available))))
      .when(!folded && !group.spaces.length, el => el.child(div().ml(22).py(4).text_size(11).text_color(t.dim).child("No spaces yet. Click + to start Pi.")));
  }

  render() {
    if (["folder", "new"].includes(props()?.mode)) return this.form();
    if (props()?.mode === "jump") return this.jump();
    if (props()?.mode === "header") return this.header();
    const focused = this.attentionTabs().find(tab => tab.focused);
    if (this.lastFocusedTab !== (focused?.key ?? null)) {
      this.lastFocusedTab = focused?.key ?? null;
      if (focused) this.markRead([focused]);
    }
    const general = this.generalSessions(), generalTabs = new Set(general.map(session => session.tab));
    const groupedSpaces = this.rootSpaces().filter(space => !space.tabs.length || !space.tabs.every(tab => generalTabs.has(tab.id)));
    const t = theme(), groups = machineGroups(machines(), groupedSpaces, this.folders());
    const rows = groups.flatMap(machine => [{ machine }, ...machine.folders.map(group => ({ machine, group }))]);
    const active = groupedSpaces.find(space => space.active);
    const selection = active ? JSON.stringify([active.id, active.folder, active.tabs.find(tab => tab.active)?.id]) : null;
    if (this.selection !== selection) {
      this.selection = selection;
      if (active) {
        const key = folderKey(active.machine, active.folder);
        this.folded.delete(key);
        const index = rows.findIndex(row => row.group?.key === key);
        if (index >= 0) this.scroll.scroll_to_item(index);
      }
    }
    return v_flex().id("repo-spaces-sidebar").size_full().min_h(0).bg(t.chrome).text_color(t.foreground)
      .child(h_flex().px(14).py(12).items_center().justify_between()
        .child(div().text_size(15).font_semibold().child("Spaces"))
        .child(this.button("manage-machines", "Machines", () => openOverlay({ mod: "spaces", kind: "dialog", width: 430, height: 580 }))))
      .when(general.length > 0, el => el.child(this.generalSection(general)))
      .child(v_flex().id("repo-machine-list").flex_1().min_h(0).px(8).gap(14).overflow_y_scrollbar().track_scroll(this.scroll)
        .children(rows.map(({ machine, group }) => group ? this.folderSection(group, machine.layout === "ready")
          : h_flex().id(`repo-machine-${machine.name}`).flex_none().pt(8).px(6).gap(6).items_center().justify_between()
            .child(div().flex_1().truncate().text_size(11).font_semibold().text_color(t.muted).child(machineName(machine.name)))
            .when(machine.layout !== "ready", el => el.child(div().text_size(10).text_color(t.dim).child(machine.layout)))
            .when(machine.layout === "ready", el => el.child(this.button(`add-folder-${machine.name}`, "+ folder", () => this.dialog("folder", machine.name)))))))
      .child(div().p(12).text_size(10).text_color(t.dim).child("Machine → Pi session root → spaces\nTool working directories stay independent."));
  }

  close() {
    this.closed = true;
    this.input.release(); this.nameInput.release(); this.search.release();
  }
}
