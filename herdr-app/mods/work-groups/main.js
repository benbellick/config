import { View, div, svg } from "gpui-kit";
import { h_flex, v_flex, Input, InputState, ScrollHandle } from "gpui-base";
import { agents, checking, closeOverlay, exec, layout, nextCommand, notify, openOverlay, panes, props, run, setAgentOrder, setShared, settings, shared, spaces, terminals, theme } from "herdr";
import { assignGroup, createGroup, generalSectionId, generalSectionName, isStandalone, isUnread, markRead, markUnread, moveSession, readState, renameGroup, reorderGroup, resetPlacement, sessionEntries, tabEntries, standaloneSessions, storageKey, workGroups } from "./model.js";
import { lookupRepository, repositoryCacheKey, repositoryLocation } from "./repos.js";
import { dragTarget, updateDrag } from "./drag.js";
import { jumpTargets } from "./jump.js";
import { rememberWorktreeTab, renameWorktree, worktreeGroups } from "./worktrees.js";

const machineName = machine => machine ? machine.replace(/^workspace-/, "") : "Mac";
const findNode = (node, id) => node?.id === id ? node : (node?.children || []).map(child => findNode(child, id)).find(Boolean);

export default class WorkGroups extends View {
  init(_props, cx) {
    this.folded = new Set();
    this.expandedWorktrees = new Set();
    this.dropBounds = new Map();
    this.liveTargets = new Set();
    this.handle = cx.focus_handle();
    this.onlyAttention = false;
    this.lastFocused = this.entries().find(entry => entry.focused)?.key ?? null;
    this.revealEntry = this.lastFocused;
    this.tabScroll = ScrollHandle.new();
    this.groupScroll = ScrollHandle.new();
    if (["new", "rename", "rename-worktree"].includes(props()?.mode)) {
      const state = this.state();
      const group = workGroups(this.entries(), state).find(group => group.id === props().groupId);
      const value = props().mode === "rename-worktree" ? worktreeGroups(group, state).find(section => section.id === props().worktreeId)?.name || ""
        : props().mode === "rename" ? (props().groupId === generalSectionId ? generalSectionName(state) : group?.name || "") : "";
      this.input = InputState.new({ value, placeholder: "e.g. Postgres compatibility" });
      this.input.on("change", (_event, cx) => { this.error = ""; cx.notify(); });
      if (!checking()) this.input.focus();
    }
    if (props()?.mode === "jump") {
      this.jumpAt = 0;
      this.input = InputState.new({ placeholder: "Find a tab, chat, shell, or work group…" });
      this.input.on("change", (_event, cx) => { this.jumpAt = 0; this.jumpKey = null; this.groupScroll.scroll_to_item(0); cx.notify(); });
      this.input.on("submit", (_event, cx) => {
        const rows = this.jumpRows();
        this.openJump(this.jumpKey ? rows.find(row => row.tab.key === this.jumpKey) : rows[this.jumpAt], cx);
      });
      if (!checking()) { this.input.focus(); this.refreshRepositories(cx); }
    }
    if (!checking() && !props()?.mode) {
      this.refreshRepositories(cx);
      cx.timer.every(2000, cx => this.refreshRepositories(cx));
      cx.spawn(async cx => {
        for (;;) {
          const command = await nextCommand();
          if (command === "new-group") this.newGroup();
          if (command === "next-tab" || command === "prev-tab") this.cycleTab(command === "next-tab" ? 1 : -1, cx);
          if (command === "mark-unread" || command === "mark-read") {
            const entry = this.entries().find(entry => entry.focused && entry.isAgent);
            if (entry) {
              this.revealEntry = entry.key;
              this.save(command === "mark-unread" ? markUnread(this.state(), entry) : markRead(this.state(), entry), cx);
            }
          }
        }
      });
    }
  }

  sessions() {
    return sessionEntries(spaces(), panes(), agents(), terminals(), shared(repositoryCacheKey) || {}, { preservePanes: true });
  }

  entries() {
    return tabEntries(this.sessions());
  }

  refreshRepositories(cx) {
    if (this.checkingRepositories || this.isClosed) return;
    const now = Date.now(), cache = shared(repositoryCacheKey) || {};
    const locations = new Map(this.sessions().filter(entry => entry.cwd).map(entry => [repositoryLocation(entry), entry]));
    const due = [...locations].filter(([key]) => (!cache[key]?.error && cache[key]?.repo && !cache[key].repo.worktree)
      || !Number.isFinite(cache[key]?.at) || now - cache[key].at > (cache[key].error ? 10000 : 60000));
    if (!due.length) return;
    this.checkingRepositories = true;
    cx.spawn(async cx => {
      try {
        for (let index = 0; index < due.length && !this.isClosed; index += 3) {
          await Promise.all(due.slice(index, index + 3).map(async ([key, entry]) => {
            let result;
            try { result = { repo: await lookupRepository(exec, entry) }; }
            catch {
              if (this.isClosed) return;
              result = { ...(shared(repositoryCacheKey)?.[key] || {}), error: true };
            }
            if (this.isClosed) return;
            setShared(repositoryCacheKey, { ...(shared(repositoryCacheKey) || {}), [key]: { ...result, at: Date.now() } });
            cx.notify();
          }));
        }
      } finally { this.checkingRepositories = false; }
    });
  }

  state() {
    return readState(shared(storageKey));
  }

  save(state, cx) {
    if (!checking()) setShared(storageKey, state);
    cx.notify();
  }

  current(entry) {
    const current = this.entries().find(candidate => candidate.key === entry.key && candidate.pane === entry.pane && candidate.primaryKey === entry.primaryKey);
    if (!current) notify({ title: "This tab changed", body: "Choose it again from the updated list." });
    return current;
  }

  open(entry, cx) {
    const current = this.current(entry);
    if (!current) return;
    this.lastFocused = current.key;
    this.save(rememberWorktreeTab(markRead(this.state(), current), current), cx);
    run("tab.select", { id: current.tab });
  }

  openWorktree(section, cx) {
    const entries = this.entries(), state = this.state();
    const group = workGroups(entries, state).find(group => group.id === section.groupId);
    const current = worktreeGroups(group).find(candidate => candidate.id === section.id);
    if (!current) { notify({ title: "This worktree changed", body: "Choose it again from the updated list." }); return; }
    const entry = current.entries.find(entry => entry.focused)
      || current.entries.find(entry => entry.key === state.selectedTabs[section.id]) || current.entries[0];
    this.open(entry, cx);
  }

  cycleTab(direction, cx) {
    const entries = this.entries(), state = this.state(), active = entries.find(entry => entry.focused);
    if (!active) return;
    const group = workGroups(entries, state).find(group => group.entries.some(entry => entry.key === active.key));
    const tabs = worktreeGroups(group).find(section => section.id === active.worktree.id)?.entries
      || standaloneSessions(entries, state).filter(entry => entry.worktree.id === active.worktree.id);
    if (tabs.length < 2) return;
    const index = tabs.findIndex(entry => entry.key === active.key);
    this.open(tabs[(index + direction + tabs.length) % tabs.length], cx);
  }

  jumpRows() {
    return jumpTargets(this.entries(), this.state(), this.input.value());
  }

  openJump(target, cx) {
    if (!target) return;
    const tab = this.current(target.tab);
    if (!tab) return;
    const pane = target.pane && tab.members.find(member => member.key === target.pane.key && member.pane === target.pane.pane);
    if (target.pane && !pane) {
      notify({ title: "This pane changed", body: "Choose it again from the updated list." });
      return;
    }
    this.save(rememberWorktreeTab(markRead(this.state(), tab), tab), cx);
    closeOverlay(props().overlay);
    if (shared("layout") !== "work-groups-preview") run("layout.switch", { name: "work-groups-preview" });
    run(pane ? "pane.focus" : "tab.select", pane ? { pane: pane.pane } : { id: tab.tab });
  }

  quickJump() {
    const t = theme(), rows = this.jumpRows();
    const selected = rows.findIndex(row => row.tab.key === this.jumpKey);
    this.jumpAt = Math.max(0, Math.min(selected >= 0 ? selected : this.jumpAt, rows.length - 1));
    this.jumpKey = rows[this.jumpAt]?.tab.key;
    return v_flex().id("work-quick-jump").size_full().min_h(0).p(16).gap(10).bg(t.surface).text_color(t.foreground).track_focus(this.handle)
      .on_key_down((event, cx) => {
        if (["escape", "cmd-p"].includes(event.keystroke)) { closeOverlay(props().overlay); cx.stop_propagation(); return; }
        if (!rows.length || !["up", "down", "home", "end"].includes(event.keystroke)) return;
        if (event.keystroke === "home") this.jumpAt = 0;
        else if (event.keystroke === "end") this.jumpAt = rows.length - 1;
        else this.jumpAt = (this.jumpAt + (event.keystroke === "down" ? 1 : -1) + rows.length) % rows.length;
        this.jumpKey = rows[this.jumpAt].tab.key;
        this.groupScroll.scroll_to_item(this.jumpAt);
        cx.stop_propagation(); cx.notify();
      })
      .child(h_flex().items_center().justify_between()
        .child(div().text_size(16).font_semibold().child("Go to work"))
        .child(this.button("close-quick-jump", "Esc", () => closeOverlay(props().overlay))))
      .child(Input.new(this.input).id("quick-jump-search").w_full().h(36).px(10).rounded(6).border_1().border_color(t.input).bg(t.background).text_size(13))
      .child(v_flex().id("quick-jump-results").flex_1().min_h(0).gap(4).overflow_y_scrollbar().track_scroll(this.groupScroll)
        .children(rows.map((row, index) => v_flex().id(`jump-tab-${row.tab.tab}`).flex_none().p(10).gap(4).rounded(6)
          .bg(index === this.jumpAt ? t.selected : t.surface).hover(style => style.bg(t.hover)).cursor_pointer()
          .on_click((_event, cx) => this.openJump(row, cx))
          .child(div().truncate().text_size(13).font_medium().child(row.name))
          .child(div().truncate().text_size(10).text_color(t.muted).child(row.detail))))
        .when(!rows.length, el => el.child(div().p(16).text_size(12).text_color(t.muted).child("No matching tabs or panes."))))
      .child(div().text_size(10).text_color(t.dim).child("↑ ↓ choose · Enter opens · Esc cancels · Tabs keep their splits"));
  }

  button(id, text, action, selected = false) {
    const t = theme();
    return h_flex().id(id).h(27).px(9).flex_none().gap(5).items_center().justify_center().rounded(6)
      .bg(selected ? t.selected : t.chrome).text_color(selected ? t.foreground : t.muted).text_size(11.5).cursor_pointer()
      .hover(style => style.bg(t.hover).text_color(t.foreground))
      .on_mouse_down("left", (_event, cx) => cx.stop_propagation())
      .on_click((event, cx) => { cx.stop_propagation(); action(cx); }).child(text);
  }

  startDrag(source, event, cx) {
    this.suppressClick = false;
    this.drag = { ...source, primaryKey: this.entries().find(entry => entry.key === source.key)?.primaryKey,
      start: event.position, position: event.position, active: false };
    this.dropTarget = null;
    this.handle.focus();
    cx.stop_propagation();
  }

  grip(source) {
    return div().id(`drag-${source.type}-${source.id || source.key}`).w(12).flex_none().text_size(12).text_color(theme().dim).cursor_pointer()
      .tooltip(source.type === "group" ? "Drag to reorder groups" : "Drag to reorder or move to another section")
      .on_mouse_down("left", (event, cx) => this.startDrag(source, event, cx))
      .on_click((_event, cx) => cx.stop_propagation()).child("⠿");
  }

  dropZone(element, id, target) {
    this.liveTargets.add(id);
    return element.on_window_mouse_move(event => { this.dropBounds.set(id, { ...target, bounds: event.bounds }); });
  }

  targetAt(position) {
    const targets = [...this.dropBounds].filter(([id]) => this.liveTargets.has(id)).map(([, target]) => target);
    return dragTarget(this.drag, position, this.listBounds, targets);
  }

  moveDrag(event, cx) {
    this.sidebarBounds = event.bounds;
    if (!this.drag) return;
    this.drag = updateDrag(this.drag, event);
    if (!this.drag) { this.cancelDrag(cx); return; }
    this.suppressClick = this.drag.active;
    this.dropTarget = this.targetAt(event.position);
    cx.notify();
  }

  cancelDrag(cx) {
    this.drag = null;
    this.dropTarget = null;
    cx.notify();
  }

  finishDrag(event, cx) {
    if (!this.drag) return;
    const source = this.drag, target = this.targetAt(event.position);
    this.cancelDrag(cx);
    if (!target) return;
    try {
      const entries = this.entries(), state = this.state();
      if (source.type === "session") {
        const entry = entries.find(entry => entry.key === source.key && entry.pane === source.pane && entry.primaryKey === source.primaryKey);
        if (!entry) throw new Error("This tab changed. Try dragging again.");
        const groupId = target.type === "session" ? target.groupId : target.id;
        this.save(moveSession(state, entries, source.key, groupId, target.type === "session" ? target.key : null, target.after), cx);
        this.folded.delete(groupId);
        this.revealEntry = source.key;
      } else this.save(reorderGroup(state, entries, source.id, target.id, target.after), cx);
    } catch (error) { notify({ title: "Could not move item", body: error.message }); }
  }

  dragPreview() {
    const t = theme(), bounds = this.sidebarBounds, zoom = settings().zoom;
    if (!this.drag?.active || !bounds) return div();
    const left = Math.max(8, Math.min((this.drag.position.x - bounds.x) / zoom + 12, bounds.width / zoom - 228));
    const top = Math.max(8, Math.min((this.drag.position.y - bounds.y) / zoom + 12, bounds.height / zoom - 48));
    return div().id("work-drag-preview").absolute().left(left).top(top).w(220).p(9).rounded(7).bg(t.popover)
      .border_1().border_color(t.accent).text_color(t.foreground).text_size(12).truncate().child(this.drag.name);
  }

  newGroup(entry) {
    openOverlay({ mod: "work-groups", kind: "dialog", width: 420, height: 225, props: { mode: "new", entryKey: entry?.key, primaryKey: entry?.primaryKey } });
  }

  rename(groupId, worktreeId) {
    openOverlay({ mod: "work-groups", kind: "dialog", width: 420, height: 225,
      props: { mode: worktreeId ? "rename-worktree" : "rename", groupId, worktreeId } });
  }

  renameButton(groupId) {
    return this.button(`rename-${groupId}`, "✎", () => this.rename(groupId)).w(22).h(22).px(0).tooltip("Rename grouping");
  }

  menu(entry) {
    openOverlay({ mod: "work-groups", kind: "popup", width: 310, height: 450, props: { mode: "assign", entryKey: entry.key, pane: entry.pane, primaryKey: entry.primaryKey } });
  }

  assignMenu(entries, state, groups) {
    const t = theme();
    const entry = entries.find(candidate => candidate.key === props().entryKey && candidate.pane === props().pane && (!props().primaryKey || candidate.primaryKey === props().primaryKey));
    if (!entry) return div().p(14).text_color(t.muted).child("This tab is no longer available.");
    const place = (next, cx) => {
      if (!this.current(entry)) return;
      this.save(next, cx);
      closeOverlay(props().overlay);
    };
    const assign = (groupId, cx) => place(assignGroup(this.state(), entry, groupId), cx);
    return v_flex().size_full().min_h(0).p(8).gap(5).bg(t.popover)
      .child(div().px(8).pt(5).text_size(12).font_semibold().text_color(t.foreground).truncate().child(entry.name))
      .child(div().px(8).pb(5).text_size(11).text_color(t.dim).child("Move the whole tab · keeps its panes and splits"))
      .child(this.button("rename-tab", "Rename tab…", () => {
        if (!this.current(entry)) return;
        closeOverlay(props().overlay);
        run("tab.rename", { id: entry.tab });
      }).justify_start())
      .child(this.button("tab-toggle-unread", isUnread(entry, state) ? "Mark read" : "Mark unread", cx =>
        place(isUnread(entry, this.state()) ? markRead(this.state(), entry) : markUnread(this.state(), entry), cx)).justify_start())
      .child(this.button("standalone-session", `${isStandalone(entry, state) ? "✓ " : ""}Show at top level`, cx => assign(null, cx)).justify_start())
      .child(v_flex().id("group-options").flex_1().min_h(0).overflow_y_scrollbar().gap(2)
        .children(groups.map(group => this.button(`assign-${group.id}`, `${group.entries.some(member => member.key === entry.key) ? "✓ " : ""}${group.name}`, cx => assign(group.id, cx)).justify_start()))
        .child(this.button("use-repo-group", `Use ${entry.repo ? "repo" : "default"} group · ${state.names?.[entry.defaultGroup] || entry.defaultGroupName}`, cx => assign(entry.defaultGroup, cx)).justify_start())
        .child(this.button("restore-original-group", "Reset placement", cx => place(resetPlacement(this.state(), entry), cx)).justify_start()))
      .child(this.button("assign-new-group", "+ New work group…", () => { closeOverlay(props().overlay); this.newGroup(entry); }).justify_start());
  }

  groupDialog() {
    const t = theme();
    const isWorktree = props().mode === "rename-worktree";
    const isRenaming = props().mode === "rename" || isWorktree;
    return v_flex().size_full().p(18).gap(12).bg(t.surface).text_color(t.foreground)
      .child(div().text_size(17).font_semibold().child(isWorktree ? "Rename worktree grouping" : isRenaming ? "Rename grouping" : "New work group"))
      .child(div().text_size(12).text_color(t.muted).child(isWorktree ? "Tab names, Git branch, and path stay the same." : isRenaming ? "Changes this preview's label. Tabs stay in place." : "Group tabs across machines. Keep their panes and splits."))
      .child(Input.new(this.input).w_full().h(34).px(8).rounded(6).border_1().border_color(t.input).bg(t.background).text_size(13))
      .child(div().flex_1().text_size(11).text_color(t.blocked).child(this.error || ""))
      .child(h_flex().gap(6).justify_end()
        .child(this.button("cancel-group", "Cancel", () => closeOverlay(props().overlay)))
        .child(this.button(isRenaming ? "save-group-name" : "create-group", isRenaming ? "Save name" : "Create group", cx => {
          try {
            const entries = this.entries(), state = this.state();
            let next;
            if (isWorktree) next = renameWorktree(state, workGroups(entries, state).find(group => group.id === props().groupId), props().worktreeId, this.input.value());
            else if (isRenaming) next = renameGroup(state, entries, props().groupId, this.input.value());
            else {
              const id = `custom:${Date.now().toString(36)}-${Math.random().toString(36).slice(2, 8)}`;
              next = createGroup(state, entries, this.input.value(), id);
              const entry = entries.find(candidate => candidate.key === props().entryKey);
              if (props().entryKey && (!entry || (props().primaryKey && entry.primaryKey !== props().primaryKey))) throw new Error("The tab changed. Create the group from its updated menu.");
              if (entry) next = assignGroup(next, entry, id);
            }
            this.save(next, cx);
            closeOverlay(props().overlay);
          } catch (error) { this.error = error.message; cx.notify(); }
        }, true)));
  }

  panelButton(id, text, icon) {
    const root = layout();
    const isOpen = !findNode(root, "panel")?.hidden && findNode(root, "panel-body")?.active === id;
    return this.button(`group-panel-${id}`, text, () => {
      if (isOpen) run("layout.hide", { id: "panel" });
      else {
        run("layout.select", { stack: "panel-body", child: id });
        run("layout.show", { id: "panel" });
      }
    }, isOpen).child(svg(icon).size(12));
  }

  header(entries, state, groups) {
    const t = theme();
    const active = entries.find(entry => entry.focused);
    const group = groups.find(group => group.entries.some(entry => entry.key === active?.key));
    const section = worktreeGroups(group, state).find(section => section.id === active?.worktree.id);
    const selected = section?.entries.findIndex(entry => entry.key === active?.key) ?? -1;
    const selection = JSON.stringify([group?.id, section?.id, active?.key, selected]);
    if (this.selected !== selection) {
      this.selected = selection;
      if (selected >= 0) this.tabScroll.scroll_to_item(selected);
    }
    return h_flex().size_full().px(10).gap(8).min_w(0).items_center().bg(t.chrome).border_b(1).border_color(t.border)
      .child(div().max_w(270).truncate().font_semibold().text_size(12).text_color(t.foreground)
        .tooltip(section ? `${group.name}\n${section.root || section.name}\n${section.machine || "This Mac"}` : active?.name || "Work")
        .child(section ? `${group.name} › ${section.name}` : active?.name || "Work"))
      .child(h_flex().id("work-group-tabs").flex_1().min_w(0).h_full().gap(4).items_center().overflow_x_scrollbar().track_scroll(this.tabScroll)
        .children((section?.entries || []).map(entry => this.button(`group-tab-${entry.pane}`, div().max_w(135).truncate().child(entry.name), cx => this.open(entry, cx), entry.key === active?.key)
          .on_mouse_down("right", () => this.menu(entry))
          .max_w(220).tooltip(`${entry.name}\n${entry.repo?.id || entry.cwd || "No repo"}\n${entry.machine || "This Mac"} · ${entry.spaceName}`)
          .child(div().flex_none().text_size(9).text_color(t.dim).child(machineName(entry.machine)))
          .child(this.button(`tab-unread-${entry.pane}`, isUnread(entry, state) ? "●" : "○", cx => {
            const current = this.current(entry);
            if (!current) return;
            const state = this.state();
            this.save(isUnread(current, state) ? markRead(state, current) : markUnread(state, current), cx);
          }).w(22).h(22).px(0).text_color(isUnread(entry, state) ? t.accent : t.dim)
            .tooltip(isUnread(entry, state) ? "Mark read" : "Mark unread")))))
      .when(Boolean(active), el => el.child(this.button("active-tab-menu", "…", () => this.menu(active)).tooltip("Rename tab, mark unread, or change placement")))
      .child(this.button("new-group-tab", "+", () => run("tab.new")).tooltip("New tab · Cmd+T"))
      .child(this.button("group-quick-jump", "⌕", () => run("board-navigation.quick-jump")).tooltip("Go to a tab or pane · Cmd+P"))
      .child(this.panelButton("files", "Files", "mods/files/file.svg"))
      .child(this.panelButton("changes", "Changes", "mods/changes/changes.svg"))
      .when(Boolean(findNode(layout(), "prs")), el => el.child(this.panelButton("prs", "PRs", "mods/session-prs/pr.svg")));
  }

  status(entry, state) {
    if (entry.status === "blocked") return "Needs you";
    if (isUnread(entry, state)) return entry.status === "working" ? "Unread · working" : "Unread";
    return entry.status === "working" ? "Working" : entry.isAgent ? "Idle" : "Tool";
  }

  row(entry, state, standalone = false, groupId = generalSectionId) {
    const t = theme();
    const unread = isUnread(entry, state);
    const target = this.dropTarget?.type === "session" && this.dropTarget.key === entry.key ? this.dropTarget : null;
    const color = entry.status === "blocked" ? t.blocked : unread ? t.accent : entry.status === "working" ? t.working : t.dim;
    return this.dropZone(h_flex().id(`work-session-${entry.pane}`).h(entry.isAgent ? 51 : 34).flex_none().px(9).gap(8).rounded(7).items_center(), `session:${entry.key}`, { type: "session", key: entry.key, groupId, isAgent: entry.isAgent })
      .opacity(this.drag?.active && this.drag.key === entry.key ? 0.45 : 1)
      .when(Boolean(target), el => target.after ? el.border_b(2).border_color(t.accent) : el.border_t(2).border_color(t.accent))
      .bg(entry.focused ? t.selected : t.chrome).hover(style => style.bg(t.hover)).cursor_pointer()
      .on_mouse_down("left", () => { if (!this.drag) this.suppressClick = false; })
      .on_click((_event, cx) => { if (!this.suppressClick) this.open(entry, cx); })
      .tooltip(`${entry.name} · ${entry.members.length} pane${entry.members.length === 1 ? "" : "s"}\n${entry.members.map(member => member.name).join("\n")}\n${entry.machine || "This Mac"} · ${entry.spaceName}`)
      .child(this.grip({ type: "session", key: entry.key, pane: entry.pane, name: entry.name, isAgent: entry.isAgent }))
      .child(entry.status === "working" ? svg("mods/workspace-chrome/spinner.svg").size(13).flex_none().text_color(t.working).spin(900)
        : div().w(13).flex_none().text_size(13).text_color(color).child(entry.status === "blocked" ? "!" : entry.isAgent ? "◇" : "›"))
      .child(v_flex().flex_1().min_w(0).gap(3)
        .child(div().truncate().text_size(12.5).text_color(entry.isAgent ? t.foreground : t.muted).when(unread, el => el.font_semibold()).child(entry.isAgent || standalone || !entry.repo ? entry.name : `${entry.name} · ${entry.repo.name}`))
        .when(entry.isAgent, el => el.child(h_flex().gap(5).items_center()
          .child(div().flex_none().text_size(10).text_color(color).child(this.status(entry, state)))
          .child(div().flex_1().min_w(0).truncate().text_size(10).text_color(t.dim)
            .child(`· ${entry.members.length} pane${entry.members.length === 1 ? "" : "s"} · ${standalone ? "" : `${entry.repo?.name || (entry.repoStatus === "pending" ? "Checking repo…" : entry.repoStatus === "unavailable" ? "Repo unavailable" : "No repo")} · `}${machineName(entry.machine)}`)))))
      .when(entry.isAgent, el => el.child(this.button(`unread-${entry.pane}`, unread ? "●" : "○", cx => {
        if (!this.current(entry)) return;
        this.revealEntry = entry.key;
        this.save(unread ? markRead(this.state(), entry) : markUnread(this.state(), entry), cx);
      }).w(23).px(0).text_color(unread ? t.accent : t.dim).tooltip(unread ? "Mark read" : "Mark unread")))
      .child(this.button(`session-menu-${entry.pane}`, "…", () => this.menu(entry)).w(22).px(0).tooltip("Rename tab, mark unread, or change placement"));
  }

  worktreeRow(section, state) {
    const t = theme(), selected = section.entries.some(entry => entry.focused);
    const unread = section.entries.filter(entry => isUnread(entry, state)).length;
    const blocked = section.entries.some(entry => entry.status === "blocked");
    const working = section.entries.some(entry => entry.status === "working");
    const color = blocked ? t.blocked : unread ? t.accent : working ? t.working : t.dim;
    const expanded = this.expandedWorktrees.has(section.id);
    const detail = [section.isMain ? section.branch : null, section.head ? `Detached ${section.head}` : null,
      section.mixed ? "Separate working files" : null, `${section.entries.length} tab${section.entries.length === 1 ? "" : "s"}`].filter(Boolean).join(" · ");
    return v_flex().flex_none().gap(2)
      .child(h_flex().id(`worktree-${section.id}`).h(50).pl(14).pr(8).gap(6).items_center().rounded(7)
        .bg(selected ? t.selected : t.chrome).hover(style => style.bg(t.hover)).cursor_pointer()
        .tooltip([section.name, section.root, ...(section.roots || []), section.branch, section.machine || "This Mac"].filter(Boolean).join("\n"))
        .on_click((_event, cx) => { if (!this.suppressClick) this.openWorktree(section, cx); })
        .on_mouse_down("left", () => { if (!this.drag) this.suppressClick = false; })
        .child(this.button(`expand-worktree-${section.id}`, expanded ? "▾" : "▸", cx => {
          expanded ? this.expandedWorktrees.delete(section.id) : this.expandedWorktrees.add(section.id); cx.notify();
        }).w(18).px(0).tooltip("Show this checkout's tabs"))
        .child(div().w(12).text_color(color).text_size(12).child(blocked ? "!" : unread ? "●" : working ? "◌" : "◇"))
        .child(v_flex().flex_1().min_w(0).gap(3)
          .child(div().truncate().text_size(12.5).text_color(selected ? t.foreground : t.muted).when(Boolean(unread), el => el.font_semibold()).child(section.mixed ? `${section.name} · ${section.entries[0].name}` : section.name))
          .child(div().truncate().text_size(10).text_color(t.dim).child(detail)))
        .child(div().flex_none().text_size(9).text_color(t.dim).child(machineName(section.machine)))
        .child(this.button(`rename-worktree-${section.id}`, "✎", () => this.rename(section.groupId, section.id))
          .w(22).h(22).px(0).tooltip("Rename worktree grouping"))
        .when(Boolean(unread), el => el.child(div().text_size(10).text_color(t.accent).child(`${unread} unread`))))
      .when(expanded, el => el.child(v_flex().pl(16).gap(2).children(section.entries.map(entry => this.row(entry, state, false, section.groupId)))));
  }

  sidebar(entries, state, groups, cx) {
    const t = theme();
    const focused = entries.find(entry => entry.focused)?.key ?? null;
    if (focused !== this.lastFocused) {
      this.lastFocused = focused;
      this.revealEntry = focused;
      const entry = entries.find(entry => entry.key === focused);
      if (entry && isUnread(entry, state) && !checking()) {
        state = markRead(state, entry);
        this.save(state, cx);
        groups = workGroups(entries, state);
      }
    }
    const active = entries.find(entry => entry.focused);
    if (active && state.selectedTabs[active.worktree.id] !== active.key && !checking()) {
      state = rememberWorktreeTab(state, active);
      this.save(state, cx);
    }
    this.liveTargets = new Set();
    const shown = this.onlyAttention ? groups.filter(group => group.unread || group.blocked) : groups;
    const direct = standaloneSessions(entries, state).filter(entry => !this.onlyAttention || entry.status === "blocked" || isUnread(entry, state));
    const showGeneral = direct.length > 0 || (this.drag?.active && this.drag.type === "session");
    const ordered = [...(showGeneral ? [{ entries: direct }] : []), ...shown];
    const placement = JSON.stringify([focused, groups.find(group => group.entries.some(entry => entry.key === focused))?.id]);
    if (this.focusedPlacement !== placement) {
      this.focusedPlacement = placement;
      this.revealEntry = focused;
    }
    if (this.revealEntry) {
      const index = ordered.findIndex(group => group.entries.some(entry => entry.key === this.revealEntry));
      if (index >= 0) this.groupScroll.scroll_to_item(index);
      this.revealEntry = null;
    }
    if (!checking()) setAgentOrder(ordered.flatMap(group => group.entries.flatMap(entry => entry.members).filter(entry => entry.isAgent).map(entry => entry.terminal)));
    const attention = entries.filter(entry => entry.status === "blocked" || isUnread(entry, state)).length;
    return v_flex().id("work-groups-sidebar").relative().size_full().min_h(0).bg(t.chrome).text_color(t.foreground)
      .track_focus(this.handle)
      .on_key_down((event, cx) => { if (event.key === "escape" && this.drag) { this.cancelDrag(cx); cx.stop_propagation(); } })
      .on_window_mouse_move((event, cx) => this.moveDrag(event, cx))
      .on_window_mouse_up("left", (event, cx) => this.finishDrag(event, cx))
      .child(v_flex().p(13).gap(7).flex_none()
        .child(h_flex().items_center().justify_between()
          .child(div().text_size(18).font_semibold().child("Work"))
          .child(this.button("new-work-group", "+", () => this.newGroup()).text_size(19).tooltip("New work group")))
        .child(div().text_size(11).text_color(t.dim).child("Repos → worktrees → tabs → panes"))
        .child(h_flex().gap(4)
          .child(this.button("all-work-groups", `All ${groups.length + standaloneSessions(entries, state).length}`, cx => { this.onlyAttention = false; this.groupScroll.scroll_to_item(0); cx.notify(); }, !this.onlyAttention))
          .child(this.button("attention-work-groups", `Needs you ${attention}`, cx => { this.onlyAttention = true; this.groupScroll.scroll_to_item(0); cx.notify(); }, this.onlyAttention))))
      .child(v_flex().id("work-groups-list").flex_1().min_h(0).px(7).gap(8).overflow_y_scrollbar().track_scroll(this.groupScroll)
        .on_window_mouse_move(event => { this.listBounds = event.bounds; })
        .on_scroll_wheel((_event, cx) => { if (this.drag) { this.dropBounds.clear(); this.dropTarget = null; cx.notify(); } })
        .when(showGeneral, el => el.child(this.dropZone(v_flex().id("general-sessions").flex_none().p(5).gap(3).rounded(9).border_1().border_color(this.dropTarget?.type === "group" && this.dropTarget.id === generalSectionId ? t.accent : t.border).bg(t.surface), generalSectionId, { type: "group", id: generalSectionId, general: true })
          .child(h_flex().px(8).py(3).gap(6).items_center()
            .child(div().flex_1().min_w(0).truncate().text_size(10).font_semibold().text_color(t.muted).child(generalSectionName(state).toUpperCase()))
            .child(this.renameButton(generalSectionId)))
          .when(direct.length === 0, el => el.child(div().p(9).text_size(11).text_color(t.muted).child("Drop here for a standalone tab")))
          .children(direct.map((entry, index) => this.row(entry, state, true)
            .when(!entry.focused, row => row.bg(t.surface))
            .when(index > 0 && !(this.dropTarget?.type === "session" && this.dropTarget.key === entry.key), row => row.border_t(1).border_color(t.border))))))
        .children(shown.map(group => {
          const collapsed = this.folded.has(group.id);
          const sections = worktreeGroups(group, state);
          const nested = group.kind === "repo" || group.entries.some(entry => entry.worktree.root || entry.worktree.mixed);
          const selected = group.entries.some(entry => entry.focused);
          const target = this.dropTarget?.type === "group" && this.dropTarget.id === group.id ? this.dropTarget : null;
          return this.dropZone(v_flex().flex_none().gap(2), `group:${group.id}`, { type: "group", id: group.id })
            .opacity(this.drag?.active && this.drag.type === "group" && this.drag.id === group.id ? 0.45 : 1)
            .when(Boolean(target) && this.drag?.type === "group", el => target.after ? el.border_b(2).border_color(t.accent) : el.border_t(2).border_color(t.accent))
            .child(h_flex().id(`work-group-${group.id}`).h(30).px(6).gap(6).items_center().cursor_pointer().rounded(6).hover(style => style.bg(t.hover))
              .when(Boolean(target) && this.drag?.type === "session", el => el.bg(t.selected))
              .on_mouse_down("left", () => { if (!this.drag) this.suppressClick = false; })
              .on_click((_event, cx) => { if (this.suppressClick) return; collapsed ? this.folded.delete(group.id) : this.folded.add(group.id); cx.notify(); })
              .child(this.grip({ type: "group", id: group.id, name: group.name }))
              .child(div().w(10).text_size(10).text_color(t.dim).child(collapsed ? "▸" : "▾"))
              .child(div().flex_1().min_w(0).truncate().text_size(12).font_semibold().text_color(selected ? t.accent : t.foreground).child(group.name))
              .child(div().flex_none().text_size(9).text_color(t.dim).child(group.kind === "repo" ? "REPO" : "WORK"))
              .when(Boolean(group.unread), el => el.child(div().px(5).rounded(5).bg(t.selected).text_color(t.accent).text_size(10).child(`${group.unread} unread`)))
              .child(div().text_size(10).text_color(t.dim).child(nested ? `${sections.length} checkout${sections.length === 1 ? "" : "s"}` : `${group.entries.length} tab${group.entries.length === 1 ? "" : "s"}`))
              .child(this.renameButton(group.id)))
            .when(!collapsed, el => el.children(nested
              ? sections.map(section => this.worktreeRow(section, state))
              : group.entries.map(entry => this.row(entry, state, false, group.id)))
              .when(group.entries.length === 0, el => el.child(div().px(22).py(8).text_size(11).text_color(t.dim).whitespace_normal().child("Use … on a tab to add it here."))));
        }))
        .when(ordered.length === 0, el => el.child(div().p(12).text_size(12).text_color(t.muted).child("Nothing needs your attention."))))
      .child(v_flex().p(11).gap(4).border_t(1).border_color(t.border).flex_none()
        .child(h_flex().gap(5).items_center()
          .child(div().px(5).py(2).rounded(4).bg(t.selected).text_color(t.accent).text_size(9).child("PREVIEW"))
          .child(div().text_size(10).text_color(t.dim).child(this.drag?.active ? "Drop to move · Scroll to reach more · Esc cancels" : "Tabs keep their original panes and splits")))
        .child(h_flex().justify_between()
          .child(this.button("original-spaces", "Spaces & machines", () => openOverlay({ mod: "spaces", kind: "dialog", width: 430, height: 580 })))
          .child(this.button("exit-work-groups", "Exit preview", () => run("layout.switch", { name: "taskwarrior-terminals" })))))
      .when(Boolean(this.drag?.active), el => el.child(this.dragPreview()));
  }

  render(cx) {
    const entries = this.entries(), state = this.state(), groups = workGroups(entries, state);
    if (["new", "rename", "rename-worktree"].includes(props()?.mode)) return this.groupDialog();
    if (props()?.mode === "assign") return this.assignMenu(entries, state, groups);
    if (props()?.mode === "jump") return this.quickJump();
    if (props()?.mode === "header") return this.header(entries, state, groups);
    return this.sidebar(entries, state, groups, cx);
  }

  close() {
    this.isClosed = true;
    this.input?.release();
  }
}
