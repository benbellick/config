import { View, div, svg } from "gpui-kit";
import { h_flex, v_flex, Input, InputState, ScrollHandle } from "gpui-base";
import { agents, checking, closeOverlay, exec, layout, nextCommand, notify, openOverlay, panes, props, run, setAgentOrder, setShared, settings, shared, spaces, terminals, theme } from "herdr";
import { assignGroup, createGroup, generalSectionId, generalSectionName, isStandalone, isUnread, markRead, markUnread, moveSession, readState, renameGroup, reorderGroup, resetPlacement, sessionEntries, standaloneSessions, storageKey, workGroups } from "./model.js";
import { lookupRepository, repositoryCacheKey, repositoryLocation } from "./repos.js";
import { dragTarget, updateDrag } from "./drag.js";

const machineName = machine => machine ? machine.replace(/^workspace-/, "") : "Mac";
const findNode = (node, id) => node?.id === id ? node : (node?.children || []).map(child => findNode(child, id)).find(Boolean);

export default class WorkGroups extends View {
  init(_props, cx) {
    this.folded = new Set();
    this.dropBounds = new Map();
    this.liveTargets = new Set();
    this.handle = cx.focus_handle();
    this.onlyAttention = false;
    this.lastFocused = this.entries().find(entry => entry.focused)?.key ?? null;
    this.revealEntry = this.lastFocused;
    this.tabScroll = ScrollHandle.new();
    this.groupScroll = ScrollHandle.new();
    if (props()?.mode === "new" || props()?.mode === "rename") {
      const state = this.state();
      const group = workGroups(this.entries(), state).find(group => group.id === props().groupId);
      const value = props().mode === "rename" ? (props().groupId === generalSectionId ? generalSectionName(state) : group?.name || "") : "";
      this.input = InputState.new({ value, placeholder: "e.g. Postgres compatibility" });
      this.input.on("change", (_event, cx) => { this.error = ""; cx.notify(); });
      if (!checking()) this.input.focus();
    }
    if (!checking() && !props()?.mode) {
      this.refreshRepositories(cx);
      cx.timer.every(2000, cx => this.refreshRepositories(cx));
      cx.spawn(async cx => {
        for (;;) {
          const command = await nextCommand();
          if (command === "new-group") this.newGroup();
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

  entries() {
    return sessionEntries(spaces(), panes(), agents(), terminals(), shared(repositoryCacheKey) || {});
  }

  refreshRepositories(cx) {
    if (this.checkingRepositories || this.isClosed) return;
    const now = Date.now(), cache = shared(repositoryCacheKey) || {};
    const locations = new Map(this.entries().filter(entry => entry.cwd).map(entry => [repositoryLocation(entry), entry]));
    const due = [...locations].filter(([key]) => !Number.isFinite(cache[key]?.at) || now - cache[key].at > (cache[key].error ? 10000 : 60000));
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
    const current = this.entries().find(candidate => candidate.key === entry.key && candidate.pane === entry.pane);
    if (!current) notify({ title: "This session changed", body: "Choose it again from the updated list." });
    return current;
  }

  open(entry, cx) {
    if (!this.current(entry)) return;
    this.lastFocused = entry.key;
    this.save(markRead(this.state(), entry), cx);
    run("pane.focus", { pane: entry.pane });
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
    this.drag = { ...source, start: event.position, position: event.position, active: false };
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
        const entry = entries.find(entry => entry.key === source.key && entry.pane === source.pane);
        if (!entry) throw new Error("This session changed. Try dragging again.");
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
    openOverlay({ mod: "work-groups", kind: "dialog", width: 420, height: 225, props: { mode: "new", entryKey: entry?.key } });
  }

  rename(groupId) {
    openOverlay({ mod: "work-groups", kind: "dialog", width: 420, height: 225, props: { mode: "rename", groupId } });
  }

  renameButton(groupId) {
    return this.button(`rename-${groupId}`, "✎", () => this.rename(groupId)).w(22).h(22).px(0).tooltip("Rename grouping");
  }

  menu(entry) {
    openOverlay({ mod: "work-groups", kind: "popup", width: 310, height: 450, props: { mode: "assign", entryKey: entry.key, pane: entry.pane } });
  }

  assignMenu(entries, state, groups) {
    const t = theme();
    const entry = entries.find(candidate => candidate.key === props().entryKey && candidate.pane === props().pane);
    if (!entry) return div().p(14).text_color(t.muted).child("This session is no longer available.");
    const place = (next, cx) => {
      if (!this.current(entry)) return;
      this.save(next, cx);
      closeOverlay(props().overlay);
    };
    const assign = (groupId, cx) => place(assignGroup(this.state(), entry, groupId), cx);
    return v_flex().size_full().min_h(0).p(8).gap(5).bg(t.popover)
      .child(div().px(8).pt(5).text_size(12).font_semibold().text_color(t.foreground).truncate().child(entry.name))
      .child(div().px(8).pb(5).text_size(11).text_color(t.dim).child("Choose placement · leaves the session running"))
      .child(this.button("standalone-session", `${isStandalone(entry, state) ? "✓ " : ""}Show at top level`, cx => assign(null, cx)).justify_start())
      .child(v_flex().id("group-options").flex_1().min_h(0).overflow_y_scrollbar().gap(2)
        .children(groups.map(group => this.button(`assign-${group.id}`, `${group.entries.some(member => member.key === entry.key) ? "✓ " : ""}${group.name}`, cx => assign(group.id, cx)).justify_start()))
        .child(this.button("use-repo-group", `Use ${entry.repo ? "repo" : "default"} group · ${state.names?.[entry.defaultGroup] || entry.defaultGroupName}`, cx => assign(entry.defaultGroup, cx)).justify_start())
        .child(this.button("restore-original-group", "Reset placement", cx => place(resetPlacement(this.state(), entry), cx)).justify_start()))
      .child(this.button("assign-new-group", "+ New work group…", () => { closeOverlay(props().overlay); this.newGroup(entry); }).justify_start());
  }

  groupDialog() {
    const t = theme();
    const isRenaming = props().mode === "rename";
    return v_flex().size_full().p(18).gap(12).bg(t.surface).text_color(t.foreground)
      .child(div().text_size(17).font_semibold().child(isRenaming ? "Rename grouping" : "New work group"))
      .child(div().text_size(12).text_color(t.muted).child(isRenaming ? "Changes this preview's label. Sessions stay in place." : "Group sessions across machines. Nothing is moved."))
      .child(Input.new(this.input).w_full().h(34).px(8).rounded(6).border_1().border_color(t.input).bg(t.background).text_size(13))
      .child(div().flex_1().text_size(11).text_color(t.blocked).child(this.error || ""))
      .child(h_flex().gap(6).justify_end()
        .child(this.button("cancel-group", "Cancel", () => closeOverlay(props().overlay)))
        .child(this.button(isRenaming ? "save-group-name" : "create-group", isRenaming ? "Save name" : "Create group", cx => {
          try {
            const entries = this.entries(), state = this.state();
            let next;
            if (isRenaming) next = renameGroup(state, entries, props().groupId, this.input.value());
            else {
              const id = `custom:${Date.now().toString(36)}-${Math.random().toString(36).slice(2, 8)}`;
              next = createGroup(state, entries, this.input.value(), id);
              const entry = entries.find(candidate => candidate.key === props().entryKey);
              if (props().entryKey && !entry) throw new Error("The session changed. Create the group from its updated menu.");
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
    const selected = group?.entries.findIndex(entry => entry.key === active?.key) ?? -1;
    const selection = JSON.stringify([group?.id, active?.key, selected]);
    if (this.selected !== selection) {
      this.selected = selection;
      if (selected >= 0) this.tabScroll.scroll_to_item(selected);
    }
    return h_flex().size_full().px(10).gap(8).min_w(0).items_center().bg(t.chrome).border_b(1).border_color(t.border)
      .child(div().max_w(group ? 150 : 300).truncate().font_semibold().text_size(12).text_color(t.foreground).child(group?.name || active?.name || "Work"))
      .child(h_flex().id("work-group-tabs").flex_1().min_w(0).h_full().gap(4).items_center().overflow_x_scrollbar().track_scroll(this.tabScroll)
        .children((group?.entries || []).map(entry => this.button(`group-tab-${entry.pane}`, div().max_w(135).truncate().child(entry.name), cx => this.open(entry, cx), entry.key === active?.key)
          .max_w(220).tooltip(`${entry.name}\n${entry.repo?.id || entry.cwd || "No repo"}\n${entry.machine || "This Mac"} · ${entry.spaceName}`)
          .when(isUnread(entry, state), el => el.child(div().size(5).rounded(3).bg(t.accent)))
          .child(div().flex_none().text_size(9).text_color(t.dim).child(machineName(entry.machine))))))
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
      .tooltip(`${entry.name}\n${entry.repo?.id || entry.cwd || "No repo"}\n${entry.machine || "This Mac"} · ${entry.spaceName}\n${entry.terminal || entry.pane}`)
      .child(this.grip({ type: "session", key: entry.key, pane: entry.pane, name: entry.name, isAgent: entry.isAgent }))
      .child(entry.status === "working" ? svg("mods/workspace-chrome/spinner.svg").size(13).flex_none().text_color(t.working).spin(900)
        : div().w(13).flex_none().text_size(13).text_color(color).child(entry.status === "blocked" ? "!" : entry.isAgent ? "◇" : "›"))
      .child(v_flex().flex_1().min_w(0).gap(3)
        .child(div().truncate().text_size(12.5).text_color(entry.isAgent ? t.foreground : t.muted).when(unread, el => el.font_semibold()).child(entry.isAgent || standalone || !entry.repo ? entry.name : `${entry.name} · ${entry.repo.name}`))
        .when(entry.isAgent, el => el.child(h_flex().gap(5).items_center()
          .child(div().flex_none().text_size(10).text_color(color).child(this.status(entry, state)))
          .child(div().flex_1().min_w(0).truncate().text_size(10).text_color(t.dim)
            .child(`· ${standalone ? "" : `${entry.repo?.name || (entry.repoStatus === "pending" ? "Checking repo…" : entry.repoStatus === "unavailable" ? "Repo unavailable" : "No repo")} · `}${machineName(entry.machine)}`)))))
      .when(entry.isAgent, el => el.child(this.button(`unread-${entry.pane}`, unread ? "●" : "○", cx => {
        if (!this.current(entry)) return;
        this.revealEntry = entry.key;
        this.save(unread ? markRead(this.state(), entry) : markUnread(this.state(), entry), cx);
      }).w(23).px(0).text_color(unread ? t.accent : t.dim).tooltip(unread ? "Mark read" : "Mark unread")))
      .child(this.button(`session-menu-${entry.pane}`, "…", () => this.menu(entry)).w(22).px(0).tooltip("Move to a work group"));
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
    if (!checking()) setAgentOrder(ordered.flatMap(group => group.entries.filter(entry => entry.isAgent).map(entry => entry.terminal)));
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
        .child(div().text_size(11).text_color(t.dim).child("General sessions, repos, and larger efforts"))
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
          .when(direct.length === 0, el => el.child(div().p(9).text_size(11).text_color(t.muted).child("Drop here for a standalone session")))
          .children(direct.map((entry, index) => this.row(entry, state, true)
            .when(!entry.focused, row => row.bg(t.surface))
            .when(index > 0 && !(this.dropTarget?.type === "session" && this.dropTarget.key === entry.key), row => row.border_t(1).border_color(t.border))))))
        .children(shown.map(group => {
          const collapsed = this.folded.has(group.id);
          const agents = group.entries.filter(entry => entry.isAgent), tools = group.entries.filter(entry => !entry.isAgent);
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
              .child(div().text_size(10).text_color(t.dim).child(String(group.entries.length)))
              .child(this.renameButton(group.id)))
            .when(!collapsed, el => el.children(agents.map(entry => this.row(entry, state, false, group.id)))
              .when(tools.length > 0 && agents.length > 0, el => el.child(div().pl(30).pt(4).text_size(10).text_color(t.dim).child("Tools & terminals")))
              .children(tools.map(entry => this.row(entry, state, false, group.id)))
              .when(group.entries.length === 0, el => el.child(div().px(22).py(8).text_size(11).text_color(t.dim).whitespace_normal().child("Use … on a session to add it here."))));
        }))
        .when(ordered.length === 0, el => el.child(div().p(12).text_size(12).text_color(t.muted).child("Nothing needs your attention."))))
      .child(v_flex().p(11).gap(4).border_t(1).border_color(t.border).flex_none()
        .child(h_flex().gap(5).items_center()
          .child(div().px(5).py(2).rounded(4).bg(t.selected).text_color(t.accent).text_size(9).child("PREVIEW"))
          .child(div().text_size(10).text_color(t.dim).child(this.drag?.active ? "Drop to move · Scroll to reach more · Esc cancels" : "Spaces and sessions stay unchanged")))
        .child(h_flex().justify_between()
          .child(this.button("original-spaces", "Spaces & machines", () => openOverlay({ mod: "spaces", kind: "dialog", width: 430, height: 580 })))
          .child(this.button("exit-work-groups", "Exit preview", () => run("layout.switch", { name: "taskwarrior-terminals" })))))
      .when(Boolean(this.drag?.active), el => el.child(this.dragPreview()));
  }

  render(cx) {
    const entries = this.entries(), state = this.state(), groups = workGroups(entries, state);
    if (props()?.mode === "new" || props()?.mode === "rename") return this.groupDialog();
    if (props()?.mode === "assign") return this.assignMenu(entries, state, groups);
    if (props()?.mode === "header") return this.header(entries, state, groups);
    return this.sidebar(entries, state, groups, cx);
  }

  close() {
    this.isClosed = true;
    this.input?.release();
  }
}
