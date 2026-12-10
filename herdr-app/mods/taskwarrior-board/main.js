import { View, div } from "gpui-kit";
import { v_flex, h_flex, InputState, Input, TextareaState, Textarea, Select, Popup, ScrollHandle } from "gpui-base";
import { exec, checking, theme, settings, window as appWindow, nextCommand, appHome, terminals, spaces, run, pickFiles } from "herdr";
import { hasUnknownStage, visibleTasks, createTaskwarrior } from "./taskwarrior.js";
import { linkedSessionState, terminalSession, findSessionTerminal, sameSession, createSessionOpener } from "./sessions.js";
import { priorityName, taskDate, taskSections, taskStatus } from "./list.js";
import { linkedPullRequestState } from "./pull-requests.js";

const listColumns = [
  { key: "description", title: "Task", direction: "asc" },
  { key: "priority", title: "Priority", width: 90, direction: "desc" },
  { key: "status", title: "Status", width: 116, direction: "asc" },
  { key: "project", title: "Project", width: 120, direction: "asc" },
  { key: "due", title: "Due", width: 100, direction: "asc" },
  { key: "urgency", title: "Urgency", width: 80, direction: "desc" },
];

export default class TaskwarriorBoard extends View {
  init(_props, cx) {
    this.api = createTaskwarrior(exec);
    this.openLinkedSession = createSessionOpener({ exec, run, getTerminals: terminals, getSpaces: spaces, readSession: file => this.readSession(file) });
    this.tasks = [];
    this.board = "";
    this.query = "";
    this.error = "";
    this.loading = false;
    this.saving = false;
    this.loaded = false;
    this.editor = null;
    this.sort = { key: "urgency", direction: "desc" };
    this.showDone = false;
    this.search = InputState.new({ placeholder: "Search tasks, projects, tags…" });
    this.search.on("change", (_event, cx) => { this.query = this.search.value(); cx.notify(); });
    if (checking()) return;
    this.refresh(cx);
    cx.spawn(async cx => {
      for (;;) {
        const command = await nextCommand();
        if (command === "new") this.edit(null, cx);
        if (command === "refresh") this.refresh(cx);
        if (command === "close-editor" && !this.saving) { this.closeEditor(); cx.notify(); }
      }
    });
    cx.timer.every(10000, cx => {
      if (appWindow()?.visible && !this.saving) this.refresh(cx);
    });
  }

  refresh(cx) {
    if (this.loading || this.saving) return;
    this.loading = true;
    cx.spawn(async cx => {
      try {
        this.tasks = await this.api.list();
        this.loaded = true;
        this.error = "";
        this.updated = new Date().toLocaleTimeString();
      } catch (error) {
        this.error = `Could not refresh tasks. ${error.message}`;
      } finally {
        this.loading = false;
        cx.notify();
      }
    });
  }

  closeEditor() {
    if (!this.editor) return;
    for (const input of Object.values(this.editor.inputs)) input.release();
    this.editor.projectFocus.release();
    this.editor.projectListFocus.release();
    this.editor.projectScroll.release();
    this.editor = null;
  }

  edit(task, cx, editing = !task) {
    if (this.saving) return;
    this.closeEditor();
    const values = task ?? { description: "", project: "", kanban: this.board, notes: "" };
    const inputs = {};
    for (const field of ["description", "project", "newProject", "kanban", "notes", "sessionName"]) {
      const State = field === "notes" ? TextareaState : InputState;
      inputs[field] = State.new({ value: values[field] ?? "" });
    }
    this.editor = { uuid: task?.uuid ?? null, original: { ...values }, inputs, priority: values.priority ?? "", editing,
      projectOpen: false, addingProject: false, projectIndex: 0,
      projectFocus: cx.focus_handle(), projectListFocus: cx.focus_handle(), projectScroll: ScrollHandle.new() };
    if (editing) inputs.description.focus();
    cx.notify();
  }

  sortBy(column, cx) {
    this.sort = { key: column.key, direction: this.sort.key === column.key
      ? (this.sort.direction === "asc" ? "desc" : "asc") : column.direction };
    cx.notify();
  }

  setStatus(task, stage, cx) {
    this.mutate(cx, () => this.api.setStatus(task.uuid, stage));
  }

  setCompleted(task, cx) {
    this.mutate(cx, () => this.api.setCompleted(task.uuid, task.status !== "completed"));
  }

  mutate(cx, operation, closeOnSuccess = false) {
    if (this.saving || this.loading) return;
    this.saving = true;
    this.error = "";
    cx.notify();
    cx.spawn(async cx => {
      let changed = false;
      try {
        await operation();
        changed = true;
        if (closeOnSuccess) this.closeEditor();
        this.tasks = await this.api.list();
        this.updated = new Date().toLocaleTimeString();
      } catch (error) {
        this.error = changed ? `Task saved, but refresh failed. ${error.message}` : `Task was not saved. ${error.message}`;
      } finally {
        this.saving = false;
        cx.notify();
      }
    });
  }

  save(cx) {
    const editor = this.editor;
    if (!editor?.editing) return;
    const fields = Object.fromEntries(Object.entries(editor.inputs).map(([name, input]) => [name, input.value()]));
    fields.priority = editor.priority;
    if (editor.addingProject) {
      fields.project = fields.newProject.trim();
      if (!fields.project) {
        this.error = "Enter a new project name, or choose an existing project or No project.";
        cx.notify();
        return;
      }
    }
    delete fields.newProject;
    this.mutate(cx, () => this.api.save(editor.uuid, fields, editor.original), true);
  }

  async readSession(file) {
    const result = await exec("node", [`${appHome()}/mods/taskwarrior-board/read-session.mjs`, file], { timeout: 5000 });
    if (result.code !== 0) throw new Error(result.stderr.trim() || "Could not read the saved Pi session.");
    return JSON.parse(result.stdout);
  }

  linkSession(cx, session) {
    if (!this.editor?.editing) return;
    const uuid = this.editor.uuid;
    const { terminal, pid, ...reference } = session;
    reference.name = this.editor.inputs.sessionName.value().trim() || reference.name;
    this.mutate(cx, () => this.api.linkSession(uuid, reference));
  }

  linkSavedSession(cx) {
    if (this.saving || this.loading || !this.editor?.editing) return;
    const editor = this.editor;
    this.saving = true;
    cx.notify();
    cx.spawn(async cx => {
      try {
        const files = await pickFiles({ prompt: "Link Pi session", multiple: false });
        if (!files?.length) return;
        const session = await this.readSession(files[0]);
        session.name = editor.inputs.sessionName.value().trim() || session.name;
        await this.api.linkSession(editor.uuid, session);
        this.tasks = await this.api.list();
        this.error = "";
      } catch (error) {
        this.error = `Could not link the session. ${error.message}`;
      } finally {
        this.saving = false;
        cx.notify();
      }
    });
  }

  openSession(cx, session) {
    if (this.openingSession) return;
    this.openingSession = true;
    cx.notify();
    cx.spawn(async cx => {
      try {
        await this.openLinkedSession(session);
        this.error = "";
      } catch (error) {
        this.error = `Could not open the session. ${error.message}`;
      } finally {
        this.openingSession = false;
        cx.notify();
      }
    });
  }

  renderSessions(task, field, busy) {
    const t = theme();
    const { sessions, error } = linkedSessionState(task);
    const liveTerminals = terminals();
    const canEdit = this.editor.editing;
    const available = liveTerminals.map(terminalSession).filter(Boolean)
      .filter(session => !sessions.some(link => sameSession(link, session)));
    return v_flex().gap(10)
      .child(div().text_size(14).font_semibold().child("Sessions"))
      .child(div().text_size(11).text_color(t.muted).child(canEdit ? "Links save separately from task edits. Unlink keeps the conversation." : "Linked Pi conversations."))
      .when(Boolean(error), el => el.child(div().text_size(11).text_color(t.blocked).child(error)))
      .children(sessions.map(session => {
        const running = Boolean(findSessionTerminal(session, liveTerminals));
        return v_flex().id(`session-${session.id}`).gap(6).p(10).rounded(6).border_1().border_color(t.border)
          .child(div().text_size(12).font_medium().child(session.name))
          .child(div().text_size(10).text_color(t.dim).child(`Pi · ${session.id.slice(0, 8)} · ${running ? "Running" : "Saved"}`))
          .child(h_flex().gap(6)
            .child(this.button(`open-session-${session.id}`, running ? "Open" : "Resume", cx => this.openSession(cx, session), true, busy))
            .when(canEdit, el => el.child(this.button(`unlink-session-${session.id}`, "Unlink", cx => this.mutate(cx, () => this.api.unlinkSession(task.uuid, session)), false, busy))));
      }))
      .when(!error && !sessions.length, el => el.child(div().text_size(11).text_color(t.dim).child("No linked sessions.")))
      .when(!error && canEdit, el => el
        .child(field("sessionName", "Session label · optional"))
        .children(available.map(session => this.button(`link-session-${session.terminal}`, `Link ${session.name} · ${session.terminal}`,
          cx => this.linkSession(cx, session), false, busy)))
        .when(!available.length, el => el.child(div().text_size(11).text_color(t.muted).child("No unlinked Pi sessions detected. Run /reload in an existing Herdr Pi terminal to enable tracking.")))
        .child(this.button("link-saved-session", "Link saved Pi session…", cx => this.linkSavedSession(cx), false, busy)));
  }

  renderPullRequests(task) {
    const t = theme();
    const { prs, error } = linkedPullRequestState(task);
    return v_flex().id("task-prs").gap(8)
      .child(div().text_size(12).font_semibold().child("PRs"))
      .when(Boolean(error), el => el.child(div().text_size(11).text_color(t.blocked).child(error)))
      .when(!error && !prs.length, el => el.child(div().text_size(11).text_color(t.dim).child("No linked PRs.")))
      .children(prs.map((pr, index) => v_flex().id(`task-pr-${index}`).gap(6).p(10).rounded(6).border_1().border_color(t.border)
        .child(div().text_size(12).font_medium().child(pr.title))
        .child(div().text_size(10).text_color(t.dim).truncate().child(pr.url))
        .child(h_flex().gap(6)
          .child(this.button(`open-task-pr-${index}`, "Open", cx => cx.open_url(pr.url), true))
          .child(this.button(`copy-task-pr-${index}`, "Copy", cx => cx.write_to_clipboard(pr.url))))));
  }

  button(id, title, action, selected = false, disabled = false) {
    const t = theme();
    return h_flex().id(id).h(30).flex_none().px(10).items_center().rounded(6)
      .border_1().border_color(selected ? t.accent : t.border)
      .bg(selected ? t.selected : t.raised).text_color(t.foreground).text_size(12)
      .opacity(disabled ? 0.45 : 1).cursor_pointer()
      .hover(style => style.bg(disabled ? t.raised : t.hover))
      .on_click((_event, cx) => { if (!disabled) action(cx); }).child(title);
  }

  copyTaskId(uuid, cx) {
    cx.write_to_clipboard(uuid);
    const copied = { uuid };
    this.copiedTask = copied;
    cx.notify();
    cx.timer.after(1500, cx => {
      if (this.copiedTask === copied) {
        this.copiedTask = null;
        cx.notify();
      }
    });
  }

  completionControl(task, prefix = "complete-task") {
    const t = theme(), done = task.status === "completed";
    const reason = task.status === "waiting" ? "Change the wait date in Taskwarrior first"
      : !done && task.recur ? "Complete recurring tasks in Taskwarrior" : "";
    const disabled = Boolean(reason || this.saving || this.loading);
    return h_flex().id(`${prefix}-${task.uuid}`).w(30).h(40).flex_none().items_center().justify_center().cursor_pointer()
      .opacity(disabled ? 0.4 : 1).tooltip(reason || (done ? "Reopen task" : "Mark done"))
      .on_mouse_down("left", (_event, cx) => cx.stop_propagation())
      .on_click((_event, cx) => { cx.stop_propagation(); if (!disabled) this.setCompleted(task, cx); })
      .child(div().w(18).h(18).rounded(4).border_1().border_color(done ? t.accent : t.border)
        .bg(done ? t.selected : t.background).text_color(t.accent).text_size(12).text_center().child(done ? "✓" : ""));
  }

  row(task) {
    const t = theme(), done = task.status === "completed";
    const sessionCount = linkedSessionState(task).sessions.length, prCount = linkedPullRequestState(task).prs.length;
    const labels = [task.kanban, ...(task.tags || []).map(tag => `#${tag}`), sessionCount && `${sessionCount} session${sessionCount === 1 ? "" : "s"}`, prCount && `${prCount} PR${prCount === 1 ? "" : "s"}`, (task.notes || task.annotations?.length) && "notes"].filter(Boolean);
    const due = taskDate(task.due);
    const dueText = due?.toLocaleDateString(undefined, { month: "short", day: "numeric", ...(due.getFullYear() !== new Date().getFullYear() ? { year: "numeric" } : {}) }) || "—";
    return h_flex().id(`task-${task.uuid}`).w_full().h(68).flex_none().px(10).gap(12).items_center()
      .border_b(1).border_color(t.border).bg(this.editor?.uuid === task.uuid ? t.selected : t.background)
      .cursor_pointer().hover(style => style.bg(t.hover))
      .on_click((_event, cx) => this.edit(task, cx))
      .child(this.completionControl(task))
      .child(v_flex().flex_1().min_w(0).gap(5)
        .child(div().truncate().tooltip(task.description).text_size(13).font_medium().text_color(done ? t.muted : t.foreground).child(task.description))
        .child(h_flex().gap(8).items_center().text_size(10).text_color(t.dim)
          .child(div().id(`copy-task-id-${task.uuid}`).flex_none().cursor_pointer().tooltip("Copy full task UUID")
            .hover(style => style.text_color(t.accent))
            .on_mouse_down("left", (_event, cx) => cx.stop_propagation())
            .on_click((_event, cx) => { cx.stop_propagation(); this.copyTaskId(task.uuid, cx); })
            .child(this.copiedTask?.uuid === task.uuid ? "Copied!" : task.uuid.slice(0, 8)))
          .child(div().flex_1().min_w(0).truncate().child(labels.join(" · ")))))
      .child(div().w(90).flex_none().truncate().text_size(12).text_color(task.priority === "H" ? t.blocked : t.muted).child(priorityName(task.priority)))
      .child(div().w(116).flex_none().truncate().tooltip(taskStatus(task)).text_size(12).text_color(!done && task.stage === "doing" ? t.accent : t.muted).child(taskStatus(task)))
      .child(div().w(120).flex_none().truncate().tooltip(task.project || "No project").text_size(12).text_color(t.muted).child(task.project || "—"))
      .child(div().w(100).flex_none().truncate().tooltip(due?.toLocaleString() || "No due date").text_size(12).text_color(!done && due && due < new Date() ? t.blocked : t.muted).child(dueText))
      .child(div().w(80).flex_none().text_size(12).text_color(t.dim).child(task.urgency != null && Number.isFinite(Number(task.urgency)) ? Number(task.urgency).toFixed(1) : "—"));
  }

  renderTaskList(tasks) {
    const t = theme(), { active, done } = taskSections(tasks, this.sort.key, this.sort.direction);
    return v_flex().id("task-list").flex_1().min_w(0).h_full().rounded(8).border_1().border_color(t.border).bg(t.background).overflow_x_scrollbar()
      .on_size_change((size, cx) => { if (this.listWidth !== size.width) { this.listWidth = size.width; cx.notify(); } })
      .child(v_flex().id("task-list-table").w(Math.max(900, (this.listWidth ?? 0) / settings().zoom - 2)).h_full().min_h(0)
        .child(h_flex().id("task-list-headers").h(40).flex_none().px(10).gap(12).items_center().bg(t.surface).border_b(1).border_color(t.border)
          .child(div().w(30).flex_none())
          .children(listColumns.map(column => h_flex().id(`sort-${column.key}`).h(36).items_center().text_size(11).font_medium().cursor_pointer()
            .when(Boolean(column.width), el => el.w(column.width).flex_none())
            .when(!column.width, el => el.flex_1().min_w(0))
            .text_color(this.sort.key === column.key ? t.accent : t.muted)
            .tooltip(column.key === "urgency" ? "Taskwarrior score, including priority and due dates" : `Sort by ${column.title.toLowerCase()}`)
            .on_click((_event, cx) => this.sortBy(column, cx))
            .child(`${column.title}${this.sort.key === column.key ? (this.sort.direction === "asc" ? " ↑" : " ↓") : " ↕"}`))))
        .child(v_flex().id("task-list-rows").flex_1().min_h(0).overflow_y_scrollbar()
          .children(active.map(task => this.row(task)))
          .when(active.length === 0, el => el.child(div().p(22).text_size(12).text_color(t.muted).child(this.loaded ? "No open tasks match these filters." : "Loading tasks…")))
          .child(h_flex().id("toggle-done").h(44).flex_none().px(20).items_center().gap(8).bg(t.surface).cursor_pointer()
            .on_click((_event, cx) => { this.showDone = !this.showDone; cx.notify(); })
            .child(div().text_size(12).text_color(t.muted).child(`${this.showDone ? "▾" : "▸"} Done · ${done.length}`)))
          .when(this.showDone, el => el.children(done.map(task => this.row(task)))
            .when(done.length === 0, el => el.child(div().p(20).text_size(12).text_color(t.dim).child("No completed tasks match these filters."))))));
  }

  renderStatus(task, busy) {
    const t = theme();
    return v_flex().id("task-status-controls").gap(8)
      .child(div().text_size(11).text_color(t.muted).child(`Status · ${taskStatus(task)}`))
      .child(h_flex().gap(6).children([["todo", "Todo"], ["doing", "In progress"], ["review", "In review"]].map(([stage, name]) =>
        this.button(`status-${stage}`, name, cx => this.setStatus(task, stage, cx), task.status === "pending" && (task.stage || "todo") === stage, busy || task.status === "waiting"))))
      .child(h_flex().gap(6).items_center().child(this.completionControl(task, "detail-complete-task"))
        .child(div().text_size(12).text_color(t.muted).child(task.status === "completed" ? "Completed · uncheck to reopen" : "Mark done")))
      .when(hasUnknownStage(task), el => el.child(div().text_size(11).text_color(t.muted).whitespace_normal().child(`Custom status “${task.stage}” is retained until you choose a new status.`)));
  }

  priorityEditor(busy) {
    const t = theme();
    return v_flex().gap(6)
      .child(div().text_size(11).text_color(t.muted).child("Priority"))
      .child(h_flex().gap(6).children(["", "L", "M", "H"].map(priority => this.button(`priority-${priority || "none"}`, priority ? priorityName(priority) : "None", cx => {
        this.editor.priority = priority;
        cx.notify();
      }, this.editor.priority === priority, busy))));
  }

  projectOptions() {
    const projects = [...new Set([...this.tasks.map(task => task.project), this.editor.inputs.project.value()].filter(Boolean))]
      .sort((left, right) => left.localeCompare(right, undefined, { numeric: true, sensitivity: "base" }));
    return [{ title: "No project", value: "" }, ...projects.map(value => ({ title: value, value })), { title: "+ New project…", value: null }];
  }

  chooseProject(option, cx) {
    if (this.saving || this.loading || !this.editor?.editing) return;
    const editor = this.editor;
    editor.projectOpen = false;
    editor.addingProject = option.value === null;
    if (editor.addingProject) editor.inputs.newProject.focus();
    else {
      editor.inputs.project.set_value(option.value);
      editor.projectFocus.focus();
    }
    cx.notify();
  }

  projectEditor(field, busy) {
    const t = theme();
    const editor = this.editor;
    const options = this.projectOptions();
    editor.projectIndex = Math.min(editor.projectIndex, options.length - 1);
    const setOpen = (open, cx) => {
      if (busy) return;
      editor.projectOpen = open;
      if (open) editor.projectIndex = editor.addingProject ? options.length - 1
        : Math.max(0, options.findIndex(option => option.value === editor.inputs.project.value()));
      cx.notify();
    };
    const trigger = this.button("project-trigger", `${editor.addingProject ? "New project…" : editor.inputs.project.value() || "No project"} ▾`,
      cx => setOpen(!editor.projectOpen, cx), false, busy).w_full().justify_between();
    return v_flex().id("project-editor").gap(6)
      .child(div().text_size(11).text_color(t.muted).child("Project"))
      .child(Select.new("project-select").accessibility_label("Project").disabled(busy)
        .open(editor.projectOpen).track_focus(editor.projectFocus).content_focus_handle(editor.projectListFocus)
        .on_open_change(setOpen)
        .on_confirm((_event, cx) => this.chooseProject(options[editor.projectIndex], cx))
        .child(Popup.new("project-popup", trigger).anchor("bottom_left")
          .when(editor.projectOpen, el => el.content(v_flex().id("project-options").w(306).max_h(240).p(4).gap(3)
            .bg(t.surface).border_1().border_color(t.border).rounded(6).overflow_y_scrollbar()
            .track_focus(editor.projectListFocus).track_scroll(editor.projectScroll).role("list_box")
            .on_key_down((event, cx) => {
              if (!["up", "down", "home", "end"].includes(event.keystroke)) return;
              if (event.keystroke === "home") editor.projectIndex = 0;
              else if (event.keystroke === "end") editor.projectIndex = options.length - 1;
              else editor.projectIndex = (editor.projectIndex + (event.keystroke === "down" ? 1 : -1) + options.length) % options.length;
              editor.projectScroll.scroll_to_item(editor.projectIndex);
              cx.stop_propagation();
              cx.notify();
            })
            .children(options.map((option, index) => this.button(`project-option-${index}`, option.title, cx => this.chooseProject(option, cx), editor.projectIndex === index, busy)
              .role("list_box_option").when(editor.projectIndex === index, el => el.aria_active_descendant())))))))
      .when(editor.addingProject, el => el.child(field("newProject", "New project name")));
  }

  renderEditor() {
    const t = theme();
    const editor = this.editor;
    const task = this.tasks.find(task => task.uuid === editor.uuid);
    const busy = this.saving || this.loading || this.openingSession;
    const field = (name, label) => v_flex().gap(6)
      .child(div().text_size(11).text_color(t.muted).child(label))
      .child((name === "notes" ? Textarea.new(editor.inputs[name]).h(120) : Input.new(editor.inputs[name]).h(34))
        .w_full().px(8).rounded(6).border_1().border_color(t.input).bg(t.background).text_size(12).text_color(t.foreground));
    return v_flex().id("task-editor").w(340).min_w(340).h_full().min_h(0).flex_none().gap(14).p(16)
      .bg(t.surface).border_1().border_color(t.border).rounded(8).overflow_y_scrollbar()
      .child(h_flex().items_center().justify_between()
        .child(div().text_size(16).font_semibold().child(editor.uuid ? (editor.editing ? "Edit task" : "Task details") : "New task"))
        .child(h_flex().gap(6)
          .when(Boolean(task) && !editor.editing, el => el.child(this.button("edit-task", "Edit", cx => this.edit(task, cx, true), true, busy)))
          .child(this.button("close-editor", "Close", cx => { this.closeEditor(); cx.notify(); }, false, busy))))
      .when(Boolean(task), el => el.child(this.renderStatus(task, busy)))
      .when(editor.editing, el => el
        .child(field("description", "Title"))
        .child(this.priorityEditor(busy))
        .child(this.projectEditor(field, busy))
        .child(field("kanban", "List · optional"))
        .child(field("notes", "Notes"))
        .child(h_flex().gap(6)
          .child(this.button("save-task", this.saving ? "Saving…" : "Save", cx => this.save(cx), true, busy))
          .when(Boolean(task), el => el.child(this.button("cancel-edit", "Cancel", cx => this.edit(task, cx), false, busy)))))
      .when(!editor.editing, el => el.children(["description", "priority", "project", "kanban", "notes"].map(name => v_flex().gap(6)
        .child(div().text_size(11).text_color(t.muted).child({ description: "Title", priority: "Priority", project: "Project", kanban: "List", notes: "Notes" }[name]))
        .child(div().text_size(name === "description" ? 16 : 12).whitespace_normal().child(name === "priority" ? priorityName(task?.priority) : task?.[name] || "—")))))
      .when(Boolean(task), el => el
        .child(this.renderSessions(task, field, busy))
        .child(this.renderPullRequests(task))
        .when(task?.status === "waiting", el => el.child(div().text_size(11).text_color(t.muted).child("Waiting tasks stay visible. Change their wait date in Taskwarrior before changing status or completing them.")))
        .when(Boolean(task?.recur), el => el.child(div().text_size(11).text_color(t.muted).child("Complete recurring tasks in Taskwarrior to review its recurrence prompts.")))
        .when(Boolean(task?.annotations?.length), el => el
          .child(div().text_size(12).font_semibold().child("Annotations"))
          .children((task?.annotations ?? []).map((annotation, index) => div().id(`annotation-${index}`)
            .text_size(12).text_color(t.muted).child(annotation.description)))));
  }

  render() {
    const t = theme();
    const tasks = visibleTasks(this.tasks, this.board, this.query);
    const boards = [...new Set(this.tasks.map(task => task.kanban).filter(Boolean))].sort();
    return v_flex().id("taskwarrior-board").size_full().min_h(0).p(18).gap(14).bg(t.canvas).text_color(t.foreground)
      .on_size_change((size, cx) => { if (this.height !== size.height) { this.height = size.height; cx.notify(); } })
      .child(h_flex().h(54).flex_none().items_center().gap(10)
        .child(v_flex().flex_1().gap(3)
          .child(div().text_size(23).font_semibold().child("Tasks"))
          .child(div().text_size(11).text_color(t.muted).child("Taskwarrior · click a column heading to sort")))
        .child(Input.new(this.search).w(240).h(32).px(10).rounded(6).bg(t.background).border_1().border_color(t.input).text_size(12))
        .child(this.button("refresh", this.loading ? "Refreshing…" : "Refresh", cx => this.refresh(cx), false, this.loading || this.saving))
        .child(this.button("new-task", "+ Task", cx => this.edit(null, cx), true, this.saving)))
      .child(h_flex().id("task-list-filters").h(34).flex_none().gap(6).overflow_x_scrollbar()
        .child(this.button("all-boards", `All · ${this.tasks.filter(task => ["pending", "waiting", "completed"].includes(task.status)).length}`, cx => { this.board = ""; cx.notify(); }, !this.board))
        .children(boards.map(board => this.button(`board-${board}`, board, cx => { this.board = board; cx.notify(); }, this.board === board))))
      .when(Boolean(this.error), el => el.child(div().p(10).rounded(6).bg(t.surface).text_size(12).text_color(t.blocked).child(this.error)))
      .child(h_flex().h(Math.max(180, (this.height ?? 700) / settings().zoom - 184 - (this.error ? 60 : 0))).flex_none().min_h(0).gap(12)
        .child(this.renderTaskList(tasks))
        .when(Boolean(this.editor), el => el.child(this.renderEditor())))
      .child(div().h(16).flex_none().text_size(10).text_color(t.dim)
        .child(`${this.saving ? "Saving…" : `${tasks.length} tasks · ${this.updated ? `Updated ${this.updated}` : "Not loaded"}`} · Click a row for details · Auto-refresh every 10s`));
  }

  close() {
    this.closeEditor();
    this.search.release();
  }
}
