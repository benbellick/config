import { View, div } from "gpui-kit";
import { v_flex, h_flex, InputState, Input, TextareaState, Textarea } from "gpui-base";
import { exec, checking, theme, settings, window as appWindow, nextCommand } from "herdr";
import { columns, taskColumn, hasUnknownStage, visibleTasks, createTaskwarrior } from "./taskwarrior.js";

export default class TaskwarriorBoard extends View {
  init(_props, cx) {
    this.api = createTaskwarrior(exec);
    this.tasks = [];
    this.board = "";
    this.query = "";
    this.error = "";
    this.loading = false;
    this.saving = false;
    this.loaded = false;
    this.editor = null;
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
    this.editor = null;
  }

  edit(task, cx) {
    if (this.saving) return;
    this.closeEditor();
    const values = task ?? { description: "", project: "", kanban: this.board, notes: "" };
    const inputs = {};
    for (const field of ["description", "project", "kanban", "notes"]) {
      const State = field === "notes" ? TextareaState : InputState;
      inputs[field] = State.new({ value: values[field] ?? "" });
    }
    this.editor = { uuid: task?.uuid ?? null, original: { ...values }, inputs };
    inputs.description.focus();
    cx.notify();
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
    const fields = Object.fromEntries(Object.entries(editor.inputs).map(([name, input]) => [name, input.value()]));
    this.mutate(cx, () => this.api.save(editor.uuid, fields, editor.original), true);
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

  card(task) {
    const t = theme();
    const selected = this.editor?.uuid === task.uuid;
    const labels = [task.project, task.kanban && `Board · ${task.kanban}`, task.priority && `Priority ${task.priority}`].filter(Boolean);
    return v_flex().id(`task-${task.uuid}`).w_full().flex_none().p(12).gap(8).rounded(8)
      .border_1().border_color(selected ? t.accent : t.border).bg(selected ? t.selected : t.background)
      .cursor_pointer().hover(style => style.bg(t.hover))
      .on_click((_event, cx) => this.edit(task, cx))
      .child(h_flex().justify_between().text_size(10).text_color(t.dim)
        .child(task.uuid.slice(0, 8)).child(task.status === "waiting" ? "Waiting" : task.stage ?? ""))
      .child(div().text_size(13).font_medium().child(task.description))
      .when(labels.length > 0, el => el.child(div().text_size(11).text_color(t.muted).child(labels.join(" · "))))
      .when(Boolean(task.tags?.length), el => el.child(div().text_size(11).text_color(t.accent).child((task.tags ?? []).map(tag => `#${tag}`).join(" "))))
      .when(hasUnknownStage(task), el => el.child(div().text_size(11).text_color(t.blocked).child(`Unknown stage “${task.stage}” · shown in Todo`)))
      .when(Boolean(task.annotations?.length || task.notes), el => el.child(div().text_size(10).text_color(t.dim)
        .child(`${task.annotations?.length ?? 0} annotation${task.annotations?.length === 1 ? "" : "s"}${task.notes ? " · notes" : ""}`)));
  }

  renderEditor() {
    const t = theme();
    const editor = this.editor;
    const task = this.tasks.find(task => task.uuid === editor.uuid);
    const busy = this.saving || this.loading;
    const field = (name, label) => v_flex().gap(6)
      .child(div().text_size(11).text_color(t.muted).child(label))
      .child((name === "notes" ? Textarea.new(editor.inputs[name]).h(120) : Input.new(editor.inputs[name]).h(34))
        .w_full().px(8).rounded(6).border_1().border_color(t.input).bg(t.background).text_size(12).text_color(t.foreground));
    return v_flex().id("task-editor").w(340).min_w(340).h_full().min_h(0).flex_none().gap(14).p(16)
      .bg(t.surface).border_1().border_color(t.border).rounded(8).overflow_y_scrollbar()
      .child(h_flex().items_center().justify_between()
        .child(div().text_size(16).font_semibold().child(editor.uuid ? "Edit task" : "New task"))
        .child(this.button("close-editor", "Close", cx => { this.closeEditor(); cx.notify(); }, false, busy)))
      .child(field("description", "Title"))
      .child(field("project", "Project"))
      .child(field("kanban", "Board · optional"))
      .child(field("notes", "Notes"))
      .child(this.button("save-task", this.saving ? "Saving…" : "Save", cx => this.save(cx), true, busy))
      .when(Boolean(task), el => el
        .child(div().text_size(11).text_color(t.muted).child("Move to · saves the column separately"))
        .children(columns.map(column => this.button(`move-${column.id}`, column.title,
          cx => this.mutate(cx, () => this.api.move(task, column.id)), taskColumn(task) === column.id,
          busy || taskColumn(task) === column.id || task.status === "waiting")))
        .when(task?.status === "waiting", el => el.child(div().text_size(11).text_color(t.muted).child("Waiting tasks stay visible. Change their wait date in Taskwarrior before moving them.")))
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
          .child(div().text_size(23).font_semibold().child("Local board"))
          .child(div().text_size(11).text_color(t.muted).child("Taskwarrior · your existing tasks")))
        .child(Input.new(this.search).w(240).h(32).px(10).rounded(6).bg(t.background).border_1().border_color(t.input).text_size(12))
        .child(this.button("refresh", this.loading ? "Refreshing…" : "Refresh", cx => this.refresh(cx), false, this.loading || this.saving))
        .child(this.button("new-task", "+ Task", cx => this.edit(null, cx), true, this.saving)))
      .child(h_flex().id("board-filters").h(34).flex_none().gap(6).overflow_x_scrollbar()
        .child(this.button("all-boards", `All · ${this.tasks.filter(task => ["pending", "waiting", "completed"].includes(task.status)).length}`, cx => { this.board = ""; cx.notify(); }, !this.board))
        .children(boards.map(board => this.button(`board-${board}`, board, cx => { this.board = board; cx.notify(); }, this.board === board))))
      .when(Boolean(this.error), el => el.child(div().p(10).rounded(6).bg(t.surface).text_size(12).text_color(t.blocked).child(this.error)))
      .child(h_flex().h(Math.max(180, (this.height ?? 700) / settings().zoom - 184 - (this.error ? 60 : 0))).flex_none().min_h(0).gap(12)
        .child(h_flex().id("board-columns").flex_1().min_w(0).h_full().gap(12).overflow_x_scrollbar()
          .children(columns.map(column => {
            const cards = tasks.filter(task => taskColumn(task) === column.id);
            return v_flex().id(`column-${column.id}`).flex_1().min_w(220).h_full().min_h(0).rounded(8).border_1().border_color(t.border).bg(t.surface)
              .child(h_flex().h(42).flex_none().px(12).gap(8).items_center()
                .child(div().text_size(12).font_semibold().child(column.title))
                .child(div().text_size(11).text_color(t.dim).child(String(cards.length))))
              .child(v_flex().id(`cards-${column.id}`).flex_1().min_h(0).p(8).gap(10).overflow_y_scrollbar()
                .children(cards.map(task => this.card(task)))
                .when(cards.length === 0, el => el.child(div().p(12).text_size(12).text_color(t.dim).child(this.loaded ? "No tasks" : "Loading…"))));
          })))
        .when(Boolean(this.editor), el => el.child(this.renderEditor())))
      .child(div().h(16).flex_none().text_size(10).text_color(t.dim)
        .child(`${this.saving ? "Saving…" : `${tasks.length} tasks · ${this.updated ? `Updated ${this.updated}` : "Not loaded"}`} · Click a card to edit or move it · Auto-refresh every 10s`));
  }

  close() {
    this.closeEditor();
    this.search.release();
  }
}
