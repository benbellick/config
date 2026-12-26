# Taskwarrior task list for Herdr

A sortable to-do list backed by your existing Taskwarrior database. The mod reads `task export` and writes through the `task` CLI. It keeps no separate copy of your tasks.

## Use

Use the **Terminals | Tasks** tabs in the shared top bar. The shared navigation keeps the tabs in the same position and highlights the active view. **Terminals** opens the work-groups UI. Press **Cmd+Shift+T** to toggle between Terminals and Tasks. **Cmd+Shift+L** still opens the full layout switcher. You can also open **Taskwarrior task list** from Herdr's command palette with Cmd+K or Cmd+Shift+P, or cycle layouts with Cmd+Shift+L on macOS.

- Click **+ Task** to create a task.
- Open tasks default to highest Taskwarrior urgency first. Urgency includes priority, due dates, and Taskwarrior's other configured factors.
- Click **Task**, **Priority**, **Status**, **Project**, **Due**, or **Urgency** to sort. Click the same heading again to reverse direction. Status starts with In progress, then In review, Todo, Waiting, and custom stages. Unset priorities, projects, and due dates sort last in either direction.
- Check a task to mark it done. Expand **Done** below the open list to see completed tasks, most recent first. Uncheck a completed task to reopen it with its previous stage intact.
- Click a row to view its details. Its status buttons switch between Todo, In progress, and In review. These actions save separately from field drafts.
- Click **Edit** to change the title, High/Medium/Low priority, project, list, or notes, then click **Save**. **Cancel** discards draft changes.
- Choose **Project** from the dropdown when creating or editing a task. It lists projects across all tasks, including Done. Choose **No project** to clear it, or **+ New project…** and enter a name. The project saves with the task. Arrow keys, Home, and End move through options; Enter selects and Escape dismisses.
- Click the short ID below a title to copy its full UUID. **Copied!** confirms the copy without opening or changing the task.
- Scroll horizontally if opening details leaves too little room for every column.
- Filter by list or search titles, projects, lists, and tags.
- Press **Cmd+P** in a custom layout to search work groups, tabs, chat titles, and shells. **Enter** opens the result; **Escape** cancels. A specific pane match focuses that pane and keeps its tab's splits. The sidebar groups repositories across machines and separates their worktrees. Selecting a checkout shows only its tabs.
- Click **Terminals** to open the work-groups terminal UI. Its **Exit preview** button still opens the original space/machine layout. Herdr's built-in layout stays unchanged.

Annotations are shown in the task detail panel. Other fields remain in Taskwarrior and are preserved. Closing the panel or selecting another row discards unsaved field edits.

The list refreshes after writes and every ten seconds while Herdr is visible. Refresh preserves the selected sort and Done expansion. **Refresh** loads CLI changes immediately. Errors keep the last loaded tasks visible. Completion and status actions reread the task before writing, so newly waiting or recurring tasks retain their safeguards.

## Repo spaces

Select **Repo spaces** in the layout switcher (Cmd+Shift+L). Its sidebar shows machines, Pi session roots, and named spaces. Each space keeps its native tabs and split panes. **General Config** and **General Datadog Questions** stay in a separate section above the folder groups. The old work-groups and terminal layouts remain available.

- Click **+ folder** beside a machine and enter an absolute path or `~/...` on that machine. The folder must exist. Adding it does not start a terminal.
- Click **+** beside a session root, name the space, and choose **Start Pi**. Pi starts there with no prompt.
- Use **+** in the tab bar or **Cmd+T** to open a shell in the current Pi session root. Run `pi` there when needed. **Cmd+N** opens the new-space form for that root.
- Click **PRs** in the tab bar to show or hide the current Pi conversation's saved PR links. The assistant maintains these links. This view leaves file browsing and changes to your editor.
- Use **Cmd+P** to find spaces by name, machine, or Pi session root. Click the pencil to rename a space.
- Click **○ / ●** on a tab, space, or General session to toggle unread status without opening it. Space controls apply to their tabs, and folder headers show unread tab counts. Opening a tab marks it read. Manual unread marks stay until you open it or mark it read; another completed turn makes it unread again.
- **Terminals | Tasks**, **Cmd+Shift+T**, and the attention shortcut return to this layout after visiting Tasks.

Grouping uses `session.cwd` published by the Pi session-link extension, checked against the live foreground process. This is Pi's root directory for the conversation. Tool working directories and worktree-pool commands do not change it. Worktree use remains optional and follows each repo's instructions. Herdr does not acquire, release, or inspect worktrees in this view.

Existing sessions are regrouped without moving, restarting, or changing their histories. Legacy spaces with different Pi roots in separate tabs appear under each root. A split tab stays together under its first tracked Pi root. Shell tabs inherit a space's root when it has exactly one known root. Missing or stale session metadata appears under **Pi session root unavailable**; reload the Pi session-link extension to publish it. The sidebar reveals the selected root automatically.

Unread marks share the existing `work-groups.preview.v1` attention state, so marks carry over between layouts. Other work-group settings remain unchanged.

General shortcuts focus their existing exact panes and recheck process and conversation identity. Their native spaces remain accessible in folder groups when they also contain other tabs. Offline machines stay visible and cannot launch new spaces. Extra empty folder groups persist in Herdr's shared UI state under `repo-spaces.v1`.

## Attention shortcut

Press **Cmd+Shift+A** in either custom layout to focus the most recently changed open agent whose status is blocked or done. Working and idle agents are skipped. It uses Herdr's live agent list across local and remote spaces, preserves the terminal address, and leaves the sidebar's sort order unchanged.

From the task list, the shortcut first switches to the work-groups **Terminals** view, then focuses the agent's space, tab, and pane. Herdr marks a finished agent as seen when you look at it. A blocked agent can remain the newest target until its status changes. If no agent needs attention, a notification appears and the view stays unchanged.

The shortcut is handled by the shared `board-navigation` mod. It works in `taskwarrior-board`, `work-groups-preview`, and `taskwarrior-terminals` while that mod is shown.

## Fork a Pi conversation

In an interactive Pi session, run `/reload` once, then `/herdr-fork`. A new pane opens to its right on the same machine and in the same working directory. The original conversation stays open. The new pane has its own saved history and waits for your prompt. Both panes share working files.

The Pi extension snapshots the active conversation branch, then publishes a short-lived request through its existing `hc` terminal label. The `board-navigation` bridge handles it while either custom layout is open. For a workspace session, the Mac splits that workspace's source pane and starts `pi --session <snapshot>` there through its login shell. It does not read the remote transcript onto the Mac or send a prompt automatically.

The bridge verifies the source pane, machine, foreground process, and both session headers. An atomic claim beside the new history prevents duplicate launches after a view reload or from another connected screen. Expired requests are ignored. Failed or unconfirmed launches are never retried automatically. Check existing panes before retrying; the saved copy remains available in Pi's `/resume` picker.

The source machine needs the updated Pi extension and `mods/board-navigation/fork/protocol.js`. Existing remote Pi sessions need `/reload` too. This supports Herdr-managed macOS and Linux terminals with a POSIX login shell. Wait for Pi to finish and clear queued prompts first. Plain SSH sessions outside Herdr's terminal management are unsupported.

## Status and lists

| Status | Taskwarrior fields |
| --- | --- |
| Todo | Pending task with `stage:todo` or no stage |
| In progress | Pending task with `stage:doing` |
| In review | Pending task with `stage:review` |
| Waiting | `status:waiting` |
| Done | `status:completed`, regardless of stage |

Unrecognized stages remain visible under their own names. They are preserved until you explicitly choose a different status. Waiting tasks stay visible but their completion and status controls are disabled. Change their wait date in Taskwarrior first. Deleted tasks and recurring templates are excluded. Complete recurring tasks through Taskwarrior so its recurrence prompts can be reviewed.

Status buttons on a completed task reopen it in the selected stage. Lists continue to use the existing `kanban` custom field, so this change needs no data migration. Tasks without a list appear under **All**. The layout and command identifiers remain `taskwarrior-board` for compatibility.

## Linked Pi sessions

Open a saved task and scroll to **Sessions**. You can open linked conversations from the read-only detail panel. Click **Edit** before adding or removing links. Links save separately from task text edits.

- Enter an optional session label, then click a **Link …** button for a running local Pi conversation.
- Use **Link saved Pi session…** to choose its `.jsonl` history file. In the macOS picker, Cmd+Shift+G lets you enter a hidden session folder.
- **Open** focuses a linked live conversation. **Resume** opens its saved history in a new local terminal tab. It does not send a new prompt.
- **Unlink** removes only the reference. The conversation file stays on disk.

The Pi extension at `../ai/pi/extensions/herdr-session-link.ts` publishes the conversation ID and process ID as a Herdr terminal label. It follows Pi session changes and clears the label on shutdown. Run `/reload` once in Pi sessions that were already open when the extension was installed. Sessions outside Herdr and non-interactive Pi runs do not publish labels.

References live in the task's existing `session` string UDA as a versioned JSON list. Each reference holds the agent, conversation ID, absolute file path, working directory, display name, and a null machine for this computer. Multiple tasks can reference the same conversation. Existing incompatible `session` values remain unchanged and show a warning.

This version supports local Pi conversations. Resume checks the saved file's header and working directory before opening it. If the history was moved or deleted, relink the correct file. Links do not copy conversations, create spaces per task, or send task changes into Pi automatically.

## Files

The `mods/taskwarrior-board/`, `mods/board-navigation/`, `mods/repo-spaces/`, `mods/session-prs/`, and `mods/work-groups/` folders, `keys.json`, and custom layout files are linked into `~/.config/herdr-app/`. `../setup.sh` recreates those links without replacing existing paths. Herdr's generated files and runtime state remain outside this repository.

If an edit through a symlink does not hot-reload, switch to another layout and back.

The mod expects `kanban`, `stage`, `notes`, `session`, and `prs` string UDAs, already defined in this repository's `.taskrc`.

## Checks

```sh
cd ~/config/herdr-app
npm test
herdr-app check ~/.config/herdr-app/mods/taskwarrior-board
herdr-app check ~/.config/herdr-app/mods/board-navigation
herdr-app check ~/.config/herdr-app/mods/repo-spaces
```

Task-list tests cover sorting, completion and reopening, priority drafts, status changes, and preservation of other fields. Navigation tests cover the terminal/task toggle and attention routing. Tests exercise the adapter against an isolated temporary Taskwarrior database, the Pi lifecycle hook, and session opening with stubbed Herdr commands. Fork tests cover exact local and workspace routing, process replacement, atomic claims, and duplicate requests without starting agents. They do not write to your real tasks or start Pi processes. Node and Taskwarrior must be installed; there are no npm dependencies. Herdr runs the board JavaScript itself and uses a small Node helper to read only the saved session header.
