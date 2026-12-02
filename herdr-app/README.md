# Taskwarrior board for Herdr

A local board backed by your existing Taskwarrior database. The mod reads `task export` and writes through the `task` CLI. It keeps no separate copy of your tasks.

## Use

Use the **Terminals | Board** tabs in the shared top bar. Both custom layouts show the tabs in the same position and highlight the active view. You can also open **Taskwarrior board** from Herdr's command palette with Cmd+K or Cmd+Shift+P, or cycle layouts with Cmd+Shift+L on macOS.

- Click **+ Task** to create a task.
- Click a card to edit its title, project, board, or notes, then click **Save**.
- Use the editor's **Move to** buttons to change columns. These take effect separately from unsaved text edits.
- Scroll horizontally across the columns if opening the editor leaves too little room.
- Filter by board or search titles, projects, boards, and tags.
- Click the **Terminals** tab to return to the custom terminal layout. Herdr's built-in layout stays unchanged.

Annotations are shown in the task editor. Other fields remain in Taskwarrior and are preserved. Closing the editor or selecting another card discards unsaved text edits.

The board refreshes after writes and every ten seconds while Herdr is visible. **Refresh** loads CLI changes immediately. Errors keep the last loaded cards visible.

## Attention shortcut

Press **Cmd+Shift+A** in either custom layout to focus the most recently changed open agent whose status is blocked or done. Working and idle agents are skipped. It uses Herdr's live agent list across local and remote spaces, preserves the terminal address, and leaves the sidebar's sort order unchanged.

From the board, the shortcut first switches to **Terminals**, then focuses the agent's space, tab, and pane. Herdr marks a finished agent as seen when you look at it. A blocked agent can remain the newest target until its status changes. If no agent needs attention, a notification appears and the view stays unchanged.

The shortcut is handled by the shared `board-navigation` mod. It works in `taskwarrior-board` and `taskwarrior-terminals` while that mod is shown.

## Columns

| Column | Taskwarrior fields |
| --- | --- |
| Todo | Pending task with `stage:todo` or no stage |
| Doing | Pending task with `stage:doing` |
| In Review | Pending task with `stage:review` |
| Done | `status:completed`, regardless of stage |

Unrecognized stages stay visible in Todo with a warning. Waiting tasks stay visible but must be made pending in Taskwarrior before moving them. Deleted tasks and recurring templates are excluded. Complete recurring tasks through Taskwarrior so its recurrence prompts can be reviewed.

Moving a completed task back to another column reopens it. Boards use the existing `kanban` custom field. Tasks without a board appear under **All**.

## Linked Pi sessions

Open a saved task and scroll to **Sessions**. Links save separately from task text edits.

- Enter an optional session label, then click a **Link …** button for a running local Pi conversation.
- Use **Link saved Pi session…** to choose its `.jsonl` history file. In the macOS picker, Cmd+Shift+G lets you enter a hidden session folder.
- **Open** focuses a linked live conversation. **Resume** opens its saved history in a new local terminal tab. It does not send a new prompt.
- **Unlink** removes only the reference. The conversation file stays on disk.

The Pi extension at `../ai/pi/extensions/herdr-session-link.ts` publishes the conversation ID and process ID as a Herdr terminal label. It follows Pi session changes and clears the label on shutdown. Run `/reload` once in Pi sessions that were already open when the extension was installed. Sessions outside Herdr and non-interactive Pi runs do not publish labels.

References live in the task's existing `session` string UDA as a versioned JSON list. Each reference holds the agent, conversation ID, absolute file path, working directory, display name, and a null machine for this computer. Multiple tasks can reference the same conversation. Existing incompatible `session` values remain unchanged and show a warning.

This version supports local Pi conversations. Resume checks the saved file's header and working directory before opening it. If the history was moved or deleted, relink the correct file. Links do not copy conversations, create spaces per task, or send task changes into Pi automatically.

## Files

The `mods/taskwarrior-board/` and `mods/board-navigation/` folders, `keys.json`, and custom layout files are linked into `~/.config/herdr-app/`. `../setup.sh` recreates those links without replacing existing paths. Herdr's generated files and runtime state remain outside this repository.

If an edit through a symlink does not hot-reload, switch to another layout and back.

The mod expects `kanban`, `stage`, `notes`, and `session` string UDAs, already defined in this repository's `.taskrc`.

## Checks

```sh
cd ~/config/herdr-app
npm test
herdr-app check ~/.config/herdr-app/mods/taskwarrior-board
```

Tests exercise the adapter against an isolated temporary Taskwarrior database, the Pi lifecycle hook, and session opening with stubbed Herdr commands. They do not write to your real tasks or start Pi processes. Node and Taskwarrior must be installed; there are no npm dependencies. Herdr runs the board JavaScript itself and uses a small Node helper to read only the saved session header.
