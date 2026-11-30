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

## Columns

| Column | Taskwarrior fields |
| --- | --- |
| Todo | Pending task with `stage:todo` or no stage |
| Doing | Pending task with `stage:doing` |
| In Review | Pending task with `stage:review` |
| Done | `status:completed`, regardless of stage |

Unrecognized stages stay visible in Todo with a warning. Waiting tasks stay visible but must be made pending in Taskwarrior before moving them. Deleted tasks and recurring templates are excluded. Complete recurring tasks through Taskwarrior so its recurrence prompts can be reviewed.

Moving a completed task back to another column reopens it. Boards use the existing `kanban` custom field. Tasks without a board appear under **All**.

## Files

The `mods/taskwarrior-board/` and `mods/board-navigation/` folders, `keys.json`, and custom layout files are linked into `~/.config/herdr-app/`. `../setup.sh` recreates those links without replacing existing paths. Herdr's generated files and runtime state remain outside this repository.

If an edit through a symlink does not hot-reload, switch to another layout and back.

The mod expects `kanban`, `stage`, and `notes` string UDAs, already defined in this repository's `.taskrc`.

## Checks

```sh
cd ~/config/herdr-app
npm test
herdr-app check ~/.config/herdr-app/mods/taskwarrior-board
```

Tests exercise the adapter against an isolated temporary Taskwarrior database. They do not write to your real tasks. Node and Taskwarrior must be installed; there are no npm dependencies. Herdr itself runs the mod without Node.
