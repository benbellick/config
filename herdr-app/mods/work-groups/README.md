# Work preview

An optional `work-groups-preview` layout for organizing live sessions across machines. It supports standalone conversations, repo groups, and broader work groups. Existing layouts, native spaces, tabs, terminals, and running programs stay intact.

## Try it

Run `bash setup.sh` from the config repository to link the preview mod and layout. The **Terminals** tab opens this view. **Cmd+Shift+T** toggles between this view and **Tasks**. You can also select **Work groups preview** through the command palette. Click **Exit preview** to return to the original space/machine layout.

- **General Config** and **General DataDog Questions** start as direct top-level sessions. They share a bordered **General** section and have no collapsible group or nested tabs. Their placement can still be changed.
- Other sessions default to their Git repo. Clones and worktrees with the same origin share a group across machines and native spaces. Sessions in different repos get separate groups even when they share a native space.
- Click **+** to create a broader work group. Use **…** beside a session to assign it to that group. A group can contain sessions from any combination of repos and machines.
- Click **✎** beside any group or the General heading to rename its preview label. This preserves its identity and membership, including automatic repo grouping. Names appear in the sidebar, header, and assignment menus. Cancel discards the edit.
- Drag **⠿** beside a group heading to reorder groups. Drag a session's **⠿** to reorder it before or after another session, or drop it onto a group background to add it there. Drop onto **General** to make it standalone. General stays at the top; its sessions can be reordered.
- Dragging shows a floating label and highlights the destination. Escape or releasing outside the list cancels. You can scroll while dragging, then move the pointer over the intended destination before releasing. Dropping into a collapsed group opens it. Dragging does not focus or send text to a terminal.
- **Show at top level** makes any session standalone. **Use repo group** puts it under its detected repo. **Reset placement** restores its default, including standalone placement for the two general conversations.
- Repo groups have a **REPO** label. Custom work groups have a **WORK** label. Grouped agents show their repo below their name; grouped tools show it beside their name. Full repo identity, folder, machine, and native space are available in tooltips.
- Agents come first within each group. Related shells, editors, and review tools appear below them.
- Click **○** to mark an agent unread. Click **●** to mark it read. Clicking its row or returning to it through native navigation also marks it read. Marking the selected agent unread keeps the flag until you explicitly read or revisit it.
- Standalone sessions stay above the groups. Until manually ordered, blocked groups rise first, followed by groups with unread sessions, working groups, and idle groups. Dragged group and session order takes priority over automatic sorting and persists across reloads. Agents still remain above tools. **Needs you** filters to standalone sessions and groups that need attention.
- The top strip lists the current group's sessions across machines. Selecting one focuses its exact native pane. Standalone conversations show their own title instead of group tabs.
- **Spaces & machines** opens the original space controls when needed. Machine names remain secondary details.

## Repo detection

The sidebar runs read-only `git rev-parse --git-common-dir` and `git config --get remote.origin.url` queries in each session's folder on its own machine. Up to three folders are checked at once. Results are cached for one minute and shared with the header and menus. New folders are checked on a two-second timer. Failed lookups retry after ten seconds and preserve the last known result.

SSH and HTTPS origins normalize to the same identity. Credentials and URL query strings are removed before results are stored. Repos without a recognizable remote origin use their machine and common Git directory as identity. Those repos share a group with their local linked worktrees; identical folder names on different machines remain separate.

Before lookup finishes, or when a folder is outside Git, its native space name supplies the fallback group. Unavailable lookups are shown as unavailable. Explicit custom groups and assignments from the first, space-based preview are preserved.

## Boundaries

This prototype changes navigation and attention display. It does not move sessions, choose a machine for new work, start agents, synchronize files, change Git state, or combine remote terminals into a physical split. Selecting a session still shows its native tab and splits. A newly created session follows its detected repo unless assigned elsewhere.

Group labels, manual group/session order, assignments, and unread flags are stored through Herdr's shared-state API under `work-groups.preview.v1`. A `null` assignment means standalone; an absent assignment uses the default. Repo metadata is cached separately under `work-groups.repositories.v1`. Both are local to this Herdr configuration. Other layouts keep their existing attention display. Manual unread does not yet change Cmd+Shift+A or native notifications. Exiting the preview does not delete its preferences.

Pi sessions with a valid tracking label use their conversation ID and machine as identity, so a new conversation in the same terminal does not inherit unread flags. Other sessions use their qualified terminal address and core process ID. Only currently listed panes are shown; this is not a saved-session archive.

`setup.sh` links the preview alongside the existing layouts. It stays optional and does not replace them. PR panel and review controls can be included by a locally extended layout; they are not required by this preview.

## Checks

```sh
node --test herdr-app/tests/work-groups*.test.js
herdr-app check ~/.config/herdr-app/mods/work-groups
```

Tests cover renaming, persistent drag ordering, cross-section moves, cancelled and stale drops, standalone placement, repo defaults, multi-repo work groups, remote query routing, origin normalization, exact pane focus, read/unread transitions, saved assignments, stale session clicks, duplicate views, and checks without writes. Git integration tests use an isolated temporary repo. The tests do not start agents, send prompts, or change existing repos.
