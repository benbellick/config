# Repositories and worktrees

The `work-groups-preview` layout organizes work as **repository → worktree → tabs → panes**. Repositories span machines. Each checkout keeps its own working files, native tabs, and split layouts.

```text
substrait-rs
  Main checkout                 Mac
    [Agent] [Shell]
  Main checkout                 workspace-benbellick
    [Agent] [Neovim]
  feat/boolean-operators        workspace-benbellick
    [Agent + shell split]
```

## Use

Run `bash setup.sh` from the config repository to link the mod and layout. **Terminals** opens this view. **Cmd+Shift+T** toggles between this view and **Tasks**. **Exit preview** opens the original space/machine layout.

- Select a checkout in the sidebar. The top strip shows only its native tabs. Returning to a checkout restores its last selected tab, with a safe fallback if that tab closed.
- **Ctrl+Tab** and **Ctrl+Shift+Tab** cycle within that checkout. **Cmd+Shift+]** and **Cmd+Shift+[** do the same.
- Expand **▸** beside a checkout to show its individual tabs in the sidebar. They retain unread controls, placement menus, and drag handles.
- Click **✎ beside a worktree row** to rename that grouping. The label persists for that checkout and appears in the sidebar, header, and Go to work search. Repository and tab names, Git branches, and worktree paths stay the same. Copies on other machines keep their own labels.
- **+** in the top strip and **Cmd+T** create a native tab where the current pane is working. **F2** or **… → Rename tab…** opens Herdr's tab-name prompt. Renaming changes the tab label without changing its Git branch or worktree path. Explicit tab names are preserved; unnamed tabs use their lead agent or terminal title.
- **Cmd+W** closes the current tab and ends its terminals. **Cmd+Shift+W** closes the current pane.
- Each top tab has a visible **○ / ●** read/unread toggle. Clicking it preserves focus and updates the checkout and repository counts. Right-click a tab or use **…** for placement controls and an additional read/unread action. Selecting a tab preserves its selected pane and complete split layout.
- **General Config** and **General DataDog Questions** retain their standalone entries in the bordered **General** section.
- **+** in the sidebar creates a custom work group. Groups can span repos and machines, with checkouts kept separate inside them. **Show at top level**, **Use repo group**, and **Reset placement** remain available for individual tabs.
- **✎** renames repository/work-group labels or the General heading. Display names preserve underlying identities and membership.
- Drag **⠿** to reorder groups or expanded tab rows, or move tabs between groups and General. This changes navigation placement and preserves the checkout and running processes. The floating preview and destination highlight show the target. Escape or an outside drop cancels.
- Unread and attention indicators combine the checkout's tabs and their panes. Opening a tab marks its panes read. Manual unread remains until that tab opens or focus returns through native navigation. **Needs you** shows groups needing attention.
- **Spaces & machines** opens the original space controls. Machine badges remain visible on checkout rows; full paths are in tooltips.

## Checkout identity

Canonical origin URLs identify repositories across machines. Each worktree uses its **machine, repository, and absolute Git worktree root** as its identity.

- Tabs in different native spaces share a checkout section when their machine and worktree root match. Nested working directories resolve to that same root.
- Separate clones and worktrees remain distinct, including matching paths on different machines or matching branch names. Checkouts with duplicate names on one machine include their paths in the label.
- **Main checkout** means the original checkout of a clone. Its current branch appears underneath, including when that branch is a feature branch.
- Linked worktrees use their branch name. Detached checkouts show their folder and short revision. Switching branches keeps the checkout identity and saved tab selection.
- A native tab whose panes span multiple detected worktrees stays intact under **Mixed worktrees**. Its tooltip lists the roots.
- Tabs without Git metadata remain usable under their native space fallback. Repository lookups that lack worktree metadata show **Worktree unavailable** until discovery succeeds.

A bounded background lookup runs Git in each pane's live working directory on its own machine. The Git common directory joins linked worktrees at the repository level when no origin exists. SSH and HTTPS forms of the same origin match; credentials and query strings are removed before storage. Branch metadata refreshes with the existing repository cache, up to once per minute. Fresh legacy cache entries are upgraded without waiting for expiry.

## Quick jump

**Cmd+P** or **⌕** opens **Go to work**. Search group names, worktree names, branches, paths, native tab names, chat titles, shell names, programs, terminal addresses, and machines.

- An empty query lists one result per native tab, including General.
- Results include a group/worktree/tab breadcrumb. Group, worktree, or tab matches open the existing tab with its selected pane. A query matching exactly one pane focuses that pane and keeps its tab's splits.
- **↑/↓**, **Home**, and **End** select results. **Enter** opens one. **Escape** cancels. Search never starts programs or sends terminal text.
- This search replaces **Cmd+P** only in the three custom layouts. Shipped layouts retain their picker. **Cmd+K** and **Cmd+Shift+P** retain the command palette, which also includes **Go to work**.

## Persistence and safety

Navigation preserves native spaces, tabs, splits, processes, working directories, and machine routing. Repository discovery is read-only. Existing terminals are never relocated and files are never synchronized.

Labels, ordering, assignments, attention, and last-selected checkout tabs use Herdr shared state under `work-groups.preview.v1`. Repository/worktree metadata uses `work-groups.repositories.v1`. Existing per-session placement and order remain readable. A split tab follows its lead agent's prior assignment when pane assignments differ; an explicit tab assignment takes precedence. Unused legacy preferences remain stored.

Tab actions recheck the representative session. Checkout actions resolve the current section again before selection, and specific quick-jump pane targets check session/process identity. Stale targets produce a notice without redirecting focus. Manual unread does not change Cmd+Shift+A or native notifications. Exiting the view retains its preferences.

## Check

```sh
node --test herdr-app/tests/work-groups*.test.js herdr-app/tests/work-tabs.test.js herdr-app/tests/work-jump.test.js herdr-app/tests/worktree-groups.test.js
herdr-app check ~/.config/herdr-app/mods/work-groups
```

Tests cover cross-machine repository groups, machine-qualified worktrees, split preservation, branch/detached transitions, checkout selection and cycling, quick jump, stale actions, legacy preferences, attention, drag/drop, renaming, and checks without writes. Git integration tests create and remove an isolated temporary repository, clone, and linked worktree. They leave existing repositories and sessions untouched.
