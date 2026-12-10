---
name: worktree-pool
description: Use git dd worktree-pool to acquire an isolated checkout before implementation, resume work by branch, and release a checkout when the user is finished with it. Load before editing a project that uses git dd. Sessions can start in the main checkout and select a task worktree dynamically.
---

# Worktree Pool

## Choose where to work

- Treat the main checkout, such as `~/dd/dd-source`, as the entry point. Read-only research can stay there.
- Before implementation, acquire a task worktree through `git dd worktree-pool`. The standing instructions authorize this without a separate permission request.
- If the user explicitly asks to stay in a checkout, follow that instruction.
- If this session already owns a task worktree, continue there. Do not acquire a second worktree for each edit or follow-up.
- Read repository instructions in the selected worktree before editing. Respect any more specific project rules.
- If `git dd` is unavailable or acquisition fails, explain the blocker. Ask before falling back to editing the entry checkout or introducing another worktree mechanism.

## Inspect before acquisition

1. Identify the repository root and inspect `git status --short --branch`.
2. Run `git dd worktree-pool status` and `git worktree list` to inspect existing checkouts.
3. Choose a distinct branch for the task using repository naming conventions.
4. An existing checkout of a branch is not an ownership reservation. Reuse it only when it belongs to this session's task or the user explicitly assigns it. If ownership is unclear, ask. Do not take over another session's work, even when its checkout is clean.
5. Leave unrelated changes in the entry checkout untouched. If the task needs those changes, ask how they should be handled. Do not copy, stash, reset, or commit them automatically.

## Acquire a worktree

For a new branch, first determine the intended base. Follow the task's base-branch requirements. Refresh the appropriate remote ref with a fetch when a fresh base is needed. Do not switch or sync the entry checkout to update its working files.

For example, if the verified remote is `origin` and the intended base is latest `main`:

```bash
git fetch origin main
```

Then acquire a worktree and create the task branch from that base:

```bash
git dd worktree-pool use --force -b <task-branch> origin/main
```

Here `--force` permits creating a worktree when the pool has no free checkout. It does not authorize discarding changes.

To resume a branch owned by this task:

```bash
git dd worktree-pool use --force <task-branch>
```

Use the path returned on stdout as the working directory. Confirm the repository, branch, and worktree status before making changes. Tell the user the selected path and branch briefly.

`use` returns an existing checkout when the branch is already checked out. Otherwise, it selects a free pool worktree. When none are free, it attempts to reclaim worktrees for branches deleted upstream before `--force` creates another. Account for this behavior when other sessions are active.

`git dd worktree-pool expand` only prepares an extra free checkout. There is no need to run it before every `use`.

## Work in the selected checkout

- Use the selected worktree for all edits, tests, builds, Git commands, and local app processes for this task. Shell calls may not preserve `cd`; set the working directory or use explicit paths each time.
- Keep the entry checkout's files and branch unchanged.
- Inspect local setup instructions. Ignored files, dependencies, generated assets, and credentials may be absent in a new worktree. Follow supported setup steps and ask before introducing persistent workarounds or copying secrets.
- Worktrees share refs, remotes, and repository configuration. Avoid broad maintenance operations that could disrupt other sessions.
- Do not commit, push, open a PR, rewrite history, or delete branches without the authorization required by the standing instructions.
- At handoff, report the branch, worktree path, validation, and any uncommitted work. Keep the worktree available for review and follow-up revisions.

## Release when finished

Release only when the user says the worktree is no longer needed or explicitly authorizes cleanup. A review-ready handoff alone is not a release request.

Before release:

1. Confirm that no other session uses the worktree.
2. Stop any task-owned processes that depend on its files, or report them if they must remain running.
3. Inspect tracked, staged, and untracked changes. Preserve unfinished work with the user's guidance. Do not create a commit, stash changes, or delete files just to make release succeed.
4. Move the session's working directory outside the worktree.

```bash
git dd worktree-pool release <branch-or-worktree-path>
git dd worktree-pool status
```

Release detaches the checkout at the local main branch and keeps the task branch and commits. A worktree is free only when it also has no uncommitted changes, untracked files, or Git operation in progress. If it remains unavailable, report the blocker.

Run `git dd worktree-pool gc` only when the user asks to reclaim disk space. It removes all free worktrees in the repository's pool. Never remove a checkout that another session still uses.
