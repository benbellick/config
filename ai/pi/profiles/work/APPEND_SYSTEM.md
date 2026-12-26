# Work profile

## Worktree workflow

- Sessions may start in the main checkout. Read-only research can stay there. Before implementation, load the `worktree-pool` skill and use `git dd worktree-pool` to acquire a task checkout without asking for separate worktree approval. Reuse the task's existing worktree for follow-ups. Follow explicit user instructions to stay in a checkout.
- Keep the main checkout's files and branch unchanged. Use the selected task worktree for edits, tests, builds, and Git commands. Do not take over a worktree used by another session.
- Keep task worktrees available for review and follow-up revisions. Release them when the user says they are no longer needed. Run pool garbage collection only when asked to reclaim disk space.
- Use ordinary Git commands within the task worktree. Ask before introducing authentication/configuration workarounds.
