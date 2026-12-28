---
name: herdr-spawn-pi
description: Launch interactive Pi sessions in herdr-core (hc) and register them as clickable sidebar spaces in Herdr.app, optionally paired with isolated git dd worktrees. Use when the user asks to kick off separate Pi sessions in Herdr for parallel tasks, PR investigations, or branches so they can click into each session from the Herdr sidebar.
---

# Spawn Pi sessions in Herdr Core

Start one or more interactive Pi sessions that appear as clickable sidebar spaces in Herdr.app. Each session starts from the main repository directory (such as `~/dd/dd-source` or `~/dd/logs-backend`) so Pi's session history and Herdr's sidebar grouping stay under that repository, while any branch or code work runs inside an isolated `git dd worktree-pool` checkout.

## 1. Verify herdr-core

Confirm that `hc` and `$HC_TERMINAL_SOCKET` are available. Use `hc` (`herdr-core`) rather than the older `herdr` TUI binary.

```bash
command -v hc && test -n "${HC_TERMINAL_SOCKET:-}"
```

If either check fails, report that `herdr-core` is unavailable and stop.

## 2. Prepare worktrees when needed

When each spawned session needs its own branch or isolated checkout in a `git dd` repository:

1. Check available disk space first (`df -h ~`) because monorepo worktrees are large.
2. Fetch the target branches without changing the main checkout.
3. Acquire one worktree per task with `git dd worktree-pool use --force -b <branch> <start-point>`.
4. Leave the main repository checkout completely untouched.

Load the `worktree-pool` skill if you need the full pool rules or cleanup steps.

## 3. Spawn each Pi session and register its sidebar space

Use the bundled `scripts/spawn_space.py` script (resolved relative to this skill directory):

```bash
python3 scripts/spawn_space.py spawn \
  --name pr-227126 \
  --label "PR #227126 correlated" \
  --cwd /home/bits/dd/dd-source \
  --extra-label pr=dd-source#227126 \
  --prompt "<full context and task prompt>"
```

Follow these rules for every spawned session:

- Set `--cwd` to the main repository path (for example `/home/bits/dd/dd-source` or `/home/bits/dd/logs-backend`). Herdr.app groups sidebar entries by `folder` and terminal `cwd`, and Pi stores session history by its startup directory.
- When a task uses an isolated worktree, tell the spawned Pi session the exact worktree path in its prompt and instruct it to keep the main repository checkout untouched.
- Give every session a clear, self-contained prompt that includes the PR or task context, relevant prior findings, whether to stay read-only until the user joins, and instructions not to spawn further subagents unless requested.
- Pass `PATH` through to `pi` (the helper script does this automatically) so the spawned Pi process finds `node`. Pi loads models and auth through the standard `~/.pi/agent` path configured by setup.
- `spawn_space.py` defaults to `--model gemini-4-neon` (override with `--model <pattern>`).
- Start terminals with `--bg --outlive-parent --no-notify --no-parent` (the helper script sets these) so they stay alive for the user and do not spam parent notes.

## 4. Handle trust prompts and verify startup

The helper script waits up to 45 seconds for Pi to become idle before sending the prompt.

- If the script exits with code `2`, Pi is `blocked` on a dialog (usually the project trust prompt). Inspect it with `hc read <name> --lines 40` and ask the user before sending keys (`hc keys <name> enter`).
- After all launches finish, verify live status with `hc ls` and report a compact table of terminal address, space name, start directory, assigned worktree, and status.

## 5. Remove spawned spaces when asked

To tear down spawned spaces and their terminals cleanly:

```bash
python3 scripts/spawn_space.py remove \
  --label "PR #227126 correlated" \
  --terminal pr-227126
```

Do not remove spaces or terminals that this session did not create unless the user explicitly asks. Release any associated `git dd` worktrees only when the user says they are no longer needed.
