# Pi configuration

Pi uses its standard `~/.pi/agent` path. Setup symlinks it to `~/config/ai/pi` for the base configuration or `~/config/ai/pi/.generated/<name>` for a named profile.

## Machine configuration

Run setup from the repository root with Python 3.9 or newer and Git installed:

```sh
./setup.sh                 # Reuse the saved selection; first run uses the base directory
./setup.sh --profile=work  # Generate and select a profile
./setup.sh --profile=none  # Link the base directory; generate nothing
```

Setup discovers profiles from the directories under `ai/pi/profiles/`. Add a directory to add a profile. Its files override base files at the same relative paths:

```text
ai/pi/
├── settings.json
├── pi-blackhole/pi-blackhole-config.json
└── profiles/work/
    ├── settings.json
    └── pi-blackhole/pi-blackhole-config.json
```

New files and nested directories work the same way. A profile file without a matching base file is included as-is. No Python changes are needed.

Setup remembers the selection in the ignored `ai/pi/.setup-profile` file and updates the `~/.pi/agent` symlink. Restart Pi after switching profiles. Shells, extensions, and other tools use the same standard path.

When migrating from the environment override, run `unset PI_CODING_AGENT_DIR` in existing shells before starting Pi. New shells no longer set it. Setup refuses to replace an existing file or real directory at `~/.pi/agent`. Move that path aside first to preserve any credentials, sessions, or other local state, then rerun setup.

## Overlay rules

- JSON objects merge recursively.
- JSON arrays append profile entries to base entries.
- Other JSON values replace the base value.
- Other file types replace the whole file when the profile supplies one.

The same rules apply to every file. There are no settings-specific merge rules or path rewrites. Paths outside the agent directory use `~/...` in the configuration so they work from both base and profile directories.

Inherited JSON files are written as separate files so Pi can update them without changing the base. Other inherited files link to the source, keeping shared resources and their imports in their original locations. To customize one of those files for a profile, add a replacement at the matching profile path.

## Source files and local state

Setup inherits tracked files and non-ignored new files under `ai/pi/`, excluding `profiles/` and `.generated/`. Git's ignore rules keep credentials, sessions, caches, and other local state out of the source set. Keep new runtime files ignored as well.

Regeneration overwrites generated config files. Keep durable profile changes in `profiles/<name>/`. Setup records generated filenames in `.generated/<name>/.generated-files.json` so it can remove obsolete files without deleting unrelated profile state.

Base and profiles have separate credentials and history. Setup does not copy ignored state or migrate logins. Switching back to base leaves profile directories intact. There are no automatic backups.

Base setup does not rewrite configuration. Settings changed through Pi persist normally in the base files. If profile generation is interrupted, rerun setup with that profile selected.

## Current work profile

The base MCP list is empty. The eight current servers, including Gmail, Google Workspace, Atlassian, and Slack, live in `profiles/work/mcp.json`. Set `"enabled": false` on an entry to disable it.

Work adds SQL/Substrait and other work skills, plus the two local Datadog packages. Skills use Pi's normal `skills` setting; an entry such as `"-~/config/ai/shared/skills/draft-pr"` excludes a base skill.

Work also adds the `worktree-pool` skill and its workflow instructions through `profiles/work/APPEND_SYSTEM.md`. The base uses ordinary Git guidance. Pi's project-level `.pi/APPEND_SYSTEM.md`, when present and trusted, takes precedence over the agent-directory append file.

Work inherits Blackhole's base settings. Model overrides belong in `profiles/work/pi-blackhole/pi-blackhole-config.json`, for example:

```json
{
  "observerModel": {
    "provider": "your-work-provider",
    "id": "your-worker-model"
  }
}
```

`reflectorModel` and `dropperModel` work the same way. Unchanged fields remain inherited.

Project settings, package-provided skills, and Pi's other discovery locations still apply. Blackhole's project, environment, and session overrides also remain effective.

## Direnv for agent shell commands

The `direnv.ts` extension wraps Pi's Bash tool with its built-in execution backend. Each command refreshes direnv for the tool's working directory. Successful `cd` calls also refresh it, so `cd /path/to/repo && make test` uses that repo's approved environment. Leaving a directory unloads its environment. Commands keep Pi's normal streaming, truncation, timeout, and cancellation behavior.

Install `direnv` on each machine where Pi runs. Approve each `.envrc` yourself with `direnv allow`. The extension keeps direnv's normal blocked-file behavior and error messages. It never grants approval. If direnv is missing, Bash commands run normally.

The environment applies only to the command's shell and its children. Pi's own environment and extension `pi.exec` calls stay unchanged. The hook handles ordinary `cd` calls in the Bash tool. Separately launched shells, `builtin cd`, `pushd`, and `popd` do not trigger this hook. Typed `!` and `!!` commands retain Pi's existing behavior.

Once this extension is in your active config, run `/reload` in an existing Pi session. New sessions load it automatically.

## Undo a conversation turn

Run `/reload` once in an existing Pi session to load the command. New sessions load it automatically.

Run `/undo` to rewind the active conversation to before your latest prompt. Pi removes that prompt and its responses and tool results from active context, then puts the prompt text back in the editor. Edit and submit it to continue on a new branch. Repeated `/undo` commands rewind earlier prompts.

The old turn remains recoverable through `/tree` in the same session. The rewind survives a restart. File changes, Git operations, and other tool effects remain unchanged.

Wait for Pi to finish before running `/undo`, or press Escape to stop it first. Queued prompts also block undo. Prompt images remain in the old branch; reattach them before resending the restored text.

Changes apply on machines with this version of the configuration. Existing remote sessions need the updated extension and `/reload` too.

## Fork into another Herdr pane

Run `/reload` once, then `/herdr-fork` in a Herdr-managed Pi terminal. The command opens a pane to the right of that terminal on the same machine and in the same working directory. This also works in a connected workspace.

The extension saves a separate copy of the active conversation branch before requesting the pane. The original conversation stays open and unchanged. Both panes share working files. The new pane waits for your next prompt.

Keep either custom Herdr layout open so its `board-navigation` bridge can receive the request. The source machine needs this extension and `herdr-app/mods/board-navigation/fork/protocol.js`. Existing remote sessions also need `/reload`. The bridge uses the source Pi's Node binary and login shell, so workspace tools can load from their usual shell configuration. macOS and Linux with a POSIX login shell are supported.

Wait for Pi to finish and clear queued prompts before forking. Plain SSH sessions outside Herdr's terminal management are unsupported. Requests expire after 30 seconds. If confirmation fails, check Herdr before retrying because a pane may already have opened. The saved copy remains available through `/resume`. A small `.herdr-fork-claim` file beside that copy prevents duplicate launches across view reloads and connected screens.

## Tests

```sh
node --test ai/pi/tests/*.test.mjs
```

Run from the config repository root. Extension tests use the installed Pi package and isolated session histories. Direnv tests use temporary projects and a separate approval store; install `direnv` to run them. They do not run a model or modify your saved conversations.

Setup tests run separately with Python's standard-library `unittest` runner. Tests use small example inputs and temporary Git repositories, plus one Python CLI smoke test. They do not load your real Pi configuration or require Pi, Node.js, or Zsh:

```sh
python3 -m unittest discover -s ai/pi/tests -p 'test_*.py' -v
```
