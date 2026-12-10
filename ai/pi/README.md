# Pi configuration

The shell sets `PI_CODING_AGENT_DIR` to `~/config/ai/pi`. Extensions in `extensions/*.ts` load through `settings.json`.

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

Run from the config repository root. Tests use the installed Pi package and isolated session histories. They do not run a model or modify your saved conversations.
