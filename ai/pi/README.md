# Pi configuration

The shell sets `PI_CODING_AGENT_DIR` to `~/config/ai/pi`. Extensions in `extensions/*.ts` load through `settings.json`.

## Undo a conversation turn

Run `/reload` once in an existing Pi session to load the command. New sessions load it automatically.

Run `/undo` to rewind the active conversation to before your latest prompt. Pi removes that prompt and its responses and tool results from active context, then puts the prompt text back in the editor. Edit and submit it to continue on a new branch. Repeated `/undo` commands rewind earlier prompts.

The old turn remains recoverable through `/tree` in the same session. The rewind survives a restart. File changes, Git operations, and other tool effects remain unchanged.

Wait for Pi to finish before running `/undo`, or press Escape to stop it first. Queued prompts also block undo. Prompt images remain in the old branch; reattach them before resending the restored text.

Changes apply on machines with this version of the configuration. Existing remote sessions need the updated extension and `/reload` too.

## Tests

```sh
node --test ai/pi/tests/*.test.mjs
```

Run from the config repository root. Tests use the installed Pi package and isolated session histories. They do not run a model or modify your saved conversations.
