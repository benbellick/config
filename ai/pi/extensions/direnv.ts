import { createBashTool, type ExtensionAPI } from "@earendil-works/pi-coding-agent";

const direnvHook = `
if command -v direnv >/dev/null 2>&1; then
  __pi_direnv_refresh() {
    local environment
    environment="$(command direnv export bash)" || return
    eval "$environment"
  }
  cd() {
    builtin cd "$@" || return
    __pi_direnv_refresh
  }
  __pi_direnv_refresh
fi
`;

/** Loads direnv for Bash tool commands and refreshes it after successful cd calls. */
export default function direnv(pi: ExtensionAPI) {
  const options = {
    spawnHook: ({ command, ...context }) => ({ ...context, command: `${direnvHook}\n${command}` }),
  } satisfies NonNullable<Parameters<typeof createBashTool>[1]>;

  pi.registerTool({
    ...createBashTool(process.cwd(), options),
    execute(id, params, signal, onUpdate, ctx) {
      return createBashTool(ctx.cwd, options).execute(id, params, signal, onUpdate, ctx);
    },
  });
}
