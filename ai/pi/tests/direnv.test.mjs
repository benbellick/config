import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import { mkdtempSync, mkdirSync, realpathSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import test from "node:test";

const packageRoot = process.env.PI_PACKAGE_ROOT ?? join(execFileSync("npm", ["root", "-g"], { encoding: "utf8" }).trim(), "@earendil-works/pi-coding-agent");
const { loadExtensions, createExtensionRuntime } = await import(pathToFileURL(join(packageRoot, "dist/core/extensions/loader.js")));
const extensionPath = fileURLToPath(new URL("../extensions/direnv.ts", import.meta.url));
const hasDirenv = spawnSync("direnv", ["version"]).status === 0;
const shellQuote = value => `'${value.replaceAll("'", "'\\''")}'`;

async function fixture(t) {
  const root = realpathSync(mkdtempSync(join(tmpdir(), "pi-direnv-")));
  const config = join(root, "config"), data = join(root, "data");
  mkdirSync(config); mkdirSync(data);
  const previous = { ...process.env };
  process.env.DIRENV_CONFIG = config;
  process.env.XDG_DATA_HOME = data;
  delete process.env.DIRENV_DIR;
  delete process.env.DIRENV_DIFF;
  delete process.env.DIRENV_FILE;
  delete process.env.DIRENV_WATCHES;
  delete process.env.PI_DIRENV_TEST;
  t.after(() => {
    for (const key of Object.keys(process.env)) if (!(key in previous)) delete process.env[key];
    Object.assign(process.env, previous);
    rmSync(root, { recursive: true, force: true });
  });
  const runtime = createExtensionRuntime();
  const loaded = await loadExtensions([extensionPath], root, undefined, runtime);
  assert.deepEqual(loaded.errors, []);
  const tool = loaded.extensions[0].tools.get("bash").definition;
  const context = cwd => ({ cwd, sessionManager: { getSessionId: () => "direnv-test", getSessionFile: () => undefined } });
  return {
    root, tool,
    directory(name, environment, approved = true) {
      const directory = join(root, name);
      mkdirSync(directory, { recursive: true });
      if (environment !== undefined) {
        writeFileSync(join(directory, ".envrc"), environment);
        if (approved) execFileSync("direnv", ["allow", directory], { stdio: "pipe" });
      }
      return directory;
    },
    async run(command, cwd = root, options = {}) {
      try {
        const result = await tool.execute("test-call", { command, timeout: options.timeout }, options.signal, options.onUpdate, context(cwd));
        return { output: result.content.filter(part => part.type === "text").map(part => part.text).join("\n"), failed: Boolean(result.isError), result };
      } catch (error) {
        return { output: error.message, failed: true };
      }
    },
  };
}

test("the extension preserves normal shell commands when direnv is unavailable", async t => {
  const { run, root } = await fixture(t);
  process.env.PATH = root;
  const result = await run("printf 'normal output'; printf 'stderr output' >&2; exit 7");
  assert.equal(result.failed, true);
  assert.match(result.output, /normal output/);
  assert.match(result.output, /stderr output/);
  assert.match(result.output, /code 7/);
});

test("Bash loads the approved environment for each execution context without changing Pi's environment", { skip: !hasDirenv }, async t => {
  const { directory, run } = await fixture(t);
  const first = directory("first repo's files", "export PI_DIRENV_TEST=first\n");
  const second = directory("second", "export PI_DIRENV_TEST=second\n");
  for (const [cwd, expected] of [[first, "first"], [second, "second"], [first, "first"]]) {
    const result = await run('printf "value=%s" "$PI_DIRENV_TEST"', cwd);
    assert.equal(result.failed, false);
    assert.match(result.output, new RegExp(`value=${expected}`));
  }
  const concurrent = await Promise.all([first, second].map(cwd => run('printf "value=%s" "$PI_DIRENV_TEST"', cwd)));
  assert.match(concurrent[0].output, /value=first/);
  assert.match(concurrent[1].output, /value=second/);
  assert.equal(process.env.PI_DIRENV_TEST, undefined);
});

test("an inherited direnv environment is unloaded when the tool runs outside that project", { skip: !hasDirenv }, async t => {
  const { directory, run, root } = await fixture(t);
  const project = directory("inherited", "export PI_DIRENV_TEST=inherited\n");
  const inherited = JSON.parse(execFileSync("direnv", ["exec", project, process.execPath, "-e", `
    const keys = Object.keys(process.env).filter(key => key.startsWith("DIRENV_") || key === "PI_DIRENV_TEST");
    process.stdout.write(JSON.stringify(Object.fromEntries(keys.map(key => [key, process.env[key]]))));
  `], { encoding: "utf8", stdio: ["ignore", "pipe", "pipe"] }));
  Object.assign(process.env, inherited);
  assert.equal(process.env.PI_DIRENV_TEST, "inherited");
  const result = await run('printf "value=%s" "${PI_DIRENV_TEST-unset}"', root);
  assert.equal(result.failed, false);
  assert.match(result.output, /value=unset/);
  assert.equal(process.env.PI_DIRENV_TEST, "inherited");
});

test("successful cd calls load and unload environments, including parent lookup and subshell isolation", { skip: !hasDirenv }, async t => {
  const { root, directory, run } = await fixture(t);
  const project = directory("repo with 'quotes'", "export PI_DIRENV_TEST=project\n");
  const child = directory("repo with 'quotes'/src");
  const other = directory("other", "export PI_DIRENV_TEST=other\n");
  const result = await run([
    `cd ${shellQuote(child)} && printf 'child=%s\\n' "$PI_DIRENV_TEST"`,
    `(cd ${shellQuote(other)} && printf 'subshell=%s\\n' "$PI_DIRENV_TEST")`,
    `printf 'parent=%s\\n' "$PI_DIRENV_TEST"`,
    `cd ${shellQuote(root)} && printf 'outside=%s\\n' "\${PI_DIRENV_TEST-unset}"`,
    `cd ${shellQuote(project)} && printf 'reenter=%s\\n' "$PI_DIRENV_TEST"`,
  ].join("\n"));
  assert.equal(result.failed, false);
  for (const expected of ["child=project", "subshell=other", "parent=project", "outside=unset", "reenter=project"]) assert.ok(result.output.includes(expected), result.output);
});

test("failed cd retains the working directory, environment, and failure status", { skip: !hasDirenv }, async t => {
  const { directory, run } = await fixture(t);
  const project = directory("project", "export PI_DIRENV_TEST=project\n");
  const result = await run('cd /this-path-does-not-exist-pi-direnv && printf unexpected; printf "status=%s value=%s" "$?" "$PI_DIRENV_TEST"', project);
  assert.equal(result.failed, false);
  assert.match(result.output, /status=1 value=project/);
  assert.doesNotMatch(result.output, /unexpected/);
});

test("unapproved envrc files stay blocked and are never allowed by the extension", { skip: !hasDirenv }, async t => {
  const { directory, run } = await fixture(t);
  const project = directory("blocked", "export PI_DIRENV_TEST=must-not-load\n", false);
  for (let attempt = 0; attempt < 2; attempt++) {
    const result = await run('printf "value=%s" "${PI_DIRENV_TEST-unset}"', project);
    assert.match(result.output, /blocked/);
    assert.match(result.output, /value=unset/);
    assert.doesNotMatch(result.output, /value=must-not-load/);
  }
});

test("changing an approved envrc requires fresh approval", { skip: !hasDirenv }, async t => {
  const { directory, run } = await fixture(t);
  const project = directory("changed", "export PI_DIRENV_TEST=approved\n");
  assert.match((await run('printf "value=%s" "$PI_DIRENV_TEST"', project)).output, /value=approved/);
  writeFileSync(join(project, ".envrc"), "export PI_DIRENV_TEST=changed\n");
  const result = await run('printf "value=%s" "${PI_DIRENV_TEST-unset}"', project);
  assert.match(result.output, /blocked/);
  assert.match(result.output, /value=unset/);
});

test("Bash keeps streaming, nonzero exits, timeouts, and cancellation", { skip: !hasDirenv }, async t => {
  const { directory, run } = await fixture(t);
  const project = directory("project", "export PI_DIRENV_TEST=ready\n");
  const updates = [];
  const result = await run('printf "value=%s\\n" "$PI_DIRENV_TEST"; exit 23', project, { onUpdate: update => updates.push(update) });
  assert.equal(result.failed, true);
  assert.match(result.output, /value=ready/);
  assert.match(result.output, /code 23/);
  assert.ok(updates.some(update => update.content.some(part => part.text?.includes("value=ready"))));
  const timedOut = await run("sleep 10", project, { timeout: 0.2 });
  assert.equal(timedOut.failed, true);
  assert.match(timedOut.output, /timed out/);
  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), 200);
  try {
    const aborted = await run("sleep 10", project, { signal: controller.signal });
    assert.equal(aborted.failed, true);
    assert.match(aborted.output, /aborted/);
  } finally {
    clearTimeout(timer);
  }
});
