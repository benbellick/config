export const repositoryCacheKey = "work-groups.repositories.v1";
export const repositoryLocation = entry => JSON.stringify([entry.machine ?? null, entry.cwd]);

/** Canonical clone address without credentials, transport, or the optional .git suffix. */
export function repositoryOrigin(value) {
  value = value.trim().replace(/[?#].*$/, "");
  let host, path;
  const url = /^(https?|ssh|git):\/\/(?:[^/]*@)?([^/]+)\/(.+)$/i.exec(value);
  const scp = /^(?:[^/@:]+@)?([^/:]+):(.+)$/.exec(value);
  if (url) {
    const protocol = url[1].toLowerCase();
    host = url[2].toLowerCase();
    const defaults = { https: ":443", http: ":80", ssh: ":22", git: ":9418" };
    if (host.endsWith(defaults[protocol])) host = host.slice(0, -defaults[protocol].length);
    path = url[3];
  } else if (scp && !value.includes("://")) {
    host = scp[1].toLowerCase();
    path = scp[2];
  } else return null;
  path = path.replace(/^\/+|\/+$/g, "").replace(/\.git$/i, "");
  if (!host || !path) return null;
  if (host === "github.com") path = path.toLowerCase();
  return `${host}/${path}`;
}

function localRepositoryName(common) {
  const path = common.replace(/\/+$/, "").replace(/\/(?:\.git|\.bare)$/, "");
  return path.split("/").pop().replace(/\.git$/, "");
}

/** Read Git on the session's machine, including a linked worktree's common repository. */
export async function lookupRepository(exec, entry) {
  const options = { cwd: entry.cwd, on: entry.machine ?? null, timeout: 3000 };
  const common = await exec("git", ["rev-parse", "--path-format=absolute", "--git-common-dir", "--show-toplevel", "--git-dir"], options);
  if (common.code !== 0) {
    if (/not a git repository/i.test(common.stderr)) return null;
    throw new Error("Repository lookup is unavailable.");
  }
  const [directory, root, gitDirectory] = common.stdout.trim().split("\n");
  if (![directory, root, gitDirectory].every(value => value?.startsWith("/"))) throw new Error("Git did not return absolute repository and worktree directories.");
  const origin = await exec("git", ["config", "--get", "remote.origin.url"], options);
  if (origin.code !== 0 && origin.code !== 1) throw new Error("Repository origin is unavailable.");
  const remote = origin.code === 0 ? repositoryOrigin(origin.stdout) : null;
  const branch = await exec("git", ["symbolic-ref", "--quiet", "--short", "HEAD"], options);
  if (branch.code !== 0 && branch.code !== 1) throw new Error("Worktree branch is unavailable.");
  let head = null;
  if (branch.code === 1) {
    const revision = await exec("git", ["rev-parse", "--short", "HEAD"], options);
    if (revision.code !== 0) throw new Error("Worktree revision is unavailable.");
    head = revision.stdout.trim();
  }
  return {
    id: remote || JSON.stringify([entry.machine ?? null, directory]),
    name: remote ? remote.split("/").pop() : localRepositoryName(directory),
    worktree: { root, isMain: directory === gitDirectory, branch: branch.code === 0 ? branch.stdout.trim() : null, head },
  };
}
