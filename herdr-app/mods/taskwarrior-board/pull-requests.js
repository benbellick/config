export function pullRequestLink(input, title = "") {
  const match = /^https:\/\/github\.com\/([\w.-]+)\/([\w.-]+)\/pull\/([1-9]\d*)(?:\/(?:files|commits|checks))?\/?(?:[?#][^\s]*)?$/i.exec(String(input).trim());
  if (!match || [match[1], match[2]].some(part => part === "." || part === "..")) {
    throw new Error("Enter a GitHub PR URL such as https://github.com/owner/repo/pull/123.");
  }
  if (typeof title !== "string") throw new Error("A PR label must be text.");
  return { url: `https://github.com/${match[1]}/${match[2]}/pull/${match[3]}`, title: title.trim() || `${match[1]}/${match[2]}#${match[3]}` };
}

export function parsePullRequestLinks(value) {
  if (!value) return [];
  try {
    const document = JSON.parse(value);
    if (document?.version !== 1 || !Array.isArray(document.prs)) throw new Error();
    return document.prs.map(pr => pullRequestLink(pr.url, pr.title));
  } catch {
    throw new Error("The existing PR field has an unsupported format. It has been left unchanged.");
  }
}

export function serializePullRequestLinks(prs) {
  const unique = new Map(prs.map(pr => {
    const link = pullRequestLink(pr.url, pr.title);
    return [link.url.toLowerCase(), link];
  }));
  // Taskwarrior can parse compact PR JSON as description text. Keep whitespace in the stored JSON.
  return unique.size ? JSON.stringify({ version: 1, prs: [...unique.values()] }, null, 2) : "";
}

export function linkedPullRequestState(task) {
  try { return { prs: parsePullRequestLinks(task.prs), error: "" }; }
  catch (error) { return { prs: [], error: error.message }; }
}
