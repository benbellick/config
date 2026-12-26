import assert from "node:assert/strict";
import { test } from "node:test";
import { readFile } from "node:fs/promises";
import { pullRequestLink, savedPullRequests, selectedSession } from "../mods/session-prs/links.js";
import { pullRequestLink as taskPullRequestLink } from "../mods/taskwarrior-board/pull-requests.js";

const session = { agent: "pi", id: "conversation-a", machine: null, name: "Implementation" };
const other = { ...session, id: "conversation-b", name: "Investigation" };
const firstUrl = "https://github.com/owner/repo/pull/123";
const secondUrl = "https://github.com/owner/another/pull/456";
const terminal = (session, address = "t1", prs = []) => ({ address, state: "live", report: { app: "pi" }, foreground: { pid: 123 }, labels: { "taskwarrior.pi.session": JSON.stringify({ session, prs, pid: 123 }) } });
const savedEntry = links => ({ type: "custom", customType: "ben.saved-links", data: { links } });

for (const [name, validate] of [["Session", pullRequestLink], ["Task", taskPullRequestLink]]) {
  test(`${name} PR URLs normalize GitHub subpages and retain labels`, () => {
    assert.deepEqual(validate(` ${firstUrl}/files?diff=split#discussion-1 `), { url: firstUrl, title: "owner/repo#123" });
    assert.deepEqual(validate(`${firstUrl}/commits`, " Implementation "), { url: firstUrl, title: "Implementation" });
    for (const url of ["javascript:alert(1)", "http://github.com/owner/repo/pull/1", "https://github.com.evil/owner/repo/pull/1", "https://github.com@evil/owner/repo/pull/1", "https://other.example/owner/repo/pull/1", "https://github.com/owner/repo/issues/1", "https://github.com/owner/repo/pull/0", `${firstUrl}/unexpected`, "https://github.com/../repo/pull/1"]) {
      assert.throws(() => validate(url), /GitHub PR URL/);
    }
  });
}

test("PR lists use the current branch's latest saved links and survive serialization", () => {
  const initial = savedEntry([{ name: "PR: Implementation", url: firstUrl }]);
  const latest = savedEntry([{ name: "PR: Implementation", url: firstUrl }, { name: "PR: Investigation", url: secondUrl }]);
  const branch = [initial, { type: "message" }, latest];
  assert.deepEqual(savedPullRequests(JSON.parse(JSON.stringify(branch))), [
    { url: firstUrl, title: "Implementation" }, { url: secondUrl, title: "Investigation" },
  ]);
  assert.deepEqual(savedPullRequests([initial]), [{ url: firstUrl, title: "Implementation" }]);
  assert.deepEqual(savedPullRequests([...branch, savedEntry([])]), []);
  assert.deepEqual(savedPullRequests([]), []);
});

test("PR projection deduplicates URLs and leaves non-PR bookmarks alone", () => {
  const links = [
    { name: "Documentation", url: "https://example.com/docs" },
    { name: "PR: Original", url: firstUrl },
    { name: "PR: Updated label", url: "https://github.com/OWNER/REPO/pull/123/files" },
    { name: "Bad link", url: "javascript:alert(1)" },
  ];
  const before = structuredClone(links);
  assert.deepEqual(savedPullRequests([savedEntry(links)]), [{ url: "https://github.com/OWNER/REPO/pull/123", title: "Updated label" }]);
  assert.deepEqual(links, before);
  assert.throws(() => savedPullRequests([savedEntry(null)]), /invalid format/);
});

test("session selection follows local or remote terminals and rejects stale or unrelated labels", () => {
  const one = terminal(session), two = terminal(other, "t2");
  assert.equal(selectedSession({ terminal: "t1" }, [], [one, two]).id, session.id);
  assert.equal(selectedSession({ terminal: "t2" }, [], [one, two]).id, other.id);
  assert.equal(selectedSession({ terminal: "t1", shown: "t2" }, [], [one, two]).id, other.id);
  assert.equal(selectedSession(null, [{ address: "t2", focused: true }], [one, two]).id, other.id);
  for (const change of [{ foreground: { pid: 999 } }, { state: "exited" }, { labels: {} }, { report: { app: "shell" } }, { labels: { "taskwarrior.pi.session": "bad JSON" } }]) {
    assert.equal(selectedSession({ terminal: "t1" }, [], [{ ...one, ...change }]), null);
  }
  assert.equal(selectedSession({ terminal: "remote/t1" }, [], [terminal(session, "remote/t1")]).id, session.id);
  assert.equal(selectedSession({ terminal: "shell" }, [{ address: "t1", focused: true }], [one]), null);
});

const moduleUrl = source => `data:text/javascript;base64,${Buffer.from(source).toString("base64")}`;
const nativeStubs = moduleUrl(`
  export class View {}
  export const environment = { focus: null, agents: [], terminals: [] };
  function element(kind) {
    const tree = { kind, properties: {}, handlers: {}, children: [] };
    const proxy = new Proxy({}, { get(_target, name) {
      if (name === "tree") return tree;
      if (name === "child") return child => { tree.children.push(child); return proxy; };
      if (name === "children") return children => { tree.children.push(...children); return proxy; };
      if (name === "when") return (condition, callback) => condition ? callback(proxy) : proxy;
      return (...args) => { (name.startsWith("on_") ? tree.handlers : tree.properties)[name] = args; return proxy; };
    } });
    return proxy;
  }
  export const div = () => element("div"), h_flex = () => element("row"), v_flex = () => element("column");
  export const theme = () => ({}), focused = () => environment.focus, agents = () => environment.agents, terminals = () => environment.terminals;
`);
let source = await readFile(new URL("../mods/session-prs/main.js", import.meta.url), "utf8");
for (const name of ["gpui-kit", "gpui-base", "herdr"]) source = source.replace(`from "${name}"`, `from "${nativeStubs}"`);
source = source.replace('from "./links.js"', `from "${new URL("../mods/session-prs/links.js", import.meta.url).href}"`);
const { default: SessionPullRequests } = await import(moduleUrl(source));
const { environment } = await import(nativeStubs);
function elements(element) { return element?.tree ? [element.tree, ...element.tree.children.flatMap(elements)] : []; }
function byId(element, id) { return elements(element).find(node => node.properties.id?.[0] === id); }

test("the read-only PR panel switches conversations and only offers Open and Copy", () => {
  environment.terminals = [terminal(session, "t1", [pullRequestLink(firstUrl)]), terminal(other, "t2", [pullRequestLink(secondUrl)])];
  environment.focus = { terminal: "t1" };
  const panel = new SessionPullRequests();
  let view = panel.render();
  assert.ok(byId(view, "pr-0"));
  assert.equal(byId(view, "add-session-pr"), undefined);
  assert.equal(byId(view, "remove-pr-0"), undefined);
  const opened = [], copied = [];
  byId(view, "open-pr-0").handlers.on_click[0]({}, { open_url: url => opened.push(url) });
  byId(view, "copy-pr-0").handlers.on_click[0]({}, { write_to_clipboard: url => copied.push(url) });
  assert.deepEqual(opened, [firstUrl]);
  assert.deepEqual(copied, [firstUrl]);
  environment.focus = { terminal: "t2" };
  view = panel.render();
  byId(view, "open-pr-0").handlers.on_click[0]({}, { open_url: url => opened.push(url) });
  assert.equal(opened.at(-1), secondUrl);
  environment.focus = { terminal: "shell" };
  assert.equal(byId(panel.render(), "pr-0"), undefined);
});
