import { open, stat, realpath } from "node:fs/promises";
import { fileURLToPath } from "node:url";
import { validateSession } from "./sessions.js";

export async function readPiSession(file) {
  if (typeof file !== "string" || !file.startsWith("/") || !file.endsWith(".jsonl")) {
    throw new Error("Choose a Pi .jsonl session file using an absolute path.");
  }
  const handle = await open(file, "r");
  try {
    const buffer = Buffer.alloc(65536);
    const { bytesRead } = await handle.read(buffer, 0, buffer.length, 0);
    const text = buffer.subarray(0, bytesRead).toString("utf8");
    const newline = text.indexOf("\n");
    if (newline < 0) throw new Error("The file has no complete Pi session header.");
    const header = JSON.parse(text.slice(0, newline));
    if (header.type !== "session") throw new Error("This file is not a saved Pi session.");
    const session = validateSession({ agent: "pi", id: header.id, file, cwd: header.cwd, machine: null, name: `Pi · ${String(header.id).slice(0, 8)}` });
    if (!(await stat(session.cwd)).isDirectory()) throw new Error("The session working directory is not a directory.");
    return session;
  } finally {
    await handle.close();
  }
}

if (process.argv[1] && await realpath(process.argv[1]).catch(() => null) === fileURLToPath(import.meta.url)) {
  try {
    console.log(JSON.stringify(await readPiSession(process.argv[2])));
  } catch (error) {
    console.error(`Cannot read the saved session. ${error.message}`);
    process.exitCode = 1;
  }
}
