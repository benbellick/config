export const requestLabel = "ben.pi-fork-request";
export const resultLabel = "ben.pi-fork-result";
export const requestLifetime = 30_000;

const sessionId = value => typeof value === "string" && /^[a-zA-Z0-9][a-zA-Z0-9._-]{0,127}$/.test(value);
const absolutePath = value => typeof value === "string" && value.startsWith("/") && value.length <= 8192 && !/[\x00-\x1f\x7f]/.test(value);

export function parseForkRequest(value, now = Date.now()) {
  try {
    if (typeof value !== "string" || value.length > 32_768) return null;
    const request = JSON.parse(value);
    if (request?.version !== 1 || !/^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(request.id)) return null;
    if (!Number.isFinite(request.createdAt) || now - request.createdAt > requestLifetime || request.createdAt > now + 5000) return null;
    if (!Number.isSafeInteger(request.sourcePid) || request.sourcePid <= 0) return null;
    if (!sessionId(request.sourceSessionId) || !sessionId(request.forkSessionId) || request.sourceSessionId === request.forkSessionId) return null;
    if (![request.sourceFile, request.forkFile, request.cwd, request.nodeExecutable, request.loginShell].every(absolutePath) || request.sourceFile === request.forkFile) return null;
    if (!/\/node(?:js)?$/.test(request.nodeExecutable) || !/\/(?:ba|da|a|k|z)?sh$/.test(request.loginShell)) return null;
    return request;
  } catch {
    return null;
  }
}

export function parseForkResult(value, id) {
  try {
    const result = JSON.parse(value);
    if (result?.version !== 1 || result.id !== id || !["opened", "error"].includes(result.status)) return null;
    return result;
  } catch {
    return null;
  }
}
