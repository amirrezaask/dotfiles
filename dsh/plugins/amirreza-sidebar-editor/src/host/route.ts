/** The one authenticated route the browser editor calls. */
import { EditorError, readTextFile, sessionRoot, statFile, worktreeInfo, writeTextFile, type HostContext } from "./workspace.ts";
import type { LspManager } from "./lsp.ts";
import type { JsonRpcMessage } from "./jsonrpc.ts";

/** Route path below the shared API channel. */
export const ROUTE_PATH = "/api/amirreza-sidebar-editor";

type Body = Record<string, unknown>;

/** One successful answer. */
function ok(value: unknown): Response {
  return Response.json({ ok: true, value });
}

/** One business failure the browser renders. */
function fail(code: string, message: string, status = 200): Response {
  return Response.json({ ok: false, error: { code, message } }, { status });
}

/**
 * Dispatch one editor request.
 * @param ctx - Host context carrying the Session store.
 * @param lsp - language server manager.
 * @param request - authenticated Fetch request.
 */
export async function handleEditorRequest(ctx: HostContext, lsp: LspManager, request: Request): Promise<Response> {
  if (request.method !== "POST") return new Response(null, { status: 405, headers: { allow: "POST" } });
  let body: Body;
  try {
    body = (await request.json()) as Body;
  } catch {
    return fail("request/not-json", "The request body is not JSON.", 400);
  }
  if (typeof body !== "object" || body === null || Array.isArray(body)) {
    return fail("request/invalid", "The request body must be an object.", 400);
  }
  const sessionId = body.sessionId;
  if (typeof sessionId !== "string" || sessionId === "") {
    return fail("session/required", "A sessionId is required.", 400);
  }
  try {
    const root = await sessionRoot(ctx, sessionId);
    switch (body.op) {
      case "worktree":
        return ok({ ...(await worktreeInfo(root)), sessionId });
      case "read":
        return ok(await readTextFile(root, String(body.path ?? "")));
      case "stat":
        return ok(await statFile(root, String(body.path ?? "")));
      case "write": {
        if (typeof body.content !== "string") return fail("file/content-required", "File content must be a string.");
        return ok(await writeTextFile(root, String(body.path ?? ""), body.content,
          typeof body.expectedMtimeMs === "number" ? body.expectedMtimeMs : undefined));
      }
      case "lsp": {
        const key = body.key;
        if (typeof key !== "string" || key === "") return fail("lsp/key-required", "A language server key is required.");
        if (body.action === "send") {
          const message = body.message as JsonRpcMessage | undefined;
          if (message === undefined || typeof message !== "object") return fail("lsp/message-required", "An LSP message is required.");
          await lsp.send(key, root, message);
          return ok(null);
        }
        if (body.action === "poll") {
          const answer = await lsp.poll(
            key,
            root,
            typeof body.cursor === "number" ? body.cursor : 0,
            typeof body.generation === "number" ? body.generation : -1,
            request.signal,
          );
          return ok(answer);
        }
        return fail("lsp/action-unknown", "Unknown LSP action.");
      }
      default:
        return fail("request/op-unknown", "Unknown editor operation.", 400);
    }
  } catch (error) {
    if (error instanceof EditorError) return fail(error.code, error.message);
    return fail("editor/internal", error instanceof Error ? error.message : String(error), 500);
  }
}

