/** Host half: the editor route and its language server manager. */
import { handleEditorRequest, ROUTE_PATH } from "./host/route.ts";
import { LspManager } from "./host/lsp.ts";
import type { HostContext } from "./host/workspace.ts";

/** Host services this plugin waits for. */
export const inject = ["connection", "sessions"];

/** The Host services this plugin needs. */
export interface EditorHostContext extends HostContext {
  readonly connection: {
    readonly fetch: {
      register(route: {
        readonly path: string;
        readonly methods: readonly string[];
        readonly requestBody: "buffered" | "streaming";
        readonly fetch: (request: Request) => Promise<Response>;
      }): () => Promise<void>;
    };
  };
  effect(setup: () => () => void, name: string): void;
}

/** Register the authenticated editor route for the plugin's lifetime. */
export function apply(ctx: EditorHostContext): void {
  const lsp = new LspManager();
  ctx.effect(() => {
    const remove = ctx.connection.fetch.register({
      path: ROUTE_PATH,
      methods: ["POST"],
      requestBody: "buffered",
      fetch: (request) => handleEditorRequest(ctx, lsp, request),
    });
    return () => {
      void remove();
      lsp.dispose();
    };
  }, "amirreza-sidebar-editor: route");
}