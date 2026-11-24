/** Whole-interface zoom for the Desktop shell: Command/Control +, -, and 0 scale the document root. */
import { clampZoom, DEFAULT_ZOOM, stepZoom, zoomAction } from "./zoom.ts";

/** Profile entry id; also the settings namespace carrying the saved level. */
const ENTRY_ID = "amirreza-ui-zoom";

/** Settings section this plugin owns. */
type ZoomSettings = {
  /** Saved whole-interface zoom level. */
  zoom?: number;
};

/** Sync state of one settings namespace. */
type ConfigFormSnapshot<T> = {
  status: "loading" | "ready" | "unavailable";
  value: T | undefined;
};

/** Client-side settings namespace shared with the Host Config. */
type ConfigForm<T> = {
  getSnapshot(): ConfigFormSnapshot<T>;
  subscribe(listener: () => void): () => void;
  set(field: string, value: unknown): Promise<boolean>;
};

type ClientContext = {
  effect(setup: () => void | (() => void), label?: string): void;
  inject(deps: string[], callback: (scope: { configForms: { get<T>(entryId: string): ConfigForm<T> } }) => void): void;
};

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(): { inject: string[]; apply(ctx: ClientContext): void };
    }): void;
  };
};

/** Apply one level to the document root; the unscaled level removes the override. */
function renderZoom(level: number): void {
  const root = document.documentElement;

  if (level === DEFAULT_ZOOM) root.style.removeProperty("zoom");
  else root.style.zoom = String(level);
}

window.__ModuleLoader__.load({
  id: "@local/amirreza-ui-zoom",
  factory() {
    return {
      inject: [],
      apply(ctx) {
        // Web keeps the browser's own zoom; only the Desktop shell needs this.
        const marker = document.documentElement.dataset.platform;

        if (marker === undefined) return;

        const mac = /darwin|mac|iphone|ipad/i.test(marker);
        let level = DEFAULT_ZOOM;
        let adjusted = false;
        let form: ConfigForm<ZoomSettings> | undefined;

        const setLevel = (next: number): void => {
          level = next;
          renderZoom(next);
        };

        ctx.inject(["configForms"], (scope) => {
          form = scope.configForms.get<ZoomSettings>(ENTRY_ID);

          const adopt = (): void => {
            if (adjusted) return;

            const snapshot = form?.getSnapshot();

            if (snapshot?.status !== "ready" || snapshot.value === undefined) return;

            setLevel(clampZoom(snapshot.value.zoom));
          };

          ctx.effect(() => {
            adopt();

            return form?.subscribe(adopt);
          }, "amirreza-ui-zoom: saved level");
        });

        ctx.effect(() => {
          const onKeyDown = (event: KeyboardEvent): void => {
            const action = zoomAction(event, mac);

            if (action === null) return;

            // Consume the gesture before the bundled font-size actions see it.
            event.preventDefault();
            event.stopImmediatePropagation();

            const next = action === "reset" ? DEFAULT_ZOOM : stepZoom(level, action === "in" ? 1 : -1);

            if (next === level) return;

            adjusted = true;
            setLevel(next);
            void form?.set("zoom", next).catch(() => undefined);
          };

          window.addEventListener("keydown", onKeyDown, true);

          return () => window.removeEventListener("keydown", onKeyDown, true);
        }, "amirreza-ui-zoom: shortcuts");
      },
    };
  },
});
