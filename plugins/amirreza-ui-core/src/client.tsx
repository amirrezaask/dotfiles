import { createComponents, type CoreUi } from "./components.js";
import css from "./core-ui.css";

type ClientContext = {
  reflect: { provide(name: "coreUi", components: CoreUi): void };
  effect(setup: () => () => void, name: string): void;
};

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(require: (id: "react") => typeof import("react")): {
        apply(ctx: ClientContext): void;
      };
    }): void;
  };
};

window.__ModuleLoader__.load({
  id: "@local/amirreza-ui-core",
  factory(require) {
    const components = createComponents(require("react"));

    return {
      apply(ctx) {
        ctx.effect(() => {
          const style = document.createElement("style");
          style.dataset.dshCoreUi = "";
          style.textContent = css;
          document.head.append(style);

          return () => style.remove();
        }, "core ui: component styles");
        ctx.reflect.provide("coreUi", components);
      },
    };
  },
});
