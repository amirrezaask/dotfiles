import css from "./theme.css";

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: {
      id: string;
      factory(): { apply(ctx: ClientContext): void };
    }): void;
  };
};

type ClientContext = {
  effect(setup: () => () => void, name: string): void;
};

window.__ModuleLoader__.load({
  id: "@local/amirreza-ui-claude-theme",
  factory() {
    return {
      apply(ctx) {
        ctx.effect(() => {
          const style = document.createElement("style");
          style.dataset.claudeTheme = "";
          style.textContent = css;
          document.head.append(style);
          return () => style.remove();
        }, "claude theme: stylesheet");
      },
    };
  },
});
