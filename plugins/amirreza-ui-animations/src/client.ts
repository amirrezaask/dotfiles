import { animate } from "motion/mini";

type ClientContext = {
  effect(setup: () => () => void, name: string): void;
  reflect: { provide(name: "uiAnimations", animations: Animations): void };
};

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: { id: string; factory(): { apply(ctx: ClientContext): void } }): void;
  };
};

type Preset = "dialog" | "drawer" | "drawer-left" | "popover" | "disclosure";

type Animations = {
  play(preset: Preset, element: HTMLElement): void;
};

function installAnimations(): { animations: Animations; dispose: () => void } {
  const reducedMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
  const active = new Map<HTMLElement, ReturnType<typeof animate>>();

  function animateEntrance(element: HTMLElement, preset: Preset, opening: boolean) {
    active.get(element)?.cancel();
    active.delete(element);

    if (!opening || reducedMotion.matches) return;

    const keyframes =
      preset === "dialog"
        ? { opacity: [0, 1], scale: ["0.97", "1"] }
        : preset === "drawer"
          ? { opacity: [0, 1], translate: ["100% 0", "0 0"] }
          : preset === "drawer-left"
            ? { opacity: [0, 1], translate: ["-100% 0", "0 0"] }
            : {
                opacity: [0, 1],
                translate: [preset === "disclosure" ? "0 -4px" : "0 6px", "0 0"],
              };

    // Motion commits final keyframes inline; restore the element's own styles on finish.
    const original = Object.keys(keyframes).map((name) => ({
      name,
      value: element.style.getPropertyValue(name),
      priority: element.style.getPropertyPriority(name),
    }));

    const animation = animate(element, keyframes, {
      duration:
        preset === "dialog"
          ? 0.18
          : preset === "drawer" || preset === "drawer-left"
            ? 0.24
            : 0.14,
      ease:
        preset === "drawer" || preset === "drawer-left"
          ? [0.32, 0.72, 0, 1]
          : [0.2, 0.75, 0.25, 1],
    });

    active.set(element, animation);
    void animation.then(() => {
      if (active.get(element) !== animation) return;

      active.delete(element);

      for (const { name, value, priority } of original) {
        element.style.setProperty(name, value, priority);
      }
    });
  }

  function onToggle(event: ToggleEvent) {
    const element = event.target;

    if (!(element instanceof HTMLElement)) return;

    const preset = element.dataset.dshAnimateIn;

    if (
      preset === "dialog" ||
      preset === "drawer" ||
      preset === "drawer-left" ||
      preset === "popover"
    ) {
      animateEntrance(element, preset, event.newState === "open");
    }
  }

  function onDisclosure(event: ToggleEvent) {
    const element = event.target;

    if (!(element instanceof HTMLDetailsElement) || element.dataset.dshAnimateIn !== "disclosure")
      return;

    const content = element.querySelector(":scope > [data-dsh-disclosure-content]");

    if (content instanceof HTMLElement) animateEntrance(content, "disclosure", element.open);
  }

  function cancelAnimations() {
    for (const animation of active.values()) animation.cancel();
    active.clear();
  }

  // Native dialog and popover beforetoggle events don't bubble. Capture only opted-in surfaces.
  document.addEventListener("beforetoggle", onToggle, true);
  document.addEventListener("toggle", onDisclosure, true);
  reducedMotion.addEventListener("change", cancelAnimations);

  return {
    animations: {
      play(preset, element) {
        animateEntrance(element, preset, true);
      },
    },
    dispose() {
      document.removeEventListener("beforetoggle", onToggle, true);
      document.removeEventListener("toggle", onDisclosure, true);
      reducedMotion.removeEventListener("change", cancelAnimations);
      cancelAnimations();
    },
  };
}

window.__ModuleLoader__.load({
  id: "@local/amirreza-ui-animations",
  factory() {
    return {
      apply(ctx) {
        ctx.effect(() => {
          const installed = installAnimations();

          ctx.reflect.provide("uiAnimations", installed.animations);

          return installed.dispose;
        }, "core animations: entrance presets");
      },
    };
  },
});
