import { animate } from "motion/mini";

type ClientContext = {
  effect(setup: () => () => void, name: string): void;
};

declare const window: Window & {
  __ModuleLoader__: {
    load(plugin: { id: string; factory(): { apply(ctx: ClientContext): void } }): void;
  };
};

function installAnimations() {
  const reducedMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
  const active = new Map<HTMLElement, ReturnType<typeof animate>>();

  function onToggle(event: ToggleEvent) {
    const element = event.target;

    if (!(element instanceof HTMLElement)) return;

    const preset = element.dataset.dshAnimateIn;

    if (preset !== "dialog" && preset !== "popover") return;

    active.get(element)?.cancel();
    active.delete(element);

    if (event.newState !== "open" || reducedMotion.matches) return;

    const keyframes =
      preset === "dialog"
        ? { opacity: [0, 1], scale: ["0.97", "1"] }
        : { opacity: [0, 1], translate: ["0 6px", "0 0"] };

    // Motion commits final keyframes inline; restore the element's own styles on finish.
    const original = Object.keys(keyframes).map((name) => ({
      name,
      value: element.style.getPropertyValue(name),
      priority: element.style.getPropertyPriority(name),
    }));

    const animation = animate(element, keyframes, {
      duration: preset === "dialog" ? 0.18 : 0.14,
      ease: [0.2, 0.75, 0.25, 1],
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

  function cancelAnimations() {
    for (const animation of active.values()) animation.cancel();
    active.clear();
  }

  // Native dialog and popover beforetoggle events don't bubble. Capture only opted-in surfaces.
  document.addEventListener("beforetoggle", onToggle, true);
  reducedMotion.addEventListener("change", cancelAnimations);

  return () => {
    document.removeEventListener("beforetoggle", onToggle, true);
    reducedMotion.removeEventListener("change", cancelAnimations);
    cancelAnimations();
  };
}

window.__ModuleLoader__.load({
  id: "@local/dsh-core-animations",
  factory() {
    return {
      apply(ctx) {
        ctx.effect(installAnimations, "core animations: entrance presets");
      },
    };
  },
});
