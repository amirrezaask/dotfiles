/** Monaco setup: worker, bundled styles, and the DSH theme. */
import * as monaco from "monaco-editor";
import workerSource from "virtual:editor-worker";
import cssSource from "virtual:editor-css";

let started = false;
let workerUrl: string | undefined;

/** Read one DSH design token with a fallback. */
function token(name: string, fallback: string): string {
  const value = getComputedStyle(document.documentElement).getPropertyValue(name).trim();
  return value === "" ? fallback : value;
}

/** Whether the interface currently uses its dark palette. */
function darkMode(): boolean {
  const scheme = getComputedStyle(document.documentElement).colorScheme;
  if (scheme.includes("dark")) return true;
  if (scheme.includes("light")) return false;
  return matchMedia("(prefers-color-scheme: dark)").matches;
}

/** Define the editor theme from the current DSH tokens. */
export function applyTheme(): void {
  const dark = darkMode();
  const background = token("--dsw-alias-bg-base", dark ? "#171717" : "#ffffff");
  const foreground = token("--dsw-alias-label-primary", dark ? "#ededed" : "#171717");
  const muted = token("--dsw-alias-label-tertiary", dark ? "#8f8f8f" : "#8f8f8f");
  const secondary = token("--dsw-alias-label-secondary", dark ? "#b4b4b4" : "#525252");
  const border = token("--dsw-alias-border-l2", dark ? "#2e2e2e" : "#e5e5e5");
  const layer = token("--dsw-alias-bg-layer-1", dark ? "#202020" : "#ffffff");
  const selection = token("--dsw-alias-bg-document-selection", dark ? "#264f78" : "#add6ff");
  const accent = token("--dsw-alias-state-business-primary", "#4176e6");
  monaco.editor.defineTheme("dsh-sidebar-editor", {
    base: dark ? "vs-dark" : "vs",
    inherit: true,
    rules: [
      { token: "comment", foreground: muted.replace("#", "") },
      { token: "keyword", foreground: accent.replace("#", "") },
    ],
    colors: {
      "editor.background": background,
      "editor.foreground": foreground,
      "editorLineNumber.foreground": muted,
      "editorLineNumber.activeForeground": secondary,
      "editorCursor.foreground": accent,
      "editor.selectionBackground": selection,
      "editor.inactiveSelectionBackground": selection,
      "editor.lineHighlightBackground": layer,
      "editorWidget.background": layer,
      "editorWidget.border": border,
      "editorSuggestWidget.background": layer,
      "editorSuggestWidget.border": border,
      "editorSuggestWidget.selectedBackground": token("--dsw-alias-bg-layer-2", layer),
      "editorHoverWidget.background": layer,
      "editorHoverWidget.border": border,
      "editorIndentGuide.background1": border,
      "editorIndentGuide.activeBackground1": secondary,
      "editorGutter.background": background,
      "editorOverviewRuler.border": border,
      "scrollbarSlider.background": token("--dsw-alias-bg-mask-2", dark ? "#ffffff20" : "#00000020"),
      "scrollbarSlider.hoverBackground": token("--dsw-alias-bg-mask-1", dark ? "#ffffff30" : "#00000030"),
    },
  });
  monaco.editor.setTheme("dsh-sidebar-editor");
}

/** Inject Monaco's stylesheet and install the editor worker once. */
export function setupMonaco(): typeof monaco {
  if (started) return monaco;
  started = true;
  if (document.querySelector("style[data-amirreza-sidebar-editor]") === null) {
    const style = document.createElement("style");
    style.dataset.amirrezaSidebarEditor = "";
    style.textContent = cssSource;
    document.head.append(style);
  }
  workerUrl ??= URL.createObjectURL(new Blob([workerSource], { type: "text/javascript" }));
  const url = workerUrl;
  (self as unknown as { MonacoEnvironment?: unknown }).MonacoEnvironment = {
    getWorker: (): Worker => new Worker(url),
  };
  applyTheme();
  const observer = new MutationObserver(() => { applyTheme(); });
  observer.observe(document.documentElement, { attributes: true, attributeFilter: ["class", "style", "data-theme"] });
  matchMedia("(prefers-color-scheme: dark)").addEventListener("change", () => { applyTheme(); });
  return monaco;
}

/** The code font family DSH uses. */
export function codeFontFamily(): string {
  return token("--dsh-font-family-code", "ui-monospace, SFMono-Regular, Menlo, monospace");
}

/** The code font size DSH uses, floored for an editor. */
export function codeFontSize(): number {
  const raw = Number.parseFloat(token("--dsh-code-font-size", "13"));
  return Number.isFinite(raw) ? Math.max(12, raw) : 13;
}
