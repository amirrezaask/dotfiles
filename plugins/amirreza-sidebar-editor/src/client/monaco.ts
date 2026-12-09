/** Monaco setup: worker, bundled styles, and the Claude code theme. */
import * as monaco from "monaco-editor";
import workerSource from "virtual:editor-worker";
import cssSource from "virtual:editor-css";

let started = false;
let workerUrl: string | undefined;
let themeKey = "";

/** Read one design token from the body, where the Claude theme writes them. */
function token(name: string, fallback: string): string {
  const value = getComputedStyle(document.body).getPropertyValue(name).trim();
  return value === "" ? fallback : value;
}

/** A design token from the Claude editor palette. */
function color(name: string, fallback: string): string {
  return token("--claude-editor-" + name, fallback);
}

/** Monaco token rules want a foreground without the leading #. */
function bare(value: string): string {
  return value.replace(/^#/, "");
}

/** Whether the interface currently uses its dark palette. */
function darkMode(): boolean {
  const body = document.body;
  if (body.hasAttribute("data-ds-dark-theme")) return true;
  if (body.hasAttribute("data-ds-light-theme")) return false;
  const scheme = getComputedStyle(document.documentElement).colorScheme;
  if (scheme.includes("dark")) return true;
  if (scheme.includes("light")) return false;
  if (body.classList.contains("dark")) return true;
  if (body.classList.contains("light")) return false;
  return matchMedia("(prefers-color-scheme: dark)").matches;
}

/** The syntax half of the measured Claude chat code themes. */
function syntax(dark: boolean): {
  readonly punctuation: string;
  readonly comment: string;
  readonly keyword: string;
  readonly string: string;
  readonly regex: string;
  readonly number: string;
  readonly property: string;
  readonly attribute: string;
  readonly function: string;
  readonly variable: string;
  readonly parameter: string;
  readonly type: string;
} {
  return {
    punctuation: color("syntax-punctuation", dark ? "#d3d7de" : "#2b303b"),
    comment: color("syntax-comment", dark ? "#818898" : "#6e7687"),
    keyword: color("syntax-keyword", dark ? "#cc7bf4" : "#8100c2"),
    string: color("syntax-string", dark ? "#9be963" : "#008000"),
    regex: color("syntax-regex", dark ? "#96e35f" : "#078307"),
    number: color("syntax-number", dark ? "#5eeded" : "#008080"),
    property: color("syntax-property", dark ? "#f47b85" : "#b80a18"),
    attribute: color("syntax-attribute", dark ? "#f0757f" : "#bd0f1e"),
    function: color("syntax-function", dark ? "#70b8ff" : "#0051c2"),
    variable: color("syntax-variable", dark ? "#fbad60" : "#b34a00"),
    parameter: color("syntax-parameter", dark ? "#f7ab5f" : "#b84f05"),
    type: color("syntax-type", dark ? "#fbad60" : "#b34a00"),
  };
}

/** Define the editor theme from the current Claude tokens. */
export function applyTheme(): void {
  const dark = darkMode();
  const background = color("bg", dark ? "#1f1e1d" : "#f5f4ed");
  const foreground = color("fg", dark ? "#faf9f5" : "#141413");
  const gutter = color("gutter", dark ? "#818898" : "#6e7687");
  const gutterActive = color("gutter-active", dark ? "#c2c0b6" : "#3d3d3a");
  const line = color("line", dark ? "#ffffff0d" : "#1a1a1a0a");
  const selection = color("selection", dark ? "#faf9f52e" : "#14141324");
  const selectionInactive = color("selection-inactive", dark ? "#faf9f517" : "#14141312");
  const selectionHighlight = color("selection-highlight", dark ? "#faf9f51f" : "#14141317");
  const widgetBackground = color("widget-bg", dark ? "#30302e" : "#ffffff");
  const widgetForeground = color("widget-fg", dark ? "#faf9f5" : "#141413");
  const widgetBorder = color("widget-border", dark ? "#faf9f51a" : "#1414131f");
  const widgetRow = color("widget-row", dark ? "#3d3d3a" : "#f0eee6");
  const guide = color("guide", dark ? "#faf9f514" : "#14141314");
  const guideActive = color("guide-active", dark ? "#faf9f533" : "#1414132e");
  const bracket1 = color("bracket-1", dark ? "#ffd014" : "#945d00");
  const bracket2 = color("bracket-2", dark ? "#f3c0d3" : "#ad3d66");
  const bracket3 = color("bracket-3", dark ? "#3bbd8c" : "#0e6e53");
  const find = color("find", dark ? "#ffd5002e" : "#ffd5008c");
  const findForeground = color("find-fg", dark ? "#faf9f5" : "#000000");
  const findOther = color("find-other", dark ? "#ffd5001f" : "#ffd50040");
  const accent = token("--dsw-alias-state-business-primary", dark ? "#6aabf1" : "#2c84db");
  const error = token("--dsw-alias-state-error-primary", dark ? "#dc3c3d" : "#bf4d43");
  const warning = token("--dsw-alias-state-warn-primary", dark ? "#e49c06" : "#fbb315");
  const warningLabel = token("--dsw-alias-state-warn-label", dark ? "#e49c06" : "#895902");
  const success = token("--dsw-alias-state-success-primary", dark ? "#53c556" : "#10a122");
  const scroller = dark ? "#faf9f514" : "#14141314";
  const scrollerHover = dark ? "#faf9f524" : "#14141324";
  const scrollerActive = dark ? "#faf9f533" : "#14141333";
  const focusRing = token("--dsw-focus-ring-color", accent);
  const shadow = dark ? "#00000066" : "#0000001a";
  const s = syntax(dark);

  const rules: monaco.editor.ITokenThemeRule[] = [
    { token: "", foreground: bare(foreground), background: bare(background) },
    { token: "comment", foreground: bare(s.comment) },
    { token: "punctuation.definition.comment", foreground: bare(s.comment) },
    { token: "punctuation", foreground: bare(s.punctuation) },
    { token: "meta.brace", foreground: bare(s.punctuation) },
    { token: "entity.name.namespace", foreground: bare(s.punctuation) },
    { token: "keyword", foreground: bare(s.keyword) },
    { token: "storage", foreground: bare(s.keyword) },
    { token: "storage.type", foreground: bare(s.keyword) },
    { token: "variable.language", foreground: bare(s.keyword) },
    { token: "keyword.operator", foreground: bare(foreground) },
    { token: "keyword.operator.expression", foreground: bare(s.keyword) },
    { token: "keyword.operator.new", foreground: bare(s.keyword) },
    { token: "keyword.operator.word", foreground: bare(s.keyword) },
    { token: "keyword.operator.logical.python", foreground: bare(s.keyword) },
    { token: "keyword.control", foreground: bare(s.keyword) },
    { token: "string", foreground: bare(s.string) },
    { token: "punctuation.definition.string", foreground: bare(s.string) },
    { token: "string.quoted", foreground: bare(s.string) },
    { token: "string.template", foreground: bare(s.string) },
    { token: "string.escape", foreground: bare(s.keyword) },
    { token: "string.regexp", foreground: bare(s.regex) },
    { token: "constant.numeric", foreground: bare(s.number) },
    { token: "constant.language", foreground: bare(s.number) },
    { token: "constant.character", foreground: bare(s.number) },
    { token: "constant.other.symbol", foreground: bare(s.number) },
    { token: "constant.other.color", foreground: bare(s.number) },
    { token: "entity.name.tag", foreground: bare(s.property) },
    { token: "support.type.property-name", foreground: bare(s.property) },
    { token: "meta.object-literal.key", foreground: bare(s.property) },
    { token: "meta.property-name", foreground: bare(s.property) },
    { token: "entity.other.attribute-name", foreground: bare(s.attribute) },
    { token: "entity.name.function", foreground: bare(s.function) },
    { token: "support.function", foreground: bare(s.function) },
    { token: "variable.parameter", foreground: bare(s.parameter) },
    { token: "variable.other.normal", foreground: bare(s.variable) },
    { token: "punctuation.definition.variable", foreground: bare(s.variable) },
    { token: "variable.other", foreground: bare(s.variable) },
    { token: "entity.name.type", foreground: bare(s.type) },
    { token: "entity.name.class", foreground: bare(s.type) },
    { token: "entity.other.inherited-class", foreground: bare(s.type) },
    { token: "support.class", foreground: bare(s.type) },
    { token: "support.type", foreground: bare(s.type) },
    { token: "markup.deleted", foreground: bare(s.property) },
    { token: "markup.inserted", foreground: bare(s.string) },
    { token: "markup.underline.link", foreground: bare(s.number) },
    { token: "markup.heading", fontStyle: "bold" },
    { token: "markup.bold", fontStyle: "bold" },
    { token: "markup.italic", fontStyle: "italic" },
    { token: "keyword.other.important", foreground: bare(s.property), fontStyle: "bold" },
    { token: "invalid", foreground: bare(error) },
    { token: "invalid.illegal", foreground: bare(error), fontStyle: "underline" },
    // Semantic tokens from the language server use the token type as its rule.
    { token: "class", foreground: bare(s.type) },
    { token: "interface", foreground: bare(s.type) },
    { token: "enum", foreground: bare(s.type) },
    { token: "type", foreground: bare(s.type) },
    { token: "typeParameter", foreground: bare(s.type) },
    { token: "namespace", foreground: bare(s.punctuation) },
    { token: "function", foreground: bare(s.function) },
    { token: "member", foreground: bare(s.function) },
    { token: "property", foreground: bare(s.property) },
    { token: "parameter", foreground: bare(s.parameter) },
    { token: "variable", foreground: bare(s.variable) },
    { token: "enumMember", foreground: bare(s.number) },
  ];

  const colors: monaco.editor.IColors = {
    "editor.background": background,
    "editor.foreground": foreground,
    "editorLineNumber.foreground": gutter,
    "editorLineNumber.activeForeground": gutterActive,
    "editorCursor.foreground": foreground,
    "editorCursor.background": background,
    "editor.selectionBackground": selection,
    "editor.inactiveSelectionBackground": selectionInactive,
    "editor.selectionHighlightBackground": selectionHighlight,
    "editor.selectionHighlightBorder": "#00000000",
    "editor.wordHighlightBackground": selectionInactive,
    "editor.wordHighlightStrongBackground": selectionHighlight,
    "editor.lineHighlightBackground": line,
    "editor.lineHighlightBorder": "#00000000",
    "editor.findMatchBackground": find,
    "editor.findMatchForeground": findForeground,
    "editor.findMatchHighlightBackground": findOther,
    "editor.findRangeHighlightBackground": findOther,
    "editor.rangeHighlightBackground": line,
    "editor.hoverHighlightBackground": selectionHighlight,
    "editorWidget.background": widgetBackground,
    "editorWidget.foreground": widgetForeground,
    "editorWidget.border": widgetBorder,
    "editorSuggestWidget.background": widgetBackground,
    "editorSuggestWidget.border": widgetBorder,
    "editorSuggestWidget.foreground": widgetForeground,
    "editorSuggestWidget.selectedBackground": widgetRow,
    "editorSuggestWidget.selectedForeground": widgetForeground,
    "editorSuggestWidget.highlightForeground": accent,
    "editorSuggestWidget.focusHighlightForeground": foreground,
    "editorHoverWidget.background": widgetBackground,
    "editorHoverWidget.foreground": widgetForeground,
    "editorHoverWidget.border": widgetBorder,
    "editorHoverWidget.statusBarBackground": widgetRow,
    "editorGutter.background": background,
    "editorIndentGuide.background1": guide,
    "editorIndentGuide.activeBackground1": guideActive,
    "editorWhitespace.foreground": guide,
    "editorRuler.foreground": line,
    "editorBracketMatch.background": selectionHighlight,
    "editorBracketMatch.border": guideActive,
    "editorBracketHighlight.foreground1": bracket1,
    "editorBracketHighlight.foreground2": bracket2,
    "editorBracketHighlight.foreground3": bracket3,
    "editorBracketHighlight.unexpectedBracket.foreground": error,
    "editorOverviewRuler.background": background,
    "editorOverviewRuler.border": "#00000000",
    "editorOverviewRuler.findMatchForeground": find,
    "editorOverviewRuler.selectionHighlightForeground": selection,
    "editorOverviewRuler.errorForeground": error,
    "editorOverviewRuler.warningForeground": warning,
    "editorOverviewRuler.infoForeground": accent,
    "editorError.foreground": error,
    "editorError.border": "#00000000",
    "editorWarning.foreground": warningLabel,
    "editorWarning.border": "#00000000",
    "editorInfo.foreground": accent,
    "editorInfo.border": "#00000000",
    "editorHint.foreground": gutter,
    "editorLightBulb.foreground": warningLabel,
    "editorLightBulbAutoFix.foreground": success,
    "editorLink.activeForeground": accent,
    "editorCodeLens.foreground": gutter,
    "editorInlayHint.foreground": gutter,
    "editorInlayHint.background": "#00000000",
    "editorStickyScroll.background": background,
    "editorStickyScrollHover.background": line,
    "editorStickyScroll.border": "#00000000",
    "input.background": widgetBackground,
    "input.foreground": widgetForeground,
    "input.border": widgetBorder,
    "input.placeholderForeground": gutter,
    "inputOption.activeBorder": focusRing,
    "inputOption.activeBackground": selectionHighlight,
    "inputOption.activeForeground": widgetForeground,
    "dropdown.background": widgetBackground,
    "dropdown.foreground": widgetForeground,
    "dropdown.border": widgetBorder,
    "list.activeSelectionBackground": widgetRow,
    "list.activeSelectionForeground": widgetForeground,
    "list.inactiveSelectionBackground": line,
    "list.inactiveSelectionForeground": widgetForeground,
    "list.hoverBackground": line,
    "list.highlightForeground": accent,
    "list.focusOutline": "#00000000",
    "list.focusBackground": widgetRow,
    "menu.background": widgetBackground,
    "menu.foreground": widgetForeground,
    "menu.border": widgetBorder,
    "menu.selectionBackground": widgetRow,
    "menu.selectionForeground": widgetForeground,
    "menu.separatorBackground": widgetBorder,
    "peekView.border": widgetBorder,
    "peekViewEditor.background": widgetBackground,
    "peekViewEditor.matchHighlightBackground": findOther,
    "peekViewResult.background": widgetBackground,
    "peekViewResult.foreground": widgetForeground,
    "peekViewResult.selectionBackground": widgetRow,
    "peekViewResult.selectionForeground": widgetForeground,
    "peekViewResult.matchHighlightBackground": findOther,
    "peekViewTitle.background": widgetRow,
    "peekViewTitleDescription.foreground": gutter,
    "peekViewTitleLabel.foreground": widgetForeground,
    "quickInput.background": widgetBackground,
    "quickInput.foreground": widgetForeground,
    "quickInputList.focusBackground": widgetRow,
    "quickInputList.focusForeground": widgetForeground,
    "quickInputList.focusIconForeground": widgetForeground,
    "quickInputTitle.background": widgetRow,
    "button.background": foreground,
    "button.foreground": background,
    "button.hoverBackground": dark ? "#e8e6dc" : "#3d3d3a",
    "badge.background": foreground,
    "badge.foreground": background,
    "progressBar.background": accent,
    "scrollbar.shadow": "#00000000",
    "scrollbarSlider.background": scroller,
    "scrollbarSlider.hoverBackground": scrollerHover,
    "scrollbarSlider.activeBackground": scrollerActive,
    "minimap.background": background,
    "sash.hoverBorder": focusRing,
    "widget.shadow": shadow,
    "focusBorder": focusRing,
    "editorPane.background": background,
    "editorGroupHeader.tabsBackground": background,
    "editorGroupHeader.noTabsBackground": background,
  };

  const signature = Object.values(colors).join("|") + "|" + rules.map((entry) => entry.token + entry.foreground).join("|");
  if (signature === themeKey) return;
  themeKey = signature;
  monaco.editor.defineTheme("dsh-sidebar-editor", {
    base: dark ? "vs-dark" : "vs",
    inherit: false,
    rules,
    colors,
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
  observer.observe(document.body, {
    attributes: true,
    attributeFilter: ["class", "style", "data-ds-dark-theme", "data-ds-light-theme"],
  });
  // The theme stylesheet may arrive after this plugin (profile order). Watch the
  // head so the first paint is not left on fallback colours.
  observer.observe(document.head, { childList: true, subtree: true });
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
