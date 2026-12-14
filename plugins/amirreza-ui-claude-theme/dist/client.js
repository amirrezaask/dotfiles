(()=>{var S=`/*
 * Claude desktop design language for the DeepSeek Harness Web UI.
 *
 * Values are measured from the installed Claude desktop app (6.28899.6,
 * re-measured 2026-12-10): the shipped fizzy-lake product palette, page
 * #ffffff/#191919, sidebar #fafafa/#1f1f1f, ground #f9f9f9/#0b0b0b, ink at
 * 90/93 percent, clay accents, 16/22 serif prose, 14px composer. This
 * supersedes the 2026-11-21 warm brand-register palette, which matched
 * anthropic.com rather than the current desktop app. The palette is applied
 * to the Harness alias tokens, so every stock surface follows without
 * forking a component.
 *
 * Fonts: Claude ships Anthropic Sans/Serif, which are proprietary. They are
 * named first here and used when installed locally; otherwise the stack falls
 * back to the system sans and Georgia. No font bytes are committed.
 *
 * The right-sidebar editor reads --claude-editor-* below. Its syntax palette is
 * measured from the same app's claude-chat-light and claude-chat-dark code
 * themes; docs/sidebar-editor.md records the mapping and the LSP design.
 */

html:root {
  /* Type: Anthropic's families when present, native fallbacks otherwise. */
  --dsh-font-family-text-default: "Anthropic Sans", -apple-system, BlinkMacSystemFont,
    "Segoe UI", "Helvetica Neue", Arial, sans-serif;
  --dsh-font-family-code-default: "SF Mono", ui-monospace, SFMono-Regular, Menlo, Monaco,
    Consolas, "Liberation Mono", monospace;
  /* Terminal: SF Mono is the default terminal face (also set as the ui-theme
     profile's terminalFontFamily, which is what xterm actually reads). */
  --dsh-font-family-terminal: "SF Mono", ui-monospace, SFMono-Regular, Menlo, Consolas,
    monospace;
  --dsh-font-family-terminal-default: "SF Mono", ui-monospace, SFMono-Regular, Menlo,
    Consolas, monospace;
  /* Turn gap between assistant blocks: about three quarters of a prose line. */
  --dsh-assistant-block-gap: 16px;
  --claude-font-serif: "Anthropic Serif", "Source Serif 4", Newsreader, Georgia,
    "Times New Roman", serif;
  --dsw-font-family-brand: "Anthropic Sans", var(--dsh-font-family-text-default);

  /* Shape: 8 controls, 10 panels, 12 cards, 14 composer, 6 rows. */
  --dsw-radius-xs: 6px;
  --dsw-radius-sm: 8px;
  --dsw-radius-md: 10px;
  --dsw-radius-lg: 12px;
  --dsw-radius-xl: 12px;
  --dsw-radius-panel: 14px;

  /* Motion: Claude's snap curve, faster than the Harness default. */
  --ds-ease-in-out: cubic-bezier(0.32, 0.72, 0, 1);
  --ds-transition-duration-fast: 60ms;
  --ds-transition-duration: 120ms;
  --ds-transition-duration-slow: 200ms;

  --dsw-focus-ring-color: #257de0;
  --dsw-focus-ring-width: 1.5px;
}

html body {
  /* Surfaces: page, ground/sidebar, raised panels, popovers. */
  /* Product register (fizzy-lake): the conversation column is Surface 1;
     the sidebar sits on its own step over the window ground. */
  --dsw-alias-bg-base: #ffffff;
  --dsw-alias-bg-document-preview: #f9f9f9;
  --dsw-alias-label-document-preview: rgb(0 0 0 / 60%);
  --dsw-alias-bg-layer-1: #ffffff;
  --dsw-alias-bg-layer-2: #ffffff;
  --dsw-alias-bg-layer-3: #ffffff;
  --dsw-alias-bg-module-platform: #f9f9f9;
  --dsw-alias-bg-multi-select: #ececec;
  --dsw-alias-bg-overlay: #ffffff;
  --dsw-alias-bg-skeleton: rgb(0 0 0 / 4%);

  /* Ink at its three useful steps. */
  --dsw-alias-label-primary: rgb(0 0 0 / 90%);
  --dsw-alias-label-secondary: rgb(0 0 0 / 60%);
  --dsw-alias-label-tertiary: rgb(0 0 0 / 47%);
  --dsw-alias-label-caption: rgb(0 0 0 / 47%);
  --dsw-alias-label-dimmed: rgb(11 11 11 / 35%);
  --dsw-alias-label-primary-dimmed: rgb(0 0 0 / 90%);
  --dsw-alias-label-primary-inverted: #ffffff;
  --dsw-alias-label-primary-foreground: #ffffff;
  --dsw-alias-label-on-color: #ffffff;
  --dsw-alias-label-primary-bluish: #1757ac;
  --dsw-alias-label-deep-diving: #ba5b3c;
  --dsw-alias-label-deep-diving-shimmer: rgb(186 91 60 / 40%);
  --dsw-alias-label-shimmer: rgb(0 0 0 / 30%);
  --dsw-alias-menu-icon: rgb(0 0 0 / 60%);
  --dsw-alias-link: #1757ac;

  /* Hairlines are the same ink, never a gray hex per use. */
  --dsw-alias-border-l1: rgb(0 0 0 / 8%);
  --dsw-alias-border-l2: rgb(0 0 0 / 12%);
  --dsw-alias-border-l2-darkmode-thin: rgb(0 0 0 / 12%);
  --dsw-alias-border-l3: rgb(0 0 0 / 12%);
  --dsw-alias-border-l4: rgb(11 11 11 / 20%);
  --dsw-alias-border-selected: rgb(11 11 11 / 20%);
  --dsw-alias-border-inverted: transparent;
  --dsw-alias-border-inverted2: transparent;

  /* Quiet fills. */
  --dsw-alias-interactive-bg-hover: rgb(0 0 0 / 5%);
  --dsw-alias-interactive-bg-hover-solid: #ececec;
  --dsw-alias-interactive-bg-hover-accent: rgb(0 0 0 / 7.5%);
  --dsw-alias-interactive-bg-hover-danger: rgb(220 60 61 / 6%);
  --dsw-alias-interactive-bg-active: rgb(0 0 0 / 10%);

  /* Actions: ink primary, clay as a signature, blue only for information. */
  --dsw-alias-brand-primary: #191919;
  --dsw-alias-brand-text: #191919;
  --dsw-alias-brand-primary-invert: #ffffff;
  --dsw-alias-brand-primary-new-colorprimary-new-color: #257de0;
  --dsw-alias-button-primary-fill: #191919;
  --dsw-alias-button-primary-hover: #3c3c3c;
  --dsw-alias-button-primary-dimmed: #efefef;
  --dsw-alias-button-contrast-fill: #3c3c3c;
  --dsw-alias-button-elevated-fill: #ffffff;
  --dsw-alias-button-floating-fill: #ffffff;
  --dsw-alias-button-floating-hover: #f9f9f9;
  --dsw-alias-button-ghost-active-fill: #e6e6e6;
  --dsw-alias-button-ghost-active-border: rgb(11 11 11 / 20%);
  --dsw-alias-button-ghost-active-hover: #d1d1d1;
  --dsw-alias-button-info-fill: #257de0;
  --dsw-alias-button-info-hover: #2171ca;

  /* Cards, code and message material. */
  --dsw-alias-card-fill: #ffffff;
  --dsw-alias-card-fill-hover: #f9f9f9;
  --dsw-alias-card-tile-fill: rgb(255 255 255 / 50%);
  --dsw-alias-markdown-inline-code: #f6f6f6;
  --dsw-alias-markdown-code-block: #f9f9f9;
  --dsw-alias-markdown-code-block-banner: #f3f3f3;
  --dsw-alias-markdown-code-segment-selected: #ffffff;
  --dsw-alias-markdown-code-segment-unselected: #f6f6f6;
  --dsw-alias-markdown-tag: #f6f6f6;
  --dsw-alias-markdown-citation: #f6f6f6;
  --dsw-alias-markdown-placeholder: #ececec;
  --dsw-alias-turn-trigger-bg: var(--dsw-alias-markdown-code-block);
  --dsw-alias-turn-trigger-bg-hover: var(--dsw-alias-interactive-bg-hover);
  --dsw-specific-bubble: rgb(0 0 0 / 5%);
  --dsw-specific-bubble-highlight: rgb(0 0 0 / 10%);
  --dsw-specific-file-upload-track: rgb(0 0 0 / 8%);

  /* Semantic color: only when it carries state. */
  --dsw-alias-state-business-primary: #1757ac;
  --dsw-alias-state-business-tertiary: #e4f0fd;
  --dsw-alias-state-error-primary: #c83839;
  --dsw-alias-state-error-secondary: #a42528;
  --dsw-alias-state-success-primary: #10a122;
  --dsw-alias-state-success-secondary: #53c556;
  --dsw-alias-state-success-tertiary: #def2e0;
  --dsw-alias-state-warn-primary: #fbb315;
  --dsw-alias-state-warn-secondary: #e2a113;
  --dsw-alias-state-warn-tertiary: #fff6e3;
  --dsw-alias-state-warn-label: #895902;
  --dsw-alias-state-idle-primary: #d1d1d1;
  --dsw-alias-state-done-primary: #878787;
  --dsw-alias-hovercard-state-done: #a4a4a4;
  --dsw-alias-hovercard-state-error: #f17778;
  --dsw-alias-chart-messages: #257de0;
  --dsw-alias-chart-system: #a4a4a4;
  --dsw-alias-chart-tools: #019c7f;
  --dsw-alias-trajectory-accent: #257de0;
  --dsw-alias-code-diff-added: rgb(16 161 34 / 8%);
  --dsw-alias-code-diff-deleted: rgb(200 56 57 / 8%);
  --dsw-alias-file-diff-added-bg: rgb(16 161 34 / 8%);
  --dsw-alias-file-diff-added-gutter: rgb(16 161 34 / 12%);
  --dsw-alias-file-diff-added-marker: #10a122;
  --dsw-alias-file-diff-deleted-bg: rgb(200 56 57 / 8%);
  --dsw-alias-file-diff-deleted-gutter: rgb(200 56 57 / 12%);
  --dsw-alias-file-diff-deleted-marker: #c83839;

  /* Floating material. */
  --dsw-alias-hovercard-bg: #0b0b0b;
  --dsw-alias-hovercard-label-primary: #ffffff;
  --dsw-alias-hovercard-label-secondary: rgb(255 255 255 / 57%);
  --dsw-alias-hovercard-label-tertiary: rgb(255 255 255 / 40%);
  --dsw-alias-tooltip-bg: #0b0b0b;
  --dsw-alias-tooltip-label: #ffffff;
  --dsw-alias-tooltip-key-bg: rgb(255 255 255 / 14%);
  --dsw-alias-toast-bg: #0b0b0b;
  --dsw-alias-toast-label: #ffffff;
  --dsw-alias-toast-action: #d97757;
  --dsw-menu-surface-fill: rgb(255 255 255 / 94%);
  --dsw-alias-menu-group-header-fill: rgb(255 255 255 / 96%);
  --dsw-specific-menu: var(--dsw-menu-surface-fill);

  /* Sidebar and its macOS vibrancy tint. */
  --dsw-specific-sidebar-fill: #fafafa;
  --dsw-specific-sidebar-nav-item-active: rgb(0 0 0 / 8%);
  --dsw-specific-sidebar-nav-item-active-accent: transparent;
  --dsw-specific-sidebar-tint: color-mix(in srgb, #fafafa 92%, transparent);
  --dsw-specific-sidebar-wash-top: transparent;
  --dsw-specific-sidebar-wash-top-clear: transparent;
  --dsw-specific-sidebar-wash-bottom: transparent;
  --dsw-specific-sidebar-wash-bottom-clear: transparent;
  --dsw-specific-sidebar-right-flash: rgb(0 0 0 / 12%);
  --dsw-specific-selector: #ececec;
  --dsw-specific-tip: #f9f9f9;
  --dsw-specific-input-major: #ffffff;
  --dsw-specific-login-input: #ffffff;
  --dsw-specific-guide-hero: #ececec;
  --dsw-alias-scrollbar-bg-l1: rgb(0 0 0 / 18%);
  --dsw-alias-scrollbar-bg-l2: rgb(0 0 0 / 18%);
  --dsw-alias-scrollbar-hover-l1: rgb(0 0 0 / 28%);
  --dsw-alias-scrollbar-hover-l2: rgb(0 0 0 / 28%);
  --dsw-alias-switch-thumb: #ffffff;

  /* Code editor: Claude's chat code-block surface with the syntax palette
     measured from the installed app's claude-chat-light theme. */
  --claude-editor-bg: #f9f9f9;
  --claude-editor-fg: #191919;
  --claude-editor-gutter: #848484;
  --claude-editor-gutter-active: #646464;
  --claude-editor-line: #0b0b0b0a;
  --claude-editor-selection: #0b0b0b24;
  --claude-editor-selection-inactive: #0b0b0b12;
  --claude-editor-selection-highlight: #0b0b0b17;
  --claude-editor-widget-bg: #ffffff;
  --claude-editor-widget-fg: #191919;
  --claude-editor-widget-border: #0b0b0b1f;
  --claude-editor-widget-row: #ececec;
  --claude-editor-guide: #0b0b0b14;
  --claude-editor-guide-active: #0b0b0b2e;
  --claude-editor-bracket-1: #945d00;
  --claude-editor-bracket-2: #ad3d66;
  --claude-editor-bracket-3: #0e6e53;
  --claude-editor-find: #ffd5008c;
  --claude-editor-find-fg: #000000;
  --claude-editor-find-other: #ffd50040;
  --claude-editor-syntax-punctuation: #2b303b;
  --claude-editor-syntax-comment: #6e7687;
  --claude-editor-syntax-keyword: #8100c2;
  --claude-editor-syntax-string: #008000;
  --claude-editor-syntax-regex: #078307;
  --claude-editor-syntax-number: #008080;
  --claude-editor-syntax-property: #b80a18;
  --claude-editor-syntax-attribute: #bd0f1e;
  --claude-editor-syntax-function: #0051c2;
  --claude-editor-syntax-variable: #b34a00;
  --claude-editor-syntax-parameter: #b84f05;
  --claude-editor-syntax-type: #b34a00;
}

html body[data-ds-dark-theme] {
  /* Dark product: page #191919 on ground #0b0b0b, sidebar #1f1f1f. */
  --dsw-alias-bg-base: #191919;
  --dsw-alias-bg-document-preview: #0b0b0b;
  --dsw-alias-label-document-preview: rgb(255 255 255 / 57%);
  --dsw-alias-bg-layer-1: #1f1f1f;
  --dsw-alias-bg-layer-2: #1f1f1f;
  --dsw-alias-bg-layer-3: #1f1f1f;
  --dsw-alias-bg-module-platform: #1f1f1f;
  --dsw-alias-bg-multi-select: #1f1f1f;
  --dsw-alias-bg-overlay: #303030;
  --dsw-alias-bg-skeleton: rgb(255 255 255 / 4%);

  --dsw-alias-label-primary: rgb(255 255 255 / 93%);
  --dsw-alias-label-secondary: rgb(255 255 255 / 57%);
  --dsw-alias-label-tertiary: rgb(255 255 255 / 40%);
  --dsw-alias-label-caption: rgb(255 255 255 / 40%);
  --dsw-alias-label-dimmed: rgb(255 255 255 / 35%);
  --dsw-alias-label-primary-dimmed: rgb(255 255 255 / 93%);
  --dsw-alias-label-primary-inverted: #191919;
  --dsw-alias-label-primary-foreground: #191919;
  --dsw-alias-label-on-color: #ffffff;
  --dsw-alias-label-primary-bluish: #6aabf1;
  --dsw-alias-label-deep-diving: #d97757;
  --dsw-alias-label-deep-diving-shimmer: rgb(217 119 87 / 40%);
  --dsw-alias-label-shimmer: rgb(255 255 255 / 30%);
  --dsw-alias-menu-icon: rgb(255 255 255 / 57%);
  --dsw-alias-link: #6aabf1;

  --dsw-alias-border-l1: rgb(255 255 255 / 4%);
  --dsw-alias-border-l2: rgb(255 255 255 / 12%);
  --dsw-alias-border-l2-darkmode-thin: rgb(255 255 255 / 4%);
  --dsw-alias-border-l3: rgb(255 255 255 / 10%);
  --dsw-alias-border-l4: rgb(255 255 255 / 20%);
  --dsw-alias-border-selected: rgb(255 255 255 / 20%);

  --dsw-alias-interactive-bg-hover: rgb(255 255 255 / 7.5%);
  --dsw-alias-interactive-bg-hover-solid: #4b4b4b;
  --dsw-alias-interactive-bg-hover-accent: rgb(255 255 255 / 10%);
  --dsw-alias-interactive-bg-hover-danger: rgb(220 60 61 / 20%);
  --dsw-alias-interactive-bg-active: rgb(255 255 255 / 15%);

  --dsw-alias-brand-primary: #efefef;
  --dsw-alias-brand-text: #efefef;
  --dsw-alias-brand-primary-invert: #191919;
  --dsw-alias-brand-primary-new-colorprimary-new-color: #257de0;
  --dsw-alias-button-primary-fill: #efefef;
  --dsw-alias-button-primary-hover: #d7d7d7;
  --dsw-alias-button-primary-dimmed: #4b4b4b;
  --dsw-alias-button-contrast-fill: #d7d7d7;
  --dsw-alias-button-elevated-fill: #1f1f1f;
  --dsw-alias-button-floating-fill: #1f1f1f;
  --dsw-alias-button-floating-hover: #2c2c2c;
  --dsw-alias-button-ghost-active-fill: #383838;
  --dsw-alias-button-ghost-active-border: rgb(255 255 255 / 20%);
  --dsw-alias-button-ghost-active-hover: #444444;
  --dsw-alias-button-info-fill: #257de0;
  --dsw-alias-button-info-hover: #2171ca;

  --dsw-alias-card-fill: #1f1f1f;
  --dsw-alias-card-fill-hover: #2c2c2c;
  --dsw-alias-card-tile-fill: rgb(255 255 255 / 3%);
  --dsw-alias-markdown-inline-code: #1f1f1f;
  --dsw-alias-markdown-code-block: #191919;
  --dsw-alias-markdown-code-block-banner: #202020;
  --dsw-alias-markdown-code-segment-selected: #2c2c2c;
  --dsw-alias-markdown-code-segment-unselected: #191919;
  --dsw-alias-markdown-tag: #1f1f1f;
  --dsw-alias-markdown-citation: #191919;
  --dsw-alias-markdown-placeholder: #2c2c2c;
  --dsw-alias-turn-trigger-bg: var(--dsw-alias-markdown-code-block);
  --dsw-alias-turn-trigger-bg-hover: var(--dsw-alias-interactive-bg-hover);
  --dsw-specific-bubble: rgb(255 255 255 / 5%);
  --dsw-specific-bubble-highlight: rgb(255 255 255 / 15%);
  --dsw-specific-file-upload-track: rgb(255 255 255 / 8%);

  --dsw-alias-state-business-primary: #6aabf1;
  --dsw-alias-state-business-tertiary: rgb(106 171 241 / 12%);
  --dsw-alias-state-error-primary: #dc3c3d;
  --dsw-alias-state-error-secondary: #fa8080;
  --dsw-alias-state-success-primary: #53c556;
  --dsw-alias-state-success-secondary: #10a122;
  --dsw-alias-state-success-tertiary: rgb(83 197 86 / 12%);
  --dsw-alias-state-warn-primary: #e49c06;
  --dsw-alias-state-warn-secondary: #f9dca4;
  --dsw-alias-state-warn-tertiary: rgb(228 156 6 / 12%);
  --dsw-alias-state-warn-label: #e49c06;
  --dsw-alias-state-idle-primary: #444444;
  --dsw-alias-state-done-primary: #9c9c9c;
  --dsw-alias-hovercard-state-done: #a6a6a6;
  --dsw-alias-hovercard-state-error: #fa8080;
  --dsw-alias-chart-messages: #6aabf1;
  --dsw-alias-chart-system: #878787;
  --dsw-alias-chart-tools: #2bc6a5;
  --dsw-alias-trajectory-accent: #6aabf1;
  --dsw-alias-code-diff-added: rgb(83 197 86 / 10%);
  --dsw-alias-code-diff-deleted: rgb(220 60 61 / 10%);
  --dsw-alias-file-diff-added-bg: rgb(83 197 86 / 10%);
  --dsw-alias-file-diff-added-gutter: rgb(83 197 86 / 14%);
  --dsw-alias-file-diff-added-marker: #53c556;
  --dsw-alias-file-diff-deleted-bg: rgb(220 60 61 / 10%);
  --dsw-alias-file-diff-deleted-gutter: rgb(220 60 61 / 14%);
  --dsw-alias-file-diff-deleted-marker: #dc3c3d;

  --dsw-alias-hovercard-bg: #303030;
  --dsw-alias-hovercard-label-primary: rgb(255 255 255 / 93%);
  --dsw-alias-hovercard-label-secondary: rgb(255 255 255 / 57%);
  --dsw-alias-hovercard-label-tertiary: rgb(255 255 255 / 40%);
  --dsw-alias-tooltip-bg: #303030;
  --dsw-alias-tooltip-label: rgb(255 255 255 / 93%);
  --dsw-alias-tooltip-key-bg: rgb(255 255 255 / 8%);
  --dsw-alias-toast-bg: #303030;
  --dsw-alias-toast-label: rgb(255 255 255 / 93%);
  --dsw-alias-toast-action: #d97757;
  --dsw-menu-surface-fill: rgb(48 48 48 / 94%);
  --dsw-alias-menu-group-header-fill: rgb(44 44 44 / 96%);
  --dsw-specific-menu: var(--dsw-menu-surface-fill);

  --dsw-specific-sidebar-fill: #1f1f1f;
  --dsw-specific-sidebar-nav-item-active: rgb(255 255 255 / 15%);
  --dsw-specific-sidebar-nav-item-active-accent: transparent;
  --dsw-specific-sidebar-tint: color-mix(in srgb, #1f1f1f 92%, transparent);
  --dsw-specific-sidebar-wash-top: transparent;
  --dsw-specific-sidebar-wash-top-clear: transparent;
  --dsw-specific-sidebar-wash-bottom: transparent;
  --dsw-specific-sidebar-wash-bottom-clear: transparent;
  --dsw-specific-sidebar-right-flash: rgb(255 255 255 / 12%);
  --dsw-specific-selector: #2c2c2c;
  --dsw-specific-tip: #191919;
  --dsw-specific-input-major: #1f1f1f;
  --dsw-specific-login-input: #191919;
  --dsw-specific-guide-hero: #383838;
  --dsw-alias-scrollbar-bg-l1: rgb(255 255 255 / 20%);
  --dsw-alias-scrollbar-bg-l2: rgb(255 255 255 / 20%);
  --dsw-alias-scrollbar-hover-l1: rgb(255 255 255 / 32%);
  --dsw-alias-scrollbar-hover-l2: rgb(255 255 255 / 32%);
  --dsw-alias-switch-thumb: #ffffff;

  --dsw-focus-ring-color: #257de0;

  /* Code editor: dark code surface on the neutral ground, claude-chat-dark syntax. */
  --claude-editor-bg: #0b0b0b;
  --claude-editor-fg: #efefef;
  --claude-editor-gutter: #6d6d6d;
  --claude-editor-gutter-active: #969696;
  --claude-editor-line: #ffffff0d;
  --claude-editor-selection: #ffffff2e;
  --claude-editor-selection-inactive: #ffffff17;
  --claude-editor-selection-highlight: #ffffff1f;
  --claude-editor-widget-bg: #303030;
  --claude-editor-widget-fg: #efefef;
  --claude-editor-widget-border: #ffffff1a;
  --claude-editor-widget-row: #383838;
  --claude-editor-guide: #ffffff14;
  --claude-editor-guide-active: #ffffff33;
  --claude-editor-bracket-1: #ffd014;
  --claude-editor-bracket-2: #f3c0d3;
  --claude-editor-bracket-3: #3bbd8c;
  --claude-editor-find: #ffd5002e;
  --claude-editor-find-fg: #efefef;
  --claude-editor-find-other: #ffd5001f;
  --claude-editor-syntax-punctuation: #d3d7de;
  --claude-editor-syntax-comment: #818898;
  --claude-editor-syntax-keyword: #cc7bf4;
  --claude-editor-syntax-string: #9be963;
  --claude-editor-syntax-regex: #96e35f;
  --claude-editor-syntax-number: #5eeded;
  --claude-editor-syntax-property: #f47b85;
  --claude-editor-syntax-attribute: #f0757f;
  --claude-editor-syntax-function: #70b8ff;
  --claude-editor-syntax-variable: #fbad60;
  --claude-editor-syntax-parameter: #f7ab5f;
  --claude-editor-syntax-type: #fbad60;
}

/* The compiled shell repeats its elevation formulas on \`body *\`, so a value on
   body alone never reaches a panel. Mirror that scope: every element gets the
   Claude ring + shadow, and component-local stroke colors still compose. */
html body,
html body * {
  --dsw-elevation-soft: var(--dsw-elevation-stroke), 0 4px 24px rgb(0 0 0 / 4%);
  --dsw-elevation-panel: var(--dsw-elevation-stroke), 0 4px 24px rgb(0 0 0 / 4%);
  --dsw-elevation-prominent: var(--dsw-elevation-stroke), 0 2px 6px rgb(0 0 0 / 6%),
    0 8px 24px rgb(0 0 0 / 10%);
}

html body[data-ds-dark-theme],
html body[data-ds-dark-theme] * {
  --dsw-elevation-soft: var(--dsw-elevation-stroke), 0 4px 24px rgb(0 0 0 / 8%);
  --dsw-elevation-panel: var(--dsw-elevation-stroke), 0 4px 24px rgb(0 0 0 / 8%);
  --dsw-elevation-prominent: inset 0 0 0 1px rgb(255 255 255 / 4%), 0 2px 6px rgb(0 0 0 / 20%),
    0 8px 24px rgb(0 0 0 / 32%);
}

/* macOS vibrancy sidebar. The shell restates the sidebar tint and washes under
   \`html[data-platform='darwin'] body\`, which outranks the base token block and
   would leave the stock blue cast over the native material. Restate the exact
   sidebar tint at that scope: opaque, no washes. The dark variant
   carries an extra :not() so it also outranks the shell's own dark rule. */
html[data-platform="darwin"] body:not([data-ds-dark-theme]) {
  --dsw-specific-sidebar-tint: #fafafa;
  --dsw-specific-sidebar-wash-top: transparent;
  --dsw-specific-sidebar-wash-top-clear: transparent;
  --dsw-specific-sidebar-wash-bottom: transparent;
  --dsw-specific-sidebar-wash-bottom-clear: transparent;
}

html[data-platform="darwin"] body[data-ds-dark-theme]:not([data-claude-theme-off]) {
  --dsw-specific-sidebar-tint: #1f1f1f;
  --dsw-specific-sidebar-wash-top: transparent;
  --dsw-specific-sidebar-wash-top-clear: transparent;
  --dsw-specific-sidebar-wash-bottom: transparent;
  --dsw-specific-sidebar-wash-bottom-clear: transparent;
}

/* The assistant speaks in serif; process rows and code keep their own voice.
   \`html body\` keeps these rules above the stock module classes even though this
   stylesheet loads before ui-theme's token sheets. */
html body [data-chat-flow-kind="assistant-step"] {
  font-family: var(--claude-font-serif);
  font-size: max(16px, var(--dsh-content-font-size, 15px));
  line-height: 1.4;
  letter-spacing: 0;
}

html body [data-chat-flow-kind="assistant-step"] :is(pre, code, kbd, samp) {
  font-family: var(--ds-font-family-code);
}

html body [data-chat-flow-kind="assistant-step"] :is(summary, details, button, input, select, textarea) {
  font-family: var(--dsw-font-family);
}

/* The markdown body owns the prose size; the wrapper alone only inherits.
   The app's CSS modules name classes \`<hash>_body\`, while the older bundled
   primitives use \`_body_<hash>\`; match the shared \`_body\` fragment. */
html body [data-chat-flow-kind="assistant-step"] [class*="_body"] {
  font-size: max(16px, var(--dsh-content-font-size, 15px));
  line-height: 1.4;
}

/* User bubble: ink 5%, 12px radius, 8x12 padding, up to 85% of the column. */
html body [data-chat-flow-kind="user"] [class*="bubble"] {
  border-radius: 12px;
  padding: 8px 12px;
}

html body [data-chat-flow-kind="user"] [class*="userStack"] {
  max-width: 85%;
}

/* Empty state: serif display line, clay mark, no illustration. */
html body [data-phase="hero"] [class*="headline"] {
  font-family: var(--claude-font-serif);
  font-size: 30px;
  line-height: 38px;
  font-weight: 350;
}

html body [data-phase="hero"] [class*="fish"] {
  color: #d97757;
}

/* Composer controls: ghost plus, ink send (the product's primary is ink). */
html body [data-composer-card] button[aria-label="Add files or run commands"] {
  background: transparent;
  color: var(--dsw-alias-label-secondary);
}

html body [data-composer-card] button[aria-label="Add files or run commands"]:hover,
html body [data-composer-card] button[aria-label="Add files or run commands"][aria-expanded="true"] {
  background: var(--dsw-alias-button-ghost-active-fill);
  color: var(--dsw-alias-label-primary);
}

html body [data-composer-card] button[aria-label="Send message"] {
  background: var(--dsw-alias-brand-primary);
  color: var(--dsw-alias-label-primary-foreground);
}

html body [data-composer-card] button[aria-label="Send message"]:not(:disabled):hover {
  background: var(--dsw-alias-button-primary-hover);
}

html body [data-composer-card] button[aria-label="Send message"]:disabled {
  background: var(--dsw-alias-brand-primary);
  opacity: 0.35;
}

/* The current Workspace (project) name rides beside the thread title and in
   the composer tool row. It is meta, not a control: tertiary ink, 12/16, and
   an ellipsis before the thread title or the model control loses room. */
html body .claude-workspace {
  display: inline-flex;
  flex: 0 1 auto;
  align-items: center;
  gap: 5px;
  min-width: 0;
  max-width: 180px;
  color: var(--dsw-alias-label-tertiary);
  font-family: var(--dsw-font-family);
  font-size: 12px;
  line-height: 16px;
  white-space: nowrap;
  user-select: none;
}

html body .claude-workspace svg {
  flex: none;
}

html body .claude-workspace-text {
  min-width: 0;
  overflow: hidden;
  text-overflow: ellipsis;
}

html body .claude-workspace-header {
  max-width: 140px;
}

/* A flat Sessions row names its own Workspace: the flat list mixes projects,
   so the row cannot rely on a Workspace header, and a trailing chip would eat
   the title's width. The name becomes a second line under the title instead:
   a 16px tag at Claude's 5% ink wash, 10/16 tertiary, with the folder mark.
   Grouped rows sit under the Workspace header and hide it. */
html body .claude-workspace-row {
  flex: none;
  max-width: 200px;
  height: 16px;
  padding: 0 5px;
  border-radius: 5px;
  background: var(--dsw-alias-interactive-bg-hover);
  font-size: 10px;
  line-height: 16px;
  gap: 3px;
}

html body .claude-workspace-row svg {
  width: 10px;
  height: 10px;
}

html body [data-slot="sidebar"] [class*="groupSection"] .claude-workspace-row {
  display: none;
}

/* The flat row with a Workspace is two lines: the stock 20px title at the top,
   the 16px Workspace chip under it, and the update time (or the action strip)
   at the top-right. Scoped to the flat list and to rows that actually have a
   chip, so grouped, blank and Workspace-less rows keep the stock 32px row. */
html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row) {
  position: relative;
  height: 44px;
  align-items: flex-start;
  padding-top: 4px;
}

html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row) > [class*="title"],
html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row) > [class*="rowActions"],
html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row) > [class*="slot"] {
  align-self: flex-start;
}

html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row) > [class*="rowResting"] {
  align-self: flex-start;
  height: 20px;
}

/* The trailing seat normally hides with the resting meta on hover, focus or
   open menu. Keep it mounted so the Workspace stays named, hide the time and
   pin (the action strip already carries them), and let the actions take the
   top-right while the chip keeps the bottom line. */
@media (hover: hover) {
  html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row):hover > [class*="rowResting"],
  html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row)[class*="menuOpen"] > [class*="rowResting"],
  html[data-input-modality="keyboard"] [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row):focus-within > [class*="rowResting"] {
    display: inline-flex;
  }

  html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row):hover > [class*="rowResting"] > [class*="time"],
  html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row):hover > [class*="rowResting"] > [class*="pinIndicator"],
  html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row)[class*="menuOpen"] > [class*="rowResting"] > [class*="time"],
  html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row)[class*="menuOpen"] > [class*="rowResting"] > [class*="pinIndicator"],
  html[data-input-modality="keyboard"] [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row):focus-within > [class*="rowResting"] > [class*="time"],
  html[data-input-modality="keyboard"] [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row):focus-within > [class*="rowResting"] > [class*="pinIndicator"] {
    display: none;
  }
}

html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(.claude-workspace-row) .claude-workspace-row {
  position: absolute;
  inset-inline-start: calc(var(--dsh-sidebar-row-padding) - var(--dsh-sidebar-paint-inset));
  bottom: 4px;
}

/* Sidebar type stays at the stock default (14px root; 14/20 titles, 12px
   meta in the stock rows), pinned here so the content font size can never
   inflate the dense nav. The family is inherited and untouched. */
html body [data-slot="sidebar"] {
  font-size: 14px;
}

/* Stock sidebar rows are Claude-shaped already (32px, 14/20 title, 12px meta);
   only their radius differs, so tighten the shared md radius to Claude's 6px
   row inside the sidebar only. */
html body [data-slot="sidebar"] [class*="sessionRow"],
html body [data-slot="sidebar"] [class*="projectRow"] {
  border-radius: 6px;
}

/* Flat Sessions list: Claude's chat list starts at the sidebar's content edge
   and keeps a thread's running state at the trailing edge, where the update
   time sits. The stock flat row always reserves a 16px leading status cell,
   even when no status is shown, so every title starts about 22px right of the
   "Sessions" label. Move that cell to the end of the row and start the title at
   the row's content edge. While a status marker is present, it takes the
   trailing seat and the relative time yields to it. Scoped to the flat list so
   Workspace-grouped rows keep their hierarchy. */
html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"] > [class*="slot"] {
  order: 3;
  width: auto;
  height: 20px;
  margin: 0;
}

html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"] > [class*="title"] {
  order: 0;
  margin-inline-start: 0;
}

html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"] > [class*="rowResting"] {
  order: 1;
}

html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"] > [class*="rowActions"] {
  order: 2;
}

html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(
    > [class*="slot"] > :not([data-slot="sidebar.session.row.leading"])
  )
  > [class*="rowResting"] [class*="time"] {
  display: none;
}

/* The hover action boxes overhang their 24px targets by 4px on each side, so
   keep the status marker clear of them while it holds the trailing seat. */
html body [data-slot="sidebar"] [class*="flatList"] [class*="sessionRow"]:has(
    > [class*="slot"] > :not([data-slot="sidebar.session.row.leading"])
  )
  > [class*="slot"] {
  margin-inline-start: 9px;
}

/* Sidebar head: no wordmark, no full-width New Session bar. Claude's sidebar
   starts at its navigation, so the brand row and the New Session bar are
   removed; New Session lives as a (+) button in the Sessions header instead
   (client.tsx mounts it and proxies the stock button, which stays mounted
   here, hidden, so its action, shortcut and access gating remain stock). On
   macOS the toggle lives in the top strip, so the whole logo row goes;
   elsewhere the row keeps only its toggle. In the collapsed rail the whale
   mark goes too and the toggle rests as its panel icon instead of swapping
   on hover. */
html body [data-slot="sidebar"] [class*="brand"],
html body [data-slot="sidebar"] [class*="newSessionRow"],
html body [data-slot="sidebar"] [class*="railMark"] {
  display: none;
}

html[data-platform="darwin"] body [data-slot="sidebar"] [class*="logoRow"] {
  display: none;
}

html body [data-slot="sidebar"] [class*="collapsed"] [class*="toggle"] [class*="panelIcon"] {
  display: inline;
}

/* Sidebar top row: the Sessions header actions (search, New Session, view
   options, add workspace) ride in the toggle's row instead of a separate
   toolbar row, and the list starts directly under them. On macOS the stock
   top strip is 52px for the traffic lights and centres the toggle at y=25;
   elsewhere the expanded logo row is compressed to 44px and centres its
   toggle at y=28. The scroll region is pulled up under that row so the stock
   section header (label hidden below) fills it, with its bottom margin putting
   the list 4px under the strip. The Windows caption row keeps its own fixed
   chrome and is untouched. */
html:not([data-platform="darwin"]):not([data-windows-titlebar])
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [class*="logoRow"] {
  height: 44px;
  padding: 0 0 0 8px;
}

html:not([data-platform="darwin"]):not([data-windows-titlebar])
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [class*="scrollRegion"] {
  margin-top: -40px;
}

html[data-platform="darwin"]
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [class*="scrollRegion"] {
  margin-top: -45px;
}

html body
  [data-slot="sidebar"]
  [data-sidebar-workspace-header]
  [class*="sectionLabel"] {
  display: none;
}

html:not([data-windows-titlebar])
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-workspace-header]:not([data-claude-theme-off]) {
  box-sizing: border-box;
  height: 36px;
  /* Stop the box before the toggle's seat so it never overlays the toggle. */
  margin: 0 32px 8px 0;
  padding: 0 12px;
}

/* The pulled-up scroll region overlaps the toggle's row; keep the toggle
   above it so its hit target stays on top at the same screen position. */
html:not([data-windows-titlebar])
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-toggle] {
  position: relative;
  z-index: 2;
}

html[data-platform="darwin"]
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-workspace-header]:not([data-claude-theme-off]) {
  margin-bottom: 13px;
}

/* Search expands between the sidebar edge and the toggle. On macOS leave the
   traffic lights' corner clear; the collapsed icon cluster already sits right
   of it. Fullscreen moves the stock toggle to the strip's left edge, so the
   cluster follows it instead. */
html[data-platform="darwin"]
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-workspace-header]:not([data-claude-theme-off]):has([class*="searchExpanded"]) {
  padding-left: 72px;
}

html[data-platform="darwin"][data-fullscreen]
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-workspace-header]:not([data-claude-theme-off]) {
  margin-left: 40px;
  margin-right: 0;
  padding: 0 12px 0 0;
}

html[data-platform="darwin"][data-fullscreen]
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-workspace-header]
  [class*="searchSlot"] {
  margin-left: 0;
}

html[data-platform="darwin"][data-fullscreen]
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-workspace-header]:not([data-claude-theme-off]):has([class*="searchExpanded"]) {
  padding-left: 0;
}

/* The header controls overlap the window-drag top row, so each control takes
   itself out of the drag region; the rest of the strip stays draggable. */
html body
  [data-slot="sidebar"]
  [data-sidebar-workspace-header]
  :is(button, input, [class*="search"]) {
  -webkit-app-region: no-drag;
}

/* The stock navigation rows above the workspace browser are all hidden by this
   theme; drop their reserved grid gaps so the pulled-up header is the first
   row above the list. */
html:not([data-windows-titlebar])
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-scrollport] {
  grid-template-rows: 0px max-content 0px max-content;
}

html:not([data-windows-titlebar])
  body
  [data-slot="sidebar"]
  > div:not([class*="collapsed"])
  [data-sidebar-scrollport]
  > nav[aria-label] {
  margin-bottom: 0;
}

/* The header (+) is the same ghost icon button as its neighbours (search,
   view options, add workspace): 28px, ink at the secondary step, hover wash,
   inset focus ring. The stock cluster cap fits two 28px buttons; widen it
   for the third, keeping the search-expanded collapse to the stock rule. */
html body
  [data-slot="sidebar"]
  [data-sidebar-workspace-header]
  [class*="headerActions"]:not([class*="headerActionsHidden"]) {
  max-width: 92px;
}

html body .claude-new-session {
  flex: none;
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 28px;
  height: 28px;
  padding: 0;
  border: none;
  border-radius: var(--dsw-radius-sm);
  background: transparent;
  cursor: pointer;
  color: var(--dsw-alias-label-secondary);
}

@media (hover: hover) {
  html body .claude-new-session:hover {
    background: var(--dsw-alias-interactive-bg-hover);
  }
}

html body .claude-new-session:focus-visible {
  outline: var(--dsw-focus-ring-width) solid var(--dsw-focus-ring-color);
  outline-offset: -2px;
}

/* Rail header buttons are 36px in the primary ink; the (+) follows. */
html body [data-slot="sidebar"] [class*="rail"] .claude-new-session {
  width: 36px;
  height: 36px;
  border-radius: var(--dsw-radius-md);
  color: var(--dsw-alias-label-primary);
}

/* Sidebar chrome: the global panel launchers are product navigation, not
   conversation work, and Claude's sidebar has no equivalent rows. Hide the
   Automation tasks, Plugins and More entries; every other entry keeps the
   stock panel list behaviour. */
html body [data-slot="sidebar"] [class*="panelEntry"]:has(> button[aria-label="Automation tasks"]),
html body [data-slot="sidebar"] [class*="panelEntry"]:has(> button[aria-label="Plugins"]),
html body [data-slot="sidebar"] [class*="moreAnchor"] {
  display: none;
}

/* Menus: Claude's 6px gutter, 28px items with 6px radius. The :not() lifts
   these over the stock wrapper rules (\`.someMenu [role="menuitem"]\`) that set a
   40px item inside specific menus. */
html body [role="menu"]:not([data-claude-theme-off]) {
  border-radius: 10px;
  padding: 6px;
}

html body [role="menu"] [role="menuitem"]:not([data-claude-theme-off]),
html body [role="menu"] [role="menuitemcheckbox"]:not([data-claude-theme-off]),
html body [role="menu"] [role="menuitemradio"]:not([data-claude-theme-off]) {
  border-radius: 6px;
  min-height: 28px;
  padding: 4px 8px;
  line-height: 20px;
}

/* Dialogs: 14px panel, 15/20 titles, 8px fields and buttons, Claude's field
   ring. Stock dialogs ship a 44px field and 36px buttons. */
html body [role="dialog"] {
  border-radius: 14px;
}

html body [role="dialog"] [class*="_title_"] {
  font-size: 15px;
  line-height: 20px;
  font-weight: 520;
}

html body [role="dialog"] input:not([type="checkbox"]):not([type="radio"]):not([type="range"]) {
  box-sizing: border-box;
  height: 28px;
  padding: 0 8px;
  border: 1px solid var(--dsw-alias-border-l2);
  border-radius: 8px;
  background: var(--dsw-alias-bg-layer-1);
  font-size: 14px;
  line-height: 20px;
}

html body [role="dialog"] input:not([type="checkbox"]):not([type="radio"]):focus {
  outline: none;
  border-color: var(--dsw-focus-ring-color);
  box-shadow: 0 0 0 1px var(--dsw-focus-ring-color);
}

html body [role="dialog"] button[class*="_md_"]:not([data-claude-theme-off]) {
  height: 28px;
  padding: 0 12px;
  border-radius: 8px;
  font-weight: 435;
}

/* Select-style triggers inside dialogs follow the same 28px, 8px control. */
html body [role="dialog"] [aria-haspopup="listbox"] {
  height: 28px;
  padding: 0 8px;
  border-radius: 8px;
}

/* Conversation tabs: the active view is ink, not the information blue. */
html body [class*="tabActive"] {
  color: var(--dsw-alias-label-primary);
}

html body [class*="tabActive"]::after {
  background: var(--dsw-alias-label-primary);
}

/* Tooltips: 12/17 on the ink surface, 6px radius, no arrow. */
html body [role="tooltip"] {
  border-radius: 6px;
  font-size: 12px;
  line-height: 17px;
}

/* ---------------------------------------------------------------------------
 * Component skin
 *
 * Panels and chrome that keep their DSH layout but take Claude's card
 * material, chip shape and reading type. Selectors use the class fragments the
 * compiled CSS modules keep from their source names; the :not() lifts a rule
 * over stock wrapper selectors when one exists.
 * ------------------------------------------------------------------------- */

/* Tool rows: the inspect affordance is a 6px chip, not a pill. */
html body [class*="inspectButton"]:not([data-claude-theme-off]) {
  height: 18px;
  padding: 0 6px;
  border-radius: 6px;
  font-size: 11px;
}

/* The question tool row's action chip. */
html body [class*="panelButton"]:not([data-claude-theme-off]) {
  height: 20px;
  padding: 0 8px;
  border-radius: 6px;
}

/* Plugin market metadata chips. */
html body [class*="versionHint"] {
  border-radius: 6px;
}

/* Trajectory: active detail tab is ink, and the toolbar track is a small pill. */
html body [class*="detailTabActive"] {
  color: var(--dsw-alias-label-primary);
}

html body [class*="detailTabActive"]::after {
  background: var(--dsw-alias-label-primary);
}

html body [class*="controlTrack"] {
  border-radius: 6px;
}

/* Settings: 32px nav rows, 15/20 titles, 28px selects, 12px appearance cards. */
html body [role="dialog"] [class*="navCell"] {
  height: 32px;
  border-radius: 6px;
}

html body [role="dialog"] [class*="navTitle"] {
  font-size: 15px;
  line-height: 20px;
  font-weight: 520;
}

html body [role="dialog"] [class*="selector"] {
  height: 28px;
  border-radius: 8px;
}

html body [role="dialog"] [class*="themeCube"] {
  border-radius: 12px;
  padding: 16px;
}

/* Attachment remove badge: a rounded control, not a circle. */
html body [class*="remove"] {
  border-radius: 6px;
}

/* Notifications and account cards: the standard card radius. */
html body [data-front] {
  border-radius: 12px;
}

/* Document preview: a document reads in serif; code stays mono. */
html body [data-document-markdown] {
  font-family: var(--claude-font-serif);
  font-size: 16px;
  line-height: 26px;
  color: var(--dsw-alias-label-primary);
}

html body [data-document-markdown] :is(pre, code, kbd, samp) {
  font-family: var(--ds-font-family-code);
  font-size: 13px;
  line-height: 19px;
}

html body [data-document-markdown] :is(h1, h2, h3, h4, h5, h6) {
  font-family: var(--claude-font-serif);
  letter-spacing: 0;
  line-height: 1.3;
}

html body [data-document-markdown] h1 { font-size: 28px; }
html body [data-document-markdown] h2 { font-size: 22px; }
html body [data-document-markdown] h3 { font-size: 18px; }

/* Selection is an ink fill, not the platform blue. */
html body ::selection {
  background: rgb(0 0 0 / 16%);
}

html body[data-ds-dark-theme] ::selection {
  background: rgb(255 255 255 / 22%);
}

/* ---------------------------------------------------------------------------
 * Full Claude pass (2026-12-09)
 *
 * The design scan's remaining gaps, taken in one pass against the
 * anthropic-design product specs: markdown and code-block anatomy, turn
 * anatomy, tool/trajectory internals, approval/question panel internals,
 * composer popups, hero and sidebar chrome, right-sidebar and terminal,
 * diffs, switches, scrollbars, focus rings, entrance motion, icon weight
 * and narrow widths. Everything here is scoped the same way as the sections
 * above (html body, class fragments / stable data attributes), so a stock
 * restyle that drops a fragment loses one rule, not the theme.
 * ------------------------------------------------------------------------- */

/* Turn anatomy: the timestamp is caption meta, and the hover actions that
   carry a timestamp are 28px ghost icon buttons at an 8px radius. */
html body [data-chat-flow-kind] [class*="timeStart"],
html body [data-chat-flow-kind] [class*="timeEnd"] {
  font-size: 12px;
  line-height: 17px;
  color: var(--dsw-alias-label-tertiary);
}

html body
  [data-chat-flow-kind]
  [class*="actions"]:has([class*="timeStart"], [class*="timeEnd"], [class*="endInfo"])
  > button {
  height: 28px;
  min-width: 28px;
  padding: 6px;
  border-radius: 8px;
}

/* Markdown elements, assistant prose and document preview alike. Headings
   scale off the prose size at weight 520; body text keeps the voice above. */
html body [data-chat-flow-kind="assistant-step"] p {
  margin: 0;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h1, h2, h3, h4, h5, h6) {
  font-weight: 520;
  letter-spacing: 0;
  line-height: 1.25;
  margin: 20px 0 6px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h1) {
  font-size: 28px;
  margin-top: 24px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h2) {
  font-size: 22px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h3) {
  font-size: 18px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h4) {
  font-size: 16px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h5) {
  font-size: 15px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h6) {
  font-size: 14px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(h1, h2, h3, h4, h5, h6):first-child {
  margin-top: 0;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) a {
  color: var(--dsw-alias-link);
  text-decoration-thickness: 1px;
  text-underline-offset: 2px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(strong, b) {
  font-weight: 600;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) blockquote {
  margin: 12px 0;
  padding-left: 12px;
  border-left: 2px solid var(--dsw-alias-border-l3);
  color: var(--dsw-alias-label-secondary);
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) hr {
  height: 0;
  margin: 20px 0;
  border: 0;
  border-top: 1px solid var(--dsw-alias-border-l2);
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :is(ul, ol) {
  margin: 8px 0;
  padding-left: 24px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) li {
  margin: 2px 0;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) li::marker {
  color: var(--dsw-alias-label-tertiary);
}

/* Tables are data, so they speak Sans at footnote size even inside serif
   prose: hairline rows, a stronger header rule, no zebra fill. */
html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) table {
  width: 100%;
  border-collapse: collapse;
  font-family: var(--dsw-font-family);
  font-size: 13px;
  line-height: 19px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) th {
  padding: 6px 10px;
  border-bottom: 1px solid var(--dsw-alias-border-l2);
  color: var(--dsw-alias-label-secondary);
  font-weight: 520;
  text-align: left;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) td {
  padding: 6px 10px;
  border-bottom: 1px solid var(--dsw-alias-border-l1);
  color: var(--dsw-alias-label-primary);
}

/* Inline code is a quiet chip; blocks are the 12px card at 12x16. The stock
   banner (language + copy) above a block stays a 36px strip in 12px muted,
   and the block corners square off where the banner sits. */
html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) :not(pre) > code {
  padding: 1px 5px;
  border-radius: 6px;
  background: var(--dsw-alias-markdown-inline-code);
  box-shadow: inset 0 0 0 1px var(--dsw-alias-border-l1);
  font-family: var(--ds-font-family-code);
  font-size: 13px;
  line-height: 19px;
}

html body :is([data-chat-flow-kind="assistant-step"], [data-document-markdown]) pre {
  margin: 12px 0;
  padding: 12px 16px;
  overflow: auto;
  border-radius: 12px;
  background: var(--dsw-alias-markdown-code-block);
  box-shadow: inset 0 0 0 1px var(--dsw-alias-border-l1);
  font-family: var(--ds-font-family-code);
  font-size: 13px;
  line-height: 19px;
}

html body [data-code-block-banner] {
  display: flex;
  align-items: center;
  justify-content: space-between;
  min-height: 36px;
  padding: 0 8px 0 16px;
  border-radius: 12px 12px 0 0;
  background: var(--dsw-alias-markdown-code-block-banner);
  color: var(--dsw-alias-label-tertiary);
  font-family: var(--dsw-font-family);
  font-size: 12px;
  line-height: 17px;
}

html body [data-code-block-banner] button {
  height: 24px;
  padding: 0 8px;
  border: 0;
  border-radius: 6px;
  background: transparent;
  color: var(--dsw-alias-label-secondary);
  font-size: 12px;
  font-weight: 435;
}

html body [data-code-block-banner] button:hover {
  background: var(--dsw-alias-interactive-bg-hover);
  color: var(--dsw-alias-label-primary);
}

html body [data-code-block-banner] + pre {
  margin-top: 0;
  border-radius: 0 0 12px 12px;
}

/* Keyboard hints: a transparent cap, hairline ring, 4px radius, no fill. */
html body kbd {
  padding: 1px 6px;
  border: 1px solid var(--dsw-alias-border-l4);
  border-radius: 4px;
  background: transparent;
  color: var(--dsw-alias-label-tertiary);
  font-family: var(--ds-font-family-code);
  font-size: 12px;
  line-height: 17px;
}

/* Tool and trajectory internals: cards at the 12px step with 16px padding,
   tree rows at 6px, timeline spans softened to 3px with the user span in
   ink instead of the information blue. */
html body [class*="ioCard"] {
  border-radius: 12px;
  background: var(--dsw-alias-markdown-code-block);
}

html body [class*="ioLabel"] {
  font-size: 12px;
  line-height: 17px;
}

html body [data-inspect] {
  border-radius: 12px;
  background: var(--dsw-alias-markdown-code-block);
}

html body [data-inspect] > [class*="list"] > [class*="item"] {
  padding: 12px 16px;
}

html body [data-inspect] [class*="caption"] {
  padding: 12px 16px 4px;
  font-size: 12px;
  line-height: 17px;
}

html body [class*="subCalls"] {
  margin-left: 16px;
}

html body [class*="callRow"] {
  border-radius: 6px;
}

html body [data-timeline-span] {
  border-radius: 3px;
}

html body [data-timeline-span="user"] {
  background: var(--dsw-alias-label-secondary);
}

html body [class*="selectionEdges"]::before,
html body [class*="selectionEdges"]::after,
html body [class*="hoverLine"] {
  background: var(--dsw-alias-label-secondary);
}

/* Approval, question and plan panels: the floating warning popover takes
   the dialog material, tags become 20px neutral badges, panel actions take
   the 28px control, option rows sit at 6px, and the question composer's
   circular icon button squares off with every other iconButton. */
html body [class*="warningPopover"] {
  border-radius: 14px;
  box-shadow: var(--dsw-elevation-prominent);
}

html body [class*="warningTag"] {
  height: 20px;
  padding: 0 6px;
  border-radius: 6px;
  font-size: 12px;
  font-weight: 500;
}

html body [class*="actionRow"] {
  gap: 8px;
  padding: 12px 16px;
}

html body [class*="actionRow"] button,
html body [class*="footerActions"] button,
html body [class*="previewActions"] button {
  height: 28px;
  padding: 0 12px;
  border-radius: 8px;
  font-size: 14px;
  font-weight: 435;
}

html body [class*="optionRow"] {
  border-radius: 6px;
}

html body [class*="optionRow"] [class*="badge"] {
  border-radius: 6px;
  background: var(--dsw-alias-interactive-bg-hover);
  color: var(--dsw-alias-label-secondary);
  font-size: 11px;
  font-weight: 500;
}

html body [class*="iconButton"] {
  border-radius: 8px;
}

/* Composer popups and controls: listboxes take the menu material (10px,
   6px gutter, 28px items), the model select and menu triggers take the
   28px control, chips sit at 6px, and attachment progress is ink. */
html body [role="listbox"]:not([data-claude-theme-off]) {
  padding: 6px;
  border-radius: 10px;
  background: var(--dsw-specific-menu);
  box-shadow: var(--dsw-elevation-prominent);
}

html body [role="option"] {
  min-height: 28px;
  padding: 4px 8px;
  border-radius: 6px;
  font-size: 14px;
  line-height: 20px;
}

html body [data-composer-card] button[aria-label="Add files or run commands"] {
  border-radius: 8px;
}

html body [data-composer-card] [aria-haspopup="menu"] {
  height: 28px;
  border-radius: 8px;
}

html body [data-composer-card] [class*="select"] {
  height: 28px;
  border-radius: 8px;
  font-size: 14px;
  font-weight: 435;
}

html body [data-composer-card] [class*="chip"] {
  border-radius: 6px;
}

html body [data-composer-card] [class*="progressBar"] {
  border-radius: 6px;
  background: var(--dsw-alias-brand-primary);
}

html body [data-composer-card] [class*="thumbnail"] {
  border-radius: 12px;
}

/* Hero: the greeting takes the display step (38/44, weight 300), the
   preview badge becomes a neutral chip, and the workspace picker and
   creation-card controls take the 28px control. */
html body [data-phase="hero"] [class*="headline"] {
  font-size: 38px;
  font-weight: 300;
  line-height: 44px;
}

html body [data-phase="hero"] [class*="previewBadge"] {
  border-color: var(--dsw-alias-border-l1);
  border-radius: 6px;
  background: var(--dsw-alias-interactive-bg-hover);
  color: var(--dsw-alias-label-secondary);
  font-family: var(--dsw-font-family);
}

html body [data-phase="hero"] [class*="workspace"]:not(.claude-workspace) {
  border-radius: 8px;
  font-weight: 435;
}

html body [class*="locationButton"] {
  height: 28px;
  border-radius: 8px;
  font-weight: 435;
}

html body [class*="infoButton"] {
  border-radius: 8px;
}

/* Sidebar chrome: the wordmark and the full-width New Session bar are
   removed in the sidebar-head section above (New Session lives in the
   Sessions header as the (+) button); here the filter field takes the
   quiet field material and group labels are 12px muted sentence case. */

/* The account trigger is the sidebar footer: a 32px row at 6px, secondary
   ink at rest and primary on hover, like Claude's account row. Its label
   is stock text (More when signed out, the account name when signed in). */
html body [data-slot="sidebar"] button[aria-label="Account menu"] {
  height: 32px;
  padding: 0 8px;
  border-radius: 6px;
  color: var(--dsw-alias-label-secondary);
  font-size: 14px;
  line-height: 20px;
  font-weight: 400;
}

html body [data-slot="sidebar"] button[aria-label="Account menu"]:hover {
  background: var(--dsw-alias-interactive-bg-hover);
  color: var(--dsw-alias-label-primary);
}

html body [data-slot="sidebar"] input[type="search"] {
  height: 28px;
  padding: 0 8px;
  border: 1px solid transparent;
  border-radius: 8px;
  background: color-mix(in srgb, var(--dsw-alias-label-primary) 5%, transparent);
  color: var(--dsw-alias-label-primary);
  font-size: 14px;
  line-height: 20px;
}

html body [data-slot="sidebar"] input[type="search"]:focus {
  border-color: var(--dsw-alias-border-l2);
  background: var(--dsw-alias-bg-layer-1);
  outline: none;
}

html body [data-slot="sidebar"] [class*="groupLabel"],
html body [data-slot="sidebar"] [class*="sectionLabel"] {
  color: var(--dsw-alias-label-tertiary);
  font-size: 12px;
  font-weight: 400;
  line-height: 17px;
  letter-spacing: 0;
  text-transform: none;
}

/* Right sidebar and terminal: pane titles are caption meta, and the
   terminal face is SF Mono. xterm measures its cells from the ui-theme
   terminalFontFamily option (set in the profile), this rule covers the
   DOM rows and any CSS-reading surface. */
html body [class*="tabTitle"] {
  color: var(--dsw-alias-label-tertiary);
  font-size: 12px;
  font-weight: 400;
  line-height: 17px;
}

html body .xterm {
  font-family: "SF Mono", ui-monospace, SFMono-Regular, Menlo, Consolas, monospace;
}

/* Diffs: hunk headers are caption meta and diff lines read in the code
   voice at 13/20. Line fills are the token tints above. */
html body [data-review-view] [class*="hunkHeader"] {
  padding: 4px 8px;
  color: var(--dsw-alias-label-tertiary);
  font-size: 12px;
  line-height: 17px;
}

html body [data-review-view] [class*="sideLine"] {
  font-family: var(--ds-font-family-code);
  font-size: 13px;
  line-height: 20px;
}

/* Switches are ink, not blue or green: track at ink 20% (10% on dark) and
   the primary fill when on. Native checkboxes, radios and sliders take the
   primary as their accent. */
html body [role="switch"] {
  background: color-mix(in srgb, var(--dsw-alias-label-primary) 20%, transparent);
}

html body[data-ds-dark-theme] [role="switch"] {
  background: color-mix(in srgb, var(--dsw-alias-label-primary) 10%, transparent);
}

html body [role="switch"][aria-checked="true"] {
  background: var(--dsw-alias-brand-primary);
}

html body :is([type="checkbox"], [type="radio"], [type="range"]) {
  accent-color: var(--dsw-alias-brand-primary);
}

/* Plugin market actions take the 28px control. */
html body [class*="marketButton"] {
  height: 28px;
  padding: 0 12px;
  border-radius: 8px;
  font-size: 14px;
  font-weight: 435;
}

/* Attachment rail arrows square off and lift on the soft elevation. */
html body [class*="arrowLeft"],
html body [class*="arrowRight"] {
  border-radius: 8px;
  box-shadow: var(--dsw-elevation-soft);
}

/* Scrollbars: thin, quiet ink at 18%, stronger on hover, over any surface
   that does not already define its own (those keep theirs). */
html body * {
  scrollbar-width: thin;
  scrollbar-color: rgb(0 0 0 / 24%) transparent;
}

html body[data-ds-dark-theme] * {
  scrollbar-color: rgb(255 255 255 / 24%) transparent;
}

html body ::-webkit-scrollbar {
  width: 8px;
  height: 8px;
}

html body ::-webkit-scrollbar-thumb {
  border: 2px solid transparent;
  border-radius: 6px;
  background: rgb(0 0 0 / 18%);
  background-clip: padding-box;
}

html body ::-webkit-scrollbar-thumb:hover {
  background: rgb(0 0 0 / 28%);
  background-clip: padding-box;
}

html body[data-ds-dark-theme] ::-webkit-scrollbar-thumb {
  background: rgb(255 255 255 / 20%);
  background-clip: padding-box;
}

html body[data-ds-dark-theme] ::-webkit-scrollbar-thumb:hover {
  background: rgb(255 255 255 / 32%);
  background-clip: padding-box;
}

html body ::-webkit-scrollbar-track {
  background: transparent;
}

/* Focus: the accent ring with its soft glow, on every control. The composer
   text field is the one exception: it is nearly always focused, so it never
   wears the ring (its buttons still do). */
html body :focus-visible {
  outline: none;
  box-shadow:
    0 0 0 1px var(--dsw-focus-ring-color),
    0 0 6px 1px color-mix(in srgb, var(--dsw-focus-ring-color) 12%, transparent);
}

html body[data-ds-dark-theme] :focus-visible {
  box-shadow:
    0 0 0 1px var(--dsw-focus-ring-color),
    0 0 6px 1px color-mix(in srgb, var(--dsw-focus-ring-color) 60%, transparent);
}

html body [data-composer-card] :is(textarea, [contenteditable], [class*="input"]):focus-visible {
  box-shadow: none;
}

/* Entrance motion: opacity only (popover placement owns transforms), menus
   and tooltips at the 120ms snap, dialogs at 200ms. Reduced motion stops
   all of it, joined by the editor pulse above. */
@keyframes claude-fade-in {
  from {
    opacity: 0;
  }

  to {
    opacity: 1;
  }
}

html body [role="menu"]:not([data-claude-theme-off]),
html body [role="listbox"],
html body [role="tooltip"] {
  animation: claude-fade-in 120ms var(--ds-ease-in-out);
}

html body [role="dialog"] {
  animation: claude-fade-in 200ms var(--ds-ease-in-out);
}

@media (prefers-reduced-motion: reduce) {
  html body [role="menu"],
  html body [role="listbox"],
  html body [role="tooltip"],
  html body [role="dialog"] {
    animation: none;
  }
}

/* Line icons at Claude's 1.5px stroke in the dense chrome. */
html body [data-slot="sidebar"] svg,
html body [data-composer-card] svg {
  stroke-width: 1.5px;
}

/* Narrow widths: the display greeting steps down and the user bubble may
   use the full measure. The stock layout breakpoints stay in charge of
   the sidebar and column widths. */
@media (max-width: 900px) {
  html body [data-phase="hero"] [class*="headline"] {
    font-size: 32px;
    line-height: 38px;
  }
}

@media (max-width: 720px) {
  html body [data-phase="hero"] [class*="headline"] {
    font-size: 26px;
    line-height: 32px;
  }

  html body [data-chat-flow-kind="user"] [class*="userStack"] {
    max-width: 100%;
  }
}


/* ---------------------------------------------------------------------------
   Right-sidebar editor

   The editor plugin owns structure and behaviour; this sheet owns the Claude
   design language. The plugin reads the --claude-editor-* tokens above to build
   Monaco's theme, so syntax, gutter, widgets and chrome stay one palette.
   --------------------------------------------------------------------------- */

html body .ase-page {
  background: var(--claude-editor-bg);
}

html body .ase-editor {
  /* The page sits behind the rounded code card, like Claude's code blocks. */
  background: var(--dsw-alias-bg-base);
}

html body .ase-page,
html body .ase-editor {
  color: var(--dsw-alias-label-primary);
}

html body .ase-editor .ase-header {
  border-bottom-color: transparent;
}

html body .ase-header {
  gap: 5px;
  padding: 9px 10px 8px;
  border-bottom: 1px solid var(--dsw-alias-border-l1);
}

html body .ase-header-row {
  gap: 6px;
}

html body .ase-worktree-name {
  font-size: 13px;
  font-weight: 520;
  line-height: 18px;
  letter-spacing: 0;
}

html body .ase-badge {
  height: 18px;
  padding: 0 6px;
  border-color: var(--dsw-alias-border-l1);
  border-radius: 6px;
  color: var(--dsw-alias-label-tertiary);
  font-size: 10.5px;
  font-weight: 500;
  line-height: 16px;
  letter-spacing: 0;
}

html body .ase-badge[data-tone="branch"] {
  border-color: var(--dsw-alias-border-l2);
  color: var(--dsw-alias-label-secondary);
}

html body .ase-path {
  color: var(--dsw-alias-label-tertiary);
  font-size: 10.5px;
  line-height: 15px;
}

html body .ase-tool {
  width: 24px;
  height: 24px;
  border-radius: 6px;
  color: var(--dsw-alias-label-secondary);
  transition: background-color 60ms var(--ds-ease-in-out), color 60ms var(--ds-ease-in-out);
}

html body .ase-tool:hover:not(:disabled) {
  background: var(--dsw-alias-interactive-bg-hover);
  color: var(--dsw-alias-label-primary);
}

html body .ase-tool:focus-visible {
  outline: none;
  box-shadow: 0 0 0 1.5px var(--dsw-focus-ring-color);
}

html body .ase-filter {
  height: 28px;
  padding: 0 8px;
  border: 1px solid var(--dsw-alias-border-l1);
  border-radius: 8px;
  background: var(--dsw-alias-bg-layer-1);
  color: var(--dsw-alias-label-primary);
  font-size: 12px;
  line-height: 20px;
}

html body .ase-filter::placeholder {
  color: var(--dsw-alias-label-tertiary);
}

html body .ase-filter:focus {
  border-color: var(--dsw-focus-ring-color);
  box-shadow: 0 0 0 1px var(--dsw-focus-ring-color);
  outline: none;
}

html body .ase-tree {
  padding: 6px 6px 16px;
}

html body .ase-row {
  gap: 5px;
  height: 26px;
  padding-right: 8px;
  border-radius: 6px;
  font-size: 13px;
}

html body .ase-row:hover {
  background: var(--dsw-alias-interactive-bg-hover);
}

html body .ase-row[data-current="true"] {
  background: var(--dsw-alias-interactive-bg-active);
}

html body .ase-row[data-kind="directory"] .ase-row-name {
  font-weight: 500;
}

html body .ase-glyph,
html body .ase-twisty,
html body .ase-row[data-kind="directory"] .ase-glyph {
  color: var(--dsw-alias-label-tertiary);
}

html body .ase-twisty {
  width: 14px;
  height: 14px;
}

html body .ase-glyph {
  width: 15px;
  height: 15px;
}

html body .ase-message {
  padding: 10px 12px;
  color: var(--dsw-alias-label-tertiary);
  font-size: 12px;
  line-height: 18px;
}

html body .ase-error {
  padding: 7px 10px;
  border-bottom: 1px solid var(--dsw-alias-border-l1);
  color: var(--dsw-alias-state-error-primary);
  font-size: 11.5px;
  line-height: 16px;
}

html body .ase-editor-title-name {
  font-size: 13px;
  font-weight: 500;
}

html body .ase-dirty {
  width: 5px;
  height: 5px;
  background: var(--dsw-alias-label-secondary);
}

html body .ase-editor-body {
  margin: 8px 10px;
  border: 1px solid var(--claude-editor-widget-border);
  border-radius: 12px;
  background: var(--claude-editor-bg);
  overflow: hidden;
}

html body .ase-editor-body > .monaco-editor {
  border-radius: 11px;
}

html body .ase-editor .ase-status {
  border-top-color: transparent;
}

html body .ase-status {
  position: relative;
  gap: 10px;
  height: 26px;
  padding: 0 10px;
  border-top: 1px solid var(--dsw-alias-border-l1);
  color: var(--dsw-alias-label-tertiary);
  font-size: 10.5px;
  line-height: 16px;
}

html body .ase-status > span {
  min-width: 0;
  overflow: hidden;
  text-overflow: ellipsis;
}

html body .ase-status > span:first-child {
  flex: none;
}

html body .ase-status-spacer {
  margin-left: auto;
}

html body .ase-saving {
  color: var(--dsw-alias-label-secondary);
}

/* Language-server state: a status dot, not a colored badge. */
html body .ase-lsp {
  display: inline-flex;
  flex: none;
  align-items: center;
  gap: 5px;
  color: var(--dsw-alias-label-tertiary);
  white-space: nowrap;
}

html body .ase-lsp-dot {
  width: 6px;
  height: 6px;
  border-radius: 50%;
  background: var(--dsw-alias-label-dimmed);
}

html body .ase-lsp[data-state="ready"] .ase-lsp-dot {
  background: var(--dsw-alias-state-success-primary);
}

html body .ase-lsp[data-state="starting"] .ase-lsp-dot {
  background: var(--dsw-alias-state-warn-primary);
  animation: ase-lsp-pulse 1.1s var(--ds-ease-in-out) infinite;
}

html body .ase-lsp[data-state="error"] .ase-lsp-dot {
  background: var(--dsw-alias-state-error-primary);
}

@keyframes ase-lsp-pulse {
  50% {
    opacity: 0.35;
  }
}

@media (prefers-reduced-motion: reduce) {
  html body .ase-lsp[data-state="starting"] .ase-lsp-dot {
    animation: none;
  }
}

/* Problems: a quiet status-bar count opening Claude's 10px floating panel. */
html body .ase-problems-anchor {
  position: static;
  display: inline-flex;
  flex: none;
}

html body .ase-status-button {
  display: inline-flex;
  align-items: center;
  gap: 4px;
  height: 20px;
  padding: 0 5px;
  border: 0;
  border-radius: 6px;
  background: transparent;
  color: inherit;
  font: inherit;
  cursor: pointer;
}

html body .ase-status-button:hover {
  background: var(--dsw-alias-interactive-bg-hover);
  color: var(--dsw-alias-label-secondary);
}

html body .ase-status-button:focus-visible {
  outline: none;
  box-shadow: 0 0 0 1.5px var(--dsw-focus-ring-color);
}

html body .ase-status-button[data-tone="error"] {
  color: var(--dsw-alias-state-error-primary);
}

html body .ase-status-button[data-tone="warning"] {
  color: var(--dsw-alias-state-warn-label);
}

html body .ase-problems {
  position: absolute;
  right: 8px;
  bottom: calc(100% + 6px);
  z-index: 40;
  width: min(360px, calc(100% - 16px));
  max-height: 300px;
  overflow: auto;
  padding: 6px;
  border: 1px solid var(--claude-editor-widget-border);
  border-radius: 10px;
  background: var(--claude-editor-widget-bg);
  color: var(--claude-editor-widget-fg);
  box-shadow: var(--dsw-elevation-prominent);
}

html body .ase-problem {
  display: flex;
  gap: 7px;
  align-items: flex-start;
  width: 100%;
  padding: 6px 7px;
  border: 0;
  border-radius: 6px;
  background: transparent;
  color: inherit;
  font: inherit;
  text-align: left;
  cursor: pointer;
}

html body .ase-problem:hover {
  background: var(--claude-editor-widget-row);
}

html body .ase-problem:focus-visible {
  outline: none;
  box-shadow: 0 0 0 1.5px var(--dsw-focus-ring-color);
}

html body .ase-problem-severity {
  display: inline-flex;
  flex: none;
  margin-top: 2px;
}

html body .ase-problem[data-severity="error"] .ase-problem-severity {
  color: var(--dsw-alias-state-error-primary);
}

html body .ase-problem[data-severity="warning"] .ase-problem-severity {
  color: var(--dsw-alias-state-warn-primary);
}

html body .ase-problem[data-severity="info"] .ase-problem-severity,
html body .ase-problem[data-severity="hint"] .ase-problem-severity {
  color: var(--dsw-alias-state-business-primary);
}

html body .ase-problem-copy {
  display: flex;
  flex: 1;
  flex-direction: column;
  gap: 1px;
  min-width: 0;
}

html body .ase-problem-message {
  color: var(--claude-editor-widget-fg);
  font-size: 12px;
  line-height: 17px;
  overflow-wrap: anywhere;
}

html body .ase-problem-location {
  color: var(--dsw-alias-label-tertiary);
  font-family: var(--dsh-font-family-code);
  font-size: 10.5px;
  line-height: 15px;
}

html body .ase-problems-empty {
  padding: 10px;
  color: var(--dsw-alias-label-tertiary);
  font-size: 12px;
  line-height: 18px;
}

/* Monaco's own floating surfaces should read as Claude panels, not stock. */
html body .ase-editor .suggest-widget,
html body .ase-editor .monaco-hover,
html body .ase-editor .parameter-hints-widget,
html body .ase-editor .find-widget,
html body .ase-editor .peekview-widget,
html body .ase-editor .context-view .monaco-menu {
  border: 1px solid var(--claude-editor-widget-border);
  border-radius: 10px;
  box-shadow: var(--dsw-elevation-prominent);
}

html body .ase-editor .context-view .monaco-menu {
  padding: 5px;
}

html body .ase-editor .context-view .monaco-menu .action-item {
  border-radius: 6px;
}

html body .ase-editor .monaco-scrollable-element > .scrollbar > .slider {
  border-radius: 6px;
}
`;var z=e=>e,L=e=>e,C=e=>e.blank;function A(e){if(e!==void 0)return e.split(/[/\\]/u).filter(Boolean).at(-1)}function T(e,o,w){let b=w.items.find(y=>y.sessionIds.includes(e)),u=o.byId[e]?.cwd,h=b?.title??A(u);if(!(h===void 0||h===""))return{name:h,path:b?.path??u}}window.__ModuleLoader__.load({id:"@local/amirreza-ui-claude-theme",factory(e){let o=e("react");function w(){return o.createElement("svg",{width:"12",height:"12",viewBox:"0 0 16 16",fill:"none",stroke:"currentColor",strokeWidth:"1.2",strokeLinecap:"round",strokeLinejoin:"round","aria-hidden":"true"},o.createElement("path",{d:"M2.4 4.9c0-.6.5-1.1 1.1-1.1h2.7l1.3 1.3h4.9c.6 0 1.1.5 1.1 1.1v5.2c0 .6-.5 1.1-1.1 1.1H3.5c-.6 0-1.1-.5-1.1-1.1V4.9Z"}))}function b(t){return function({sessionId:f,useSession:n,useSessions:c,useWorkspaces:r}){let d=n(C),x=c(L),g=r(z),a=T(f,x,g);return d||a===void 0?null:o.createElement("span",{className:`claude-workspace claude-workspace-${t}`,"data-claude-workspace":t,title:a.path},o.createElement(w,null),o.createElement("span",{className:"claude-workspace-text"},a.name))}}function u({sessionId:t,useSessions:s,useWorkspaces:f}){let n=s(L),c=f(z),r=T(t,n,c);return r===void 0?null:o.createElement("span",{className:"claude-workspace claude-workspace-row","data-claude-workspace":"row",title:r.path},o.createElement(w,null),o.createElement("span",{className:"claude-workspace-text"},r.name))}let h=b("header"),y=b("composer");return{inject:["slots"],apply(t){t.effect(()=>{let s=document.createElement("style");return s.dataset.claudeTheme="",s.textContent=S,document.head.append(s),()=>s.remove()},"claude theme: stylesheet"),t.effect(()=>{let s="claude-new-session",f='<svg width="16" height="16" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linecap="round" aria-hidden="true"><path d="M8 3v10M3 8h10"/></svg>';function n(a){return a.querySelector('[class*="newSessionRow"] button')}function c(a,m){let i=m.getAttribute("aria-label")??"New session";a.getAttribute("aria-label")!==i&&a.setAttribute("aria-label",i),a.title!==i&&(a.title=i);let l=m.getAttribute("aria-keyshortcuts");l===null?a.removeAttribute("aria-keyshortcuts"):a.getAttribute("aria-keyshortcuts")!==l&&a.setAttribute("aria-keyshortcuts",l)}function r(){let a=document.querySelectorAll('[data-slot="sidebar"] [data-sidebar-workspace-header]');for(let m of a){let i=m.closest('[data-slot="sidebar"]'),l=m.querySelector('[class*="headerActions"]');if(i===null||l===null)continue;let v=n(i),k=l.querySelector(`:scope > .${s}`);if(v===null){k?.remove();continue}if(k!==null){c(k,v);continue}let p=document.createElement("button");p.type="button",p.className=s,p.innerHTML=f,c(p,v),p.addEventListener("click",()=>{n(i)?.click()}),l.prepend(p)}}let d,x=()=>{d===void 0&&(d=window.setTimeout(()=>{d=void 0,r()},200))},g=new MutationObserver(x);return g.observe(document.documentElement,{childList:!0,subtree:!0}),r(),()=>{g.disconnect(),d!==void 0&&window.clearTimeout(d),document.querySelectorAll(`.${s}`).forEach(a=>a.remove())}},"claude theme: sidebar new-session button"),t.slots.inject("conversation.session.header.actions",()=>t.slots.register({name:"conversation.session.header.actions",id:"claude.workspace",order:-10},h)),t.slots.inject("conversation.input.left",()=>t.slots.register({name:"conversation.input.left",id:"claude.workspace",order:0},y)),t.slots.inject("sidebar.session.row.trailing",()=>t.slots.register({name:"sidebar.session.row.trailing",id:"claude.workspace-chip",order:0},u))}}}});})();
