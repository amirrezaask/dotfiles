(()=>{var e=`/*
 * Claude desktop design language for the DeepSeek Harness Web UI.
 *
 * Values are measured from the installed Claude desktop app (6.28899.6,
 * 2026-11-21): warm ivory ground, #141413 ink, clay accents, 16/22 serif
 * prose, 14px composer. The palette is applied to the Harness alias tokens,
 * so every stock surface follows without forking a component.
 *
 * Fonts: Claude ships Anthropic Sans/Serif, which are proprietary. They are
 * named first here and used when installed locally; otherwise the stack falls
 * back to the system sans and Georgia. No font bytes are committed.
 */

html:root {
  /* Type: Anthropic's families when present, native fallbacks otherwise. */
  --dsh-font-family-text-default: "Anthropic Sans", -apple-system, BlinkMacSystemFont,
    "Segoe UI", "Helvetica Neue", Arial, sans-serif;
  --dsh-font-family-code-default: ui-monospace, "SF Mono", SFMono-Regular, Menlo, Monaco,
    Consolas, "Liberation Mono", monospace;
  --claude-font-serif: "Anthropic Serif", "Source Serif 4", Newsreader, Georgia,
    "Times New Roman", serif;
  --dsw-font-family-brand: "Anthropic Sans", var(--dsh-font-family-text-default);

  /* Shape: 8 controls, 10 panels, 12 cards, 14 composer, 6 rows. */
  --dsw-radius-xs: 6px;
  --dsw-radius-sm: 8px;
  --dsw-radius-md: 10px;
  --dsw-radius-lg: 12px;
  --dsw-radius-xl: 16px;
  --dsw-radius-panel: 14px;

  /* Motion: Claude's snap curve, faster than the Harness default. */
  --ds-ease-in-out: cubic-bezier(0.32, 0.72, 0, 1);
  --ds-transition-duration-fast: 60ms;
  --ds-transition-duration: 120ms;
  --ds-transition-duration-slow: 200ms;

  --dsw-focus-ring-color: #2c84db;
  --dsw-focus-ring-width: 1.5px;
}

html body {
  /* Surfaces: page, ground/sidebar, raised panels, popovers. */
  /* Brand register: warm paper. The conversation column is anthropic.com's
     ivory page; the sidebar sits a step deeper, like its nav. */
  --dsw-alias-bg-base: #faf9f5;
  --dsw-alias-bg-document-preview: #f5f4ed;
  --dsw-alias-label-document-preview: #3d3d3a;
  --dsw-alias-bg-layer-1: #ffffff;
  --dsw-alias-bg-layer-2: #ffffff;
  --dsw-alias-bg-layer-3: #ffffff;
  --dsw-alias-bg-module-platform: #f0eee6;
  --dsw-alias-bg-multi-select: #f0eee6;
  --dsw-alias-bg-overlay: #ffffff;
  --dsw-alias-bg-skeleton: rgb(20 20 19 / 4%);

  /* Ink at its three useful steps. */
  --dsw-alias-label-primary: #141413;
  --dsw-alias-label-secondary: #3d3d3a;
  --dsw-alias-label-tertiary: #73726c;
  --dsw-alias-label-caption: #73726c;
  --dsw-alias-label-dimmed: #b0aea5;
  --dsw-alias-label-primary-dimmed: #141413;
  --dsw-alias-label-primary-inverted: #faf9f5;
  --dsw-alias-label-primary-foreground: #faf9f5;
  --dsw-alias-label-on-color: #ffffff;
  --dsw-alias-label-primary-bluish: #1757ac;
  --dsw-alias-label-deep-diving: #8a4a35;
  --dsw-alias-label-deep-diving-shimmer: rgb(138 74 53 / 40%);
  --dsw-alias-label-shimmer: rgb(20 20 19 / 30%);
  --dsw-alias-menu-icon: #3d3d3a;
  --dsw-alias-link: #2c84db;

  /* Hairlines are the same ink, never a gray hex per use. */
  --dsw-alias-border-l1: rgb(20 20 19 / 8%);
  --dsw-alias-border-l2: rgb(20 20 19 / 12%);
  --dsw-alias-border-l2-darkmode-thin: rgb(20 20 19 / 12%);
  --dsw-alias-border-l3: rgb(20 20 19 / 12%);
  --dsw-alias-border-l4: rgb(20 20 19 / 20%);
  --dsw-alias-border-selected: #87867f;
  --dsw-alias-border-inverted: transparent;
  --dsw-alias-border-inverted2: transparent;

  /* Quiet fills. */
  --dsw-alias-interactive-bg-hover: rgb(20 20 19 / 5%);
  --dsw-alias-interactive-bg-hover-solid: #f0eee6;
  --dsw-alias-interactive-bg-hover-accent: rgb(20 20 19 / 8%);
  --dsw-alias-interactive-bg-hover-danger: rgb(191 77 67 / 6%);
  --dsw-alias-interactive-bg-active: rgb(20 20 19 / 10%);

  /* Actions: ink primary, clay as a signature, blue only for information. */
  --dsw-alias-brand-primary: #141413;
  --dsw-alias-brand-text: #141413;
  --dsw-alias-brand-primary-invert: #faf9f5;
  --dsw-alias-brand-primary-new-colorprimary-new-color: #2c84db;
  --dsw-alias-button-primary-fill: #141413;
  --dsw-alias-button-primary-hover: #3d3d3a;
  --dsw-alias-button-primary-dimmed: #f0eee6;
  --dsw-alias-button-contrast-fill: #3d3d3a;
  --dsw-alias-button-elevated-fill: #ffffff;
  --dsw-alias-button-floating-fill: #ffffff;
  --dsw-alias-button-floating-hover: #f5f4ed;
  --dsw-alias-button-ghost-active-fill: #f0eee6;
  --dsw-alias-button-ghost-active-border: #d1cfc5;
  --dsw-alias-button-ghost-active-hover: #e8e6dc;
  --dsw-alias-button-info-fill: #2c84db;
  --dsw-alias-button-info-hover: #2171ca;

  /* Cards, code and message material. */
  --dsw-alias-card-fill: #faf9f5;
  --dsw-alias-card-fill-hover: #f5f4ed;
  --dsw-alias-card-tile-fill: rgb(255 255 255 / 50%);
  --dsw-alias-markdown-inline-code: #f0eee6;
  --dsw-alias-markdown-code-block: #f5f4ed;
  --dsw-alias-markdown-code-block-banner: #f0eee6;
  --dsw-alias-markdown-code-segment-selected: #ffffff;
  --dsw-alias-markdown-code-segment-unselected: #f0eee6;
  --dsw-alias-markdown-tag: #f0eee6;
  --dsw-alias-markdown-citation: #f0eee6;
  --dsw-alias-markdown-placeholder: #e8e6dc;
  --dsw-alias-turn-trigger-bg: var(--dsw-alias-markdown-code-block);
  --dsw-alias-turn-trigger-bg-hover: var(--dsw-alias-interactive-bg-hover);
  --dsw-specific-bubble: rgb(20 20 19 / 5%);
  --dsw-specific-bubble-highlight: rgb(20 20 19 / 10%);
  --dsw-specific-file-upload-track: rgb(0 0 0 / 8%);

  /* Semantic color: only when it carries state. */
  --dsw-alias-state-business-primary: #2c84db;
  --dsw-alias-state-business-tertiary: #e8f1fc;
  --dsw-alias-state-error-primary: #bf4d43;
  --dsw-alias-state-error-secondary: #d4776f;
  --dsw-alias-state-success-primary: #10a122;
  --dsw-alias-state-success-secondary: #4cc45a;
  --dsw-alias-state-success-tertiary: #e7f5e9;
  --dsw-alias-state-warn-primary: #fbb315;
  --dsw-alias-state-warn-secondary: #e2a113;
  --dsw-alias-state-warn-tertiary: #fdf1d6;
  --dsw-alias-state-warn-label: #895902;
  --dsw-alias-state-idle-primary: #d1cfc5;
  --dsw-alias-state-done-primary: #5e5d59;
  --dsw-alias-hovercard-state-done: #b0aea5;
  --dsw-alias-hovercard-state-error: #d4776f;
  --dsw-alias-chart-messages: #2c84db;
  --dsw-alias-chart-system: #b0aea5;
  --dsw-alias-chart-tools: #788c5d;
  --dsw-alias-trajectory-accent: #2c84db;
  --dsw-alias-code-diff-added: rgb(16 161 34 / 8%);
  --dsw-alias-code-diff-deleted: rgb(191 77 67 / 8%);
  --dsw-alias-file-diff-added-bg: #e9f5ea;
  --dsw-alias-file-diff-added-gutter: #f1f9f2;
  --dsw-alias-file-diff-added-marker: #10a122;
  --dsw-alias-file-diff-deleted-bg: #fbeae7;
  --dsw-alias-file-diff-deleted-gutter: #fdf2f0;
  --dsw-alias-file-diff-deleted-marker: #bf4d43;

  /* Floating material. */
  --dsw-alias-hovercard-bg: #141413;
  --dsw-alias-hovercard-label-primary: #faf9f5;
  --dsw-alias-hovercard-label-secondary: #c2c0b6;
  --dsw-alias-hovercard-label-tertiary: #9c9a92;
  --dsw-alias-tooltip-bg: #141413;
  --dsw-alias-tooltip-label: #faf9f5;
  --dsw-alias-tooltip-key-bg: rgb(250 249 245 / 14%);
  --dsw-alias-toast-bg: #141413;
  --dsw-alias-toast-label: #faf9f5;
  --dsw-alias-toast-action: #d97757;
  --dsw-menu-surface-fill: rgb(250 249 245 / 94%);
  --dsw-alias-menu-group-header-fill: rgb(250 249 245 / 96%);
  --dsw-specific-menu: var(--dsw-menu-surface-fill);

  /* Sidebar and its macOS vibrancy tint. */
  --dsw-specific-sidebar-fill: #f5f4ed;
  --dsw-specific-sidebar-nav-item-active: rgb(20 20 19 / 8%);
  --dsw-specific-sidebar-nav-item-active-accent: transparent;
  --dsw-specific-sidebar-tint: color-mix(in srgb, #f5f4ed 92%, transparent);
  --dsw-specific-sidebar-wash-top: transparent;
  --dsw-specific-sidebar-wash-top-clear: transparent;
  --dsw-specific-sidebar-wash-bottom: transparent;
  --dsw-specific-sidebar-wash-bottom-clear: transparent;
  --dsw-specific-sidebar-right-flash: #2c84db;
  --dsw-specific-selector: #f0eee6;
  --dsw-specific-tip: #f5f4ed;
  --dsw-specific-input-major: #ffffff;
  --dsw-specific-login-input: #faf9f5;
  --dsw-specific-guide-hero: #e8e6dc;
  --dsw-alias-scrollbar-bg-l1: #e1e0d9;
  --dsw-alias-scrollbar-bg-l2: #e1e0d9;
  --dsw-alias-scrollbar-hover-l1: #d1cfc5;
  --dsw-alias-scrollbar-hover-l2: #d1cfc5;
  --dsw-alias-switch-thumb: #ffffff;

}

html body[data-ds-dark-theme] {
  /* Dark paper: the brand register's dark page, one step above its ground. */
  --dsw-alias-bg-base: #262624;
  --dsw-alias-bg-document-preview: #1f1e1d;
  --dsw-alias-label-document-preview: #c2c0b6;
  --dsw-alias-bg-layer-1: #30302e;
  --dsw-alias-bg-layer-2: #30302e;
  --dsw-alias-bg-layer-3: #30302e;
  --dsw-alias-bg-module-platform: #30302e;
  --dsw-alias-bg-multi-select: #30302e;
  --dsw-alias-bg-overlay: #30302e;
  --dsw-alias-bg-skeleton: rgb(250 249 245 / 4%);

  --dsw-alias-label-primary: #faf9f5;
  --dsw-alias-label-secondary: #c2c0b6;
  --dsw-alias-label-tertiary: #9c9a92;
  --dsw-alias-label-caption: #9c9a92;
  --dsw-alias-label-dimmed: #73726c;
  --dsw-alias-label-primary-dimmed: #faf9f5;
  --dsw-alias-label-primary-inverted: #141413;
  --dsw-alias-label-primary-foreground: #141413;
  --dsw-alias-label-on-color: #ffffff;
  --dsw-alias-label-primary-bluish: #6aabf1;
  --dsw-alias-label-deep-diving: #d9a58f;
  --dsw-alias-label-deep-diving-shimmer: rgb(217 165 143 / 40%);
  --dsw-alias-label-shimmer: rgb(250 249 245 / 30%);
  --dsw-alias-menu-icon: #c2c0b6;
  --dsw-alias-link: #6aabf1;

  --dsw-alias-border-l1: rgb(250 249 245 / 6%);
  --dsw-alias-border-l2: rgb(250 249 245 / 10%);
  --dsw-alias-border-l2-darkmode-thin: rgb(250 249 245 / 4%);
  --dsw-alias-border-l3: rgb(250 249 245 / 10%);
  --dsw-alias-border-l4: rgb(250 249 245 / 20%);
  --dsw-alias-border-selected: #73726c;

  --dsw-alias-interactive-bg-hover: rgb(250 249 245 / 6%);
  --dsw-alias-interactive-bg-hover-solid: #30302e;
  --dsw-alias-interactive-bg-hover-accent: rgb(250 249 245 / 10%);
  --dsw-alias-interactive-bg-hover-danger: rgb(220 60 61 / 12%);
  --dsw-alias-interactive-bg-active: rgb(250 249 245 / 12%);

  --dsw-alias-brand-primary: #faf9f5;
  --dsw-alias-brand-text: #faf9f5;
  --dsw-alias-brand-primary-invert: #141413;
  --dsw-alias-brand-primary-new-colorprimary-new-color: #6aabf1;
  --dsw-alias-button-primary-fill: #faf9f5;
  --dsw-alias-button-primary-hover: #e8e6dc;
  --dsw-alias-button-primary-dimmed: #3d3d3a;
  --dsw-alias-button-contrast-fill: #e8e6dc;
  --dsw-alias-button-elevated-fill: #30302e;
  --dsw-alias-button-floating-fill: #30302e;
  --dsw-alias-button-floating-hover: #3d3d3a;
  --dsw-alias-button-ghost-active-fill: #3d3d3a;
  --dsw-alias-button-ghost-active-border: #5e5d59;
  --dsw-alias-button-ghost-active-hover: #454442;
  --dsw-alias-button-info-fill: #6aabf1;
  --dsw-alias-button-info-hover: #8abdf5;

  --dsw-alias-card-fill: #262624;
  --dsw-alias-card-fill-hover: #30302e;
  --dsw-alias-card-tile-fill: rgb(255 255 255 / 3%);
  --dsw-alias-markdown-inline-code: #30302e;
  --dsw-alias-markdown-code-block: #262624;
  --dsw-alias-markdown-code-block-banner: #2c2c2a;
  --dsw-alias-markdown-code-segment-selected: #30302e;
  --dsw-alias-markdown-code-segment-unselected: #262624;
  --dsw-alias-markdown-tag: #30302e;
  --dsw-alias-markdown-citation: #262624;
  --dsw-alias-markdown-placeholder: #3d3d3a;
  --dsw-alias-turn-trigger-bg: var(--dsw-alias-markdown-code-block);
  --dsw-alias-turn-trigger-bg-hover: var(--dsw-alias-interactive-bg-hover);
  --dsw-specific-bubble: rgb(250 249 245 / 6%);
  --dsw-specific-bubble-highlight: rgb(250 249 245 / 12%);
  --dsw-specific-file-upload-track: rgb(255 255 255 / 8%);

  --dsw-alias-state-business-primary: #6aabf1;
  --dsw-alias-state-business-tertiary: rgb(106 171 241 / 12%);
  --dsw-alias-state-error-primary: #dc3c3d;
  --dsw-alias-state-error-secondary: #f17778;
  --dsw-alias-state-success-primary: #53c556;
  --dsw-alias-state-success-secondary: #2f9e3d;
  --dsw-alias-state-success-tertiary: rgb(83 197 86 / 12%);
  --dsw-alias-state-warn-primary: #e49c06;
  --dsw-alias-state-warn-secondary: #f0b54a;
  --dsw-alias-state-warn-tertiary: rgb(228 156 6 / 12%);
  --dsw-alias-state-warn-label: #e49c06;
  --dsw-alias-state-idle-primary: #454442;
  --dsw-alias-state-done-primary: #b0aea5;
  --dsw-alias-hovercard-state-done: #b0aea5;
  --dsw-alias-hovercard-state-error: #e08a83;
  --dsw-alias-chart-messages: #6aabf1;
  --dsw-alias-chart-system: #73726c;
  --dsw-alias-chart-tools: #a3b083;
  --dsw-alias-trajectory-accent: #6aabf1;
  --dsw-alias-code-diff-added: rgb(83 197 86 / 10%);
  --dsw-alias-code-diff-deleted: rgb(220 60 61 / 10%);
  --dsw-alias-file-diff-added-bg: #17291a;
  --dsw-alias-file-diff-added-gutter: #1b2f1e;
  --dsw-alias-file-diff-added-marker: #53c556;
  --dsw-alias-file-diff-deleted-bg: #2e1a19;
  --dsw-alias-file-diff-deleted-gutter: #35201f;
  --dsw-alias-file-diff-deleted-marker: #dc3c3d;

  --dsw-alias-hovercard-bg: #30302e;
  --dsw-alias-hovercard-label-primary: #faf9f5;
  --dsw-alias-hovercard-label-secondary: #c2c0b6;
  --dsw-alias-hovercard-label-tertiary: #9c9a92;
  --dsw-alias-tooltip-bg: #30302e;
  --dsw-alias-tooltip-label: #faf9f5;
  --dsw-alias-tooltip-key-bg: rgb(250 249 245 / 8%);
  --dsw-alias-toast-bg: #30302e;
  --dsw-alias-toast-label: #faf9f5;
  --dsw-alias-toast-action: #d97757;
  --dsw-menu-surface-fill: rgb(48 48 46 / 94%);
  --dsw-alias-menu-group-header-fill: rgb(44 44 42 / 96%);
  --dsw-specific-menu: var(--dsw-menu-surface-fill);

  --dsw-specific-sidebar-fill: #1f1e1d;
  --dsw-specific-sidebar-nav-item-active: rgb(250 249 245 / 10%);
  --dsw-specific-sidebar-nav-item-active-accent: transparent;
  --dsw-specific-sidebar-tint: color-mix(in srgb, #1f1e1d 92%, transparent);
  --dsw-specific-sidebar-wash-top: transparent;
  --dsw-specific-sidebar-wash-top-clear: transparent;
  --dsw-specific-sidebar-wash-bottom: transparent;
  --dsw-specific-sidebar-wash-bottom-clear: transparent;
  --dsw-specific-sidebar-right-flash: #6aabf1;
  --dsw-specific-selector: #262624;
  --dsw-specific-tip: #262624;
  --dsw-specific-input-major: #30302e;
  --dsw-specific-login-input: #262624;
  --dsw-specific-guide-hero: #3d3d3a;
  --dsw-alias-scrollbar-bg-l1: #3d3d3a;
  --dsw-alias-scrollbar-bg-l2: #3d3d3a;
  --dsw-alias-scrollbar-hover-l1: #5e5d59;
  --dsw-alias-scrollbar-hover-l2: #5e5d59;
  --dsw-alias-switch-thumb: #faf9f5;

  --dsw-focus-ring-color: #6aabf1;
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
  --dsw-elevation-prominent: inset 0 0 0 1px rgb(250 249 245 / 4%), 0 2px 6px rgb(0 0 0 / 20%),
    0 8px 24px rgb(0 0 0 / 32%);
}

/* macOS vibrancy sidebar. The shell restates the sidebar tint and washes under
   \`html[data-platform='darwin'] body\`, which outranks the base token block and
   would leave the stock blue cast over the native material. Restate the warm
   sidebar at that scope: an opaque paper tint, no washes. The dark variant
   carries an extra :not() so it also outranks the shell's own dark rule. */
html[data-platform="darwin"] body:not([data-ds-dark-theme]) {
  --dsw-specific-sidebar-tint: #f5f4ed;
  --dsw-specific-sidebar-wash-top: transparent;
  --dsw-specific-sidebar-wash-top-clear: transparent;
  --dsw-specific-sidebar-wash-bottom: transparent;
  --dsw-specific-sidebar-wash-bottom-clear: transparent;
}

html[data-platform="darwin"] body[data-ds-dark-theme]:not([data-claude-theme-off]) {
  --dsw-specific-sidebar-tint: #1f1e1d;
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

/* Sidebar chrome: the global panel launchers are product navigation, not
   conversation work, and Claude's sidebar has no equivalent row. Hide the
   Plugins and More entries while keeping Automation tasks, the New Session row
   and the stock panel list behaviour for every other entry. */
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

/* Selection is an ink fill, not the platform blue. */
html body ::selection {
  background: rgb(20 20 19 / 16%);
}

html body[data-ds-dark-theme] ::selection {
  background: rgb(250 249 245 / 22%);
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-claude-theme",factory(){return{apply(s){s.effect(()=>{let a=document.createElement("style");return a.dataset.claudeTheme="",a.textContent=e,document.head.append(a),()=>a.remove()},"claude theme: stylesheet")}}}});})();
