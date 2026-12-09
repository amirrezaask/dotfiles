# Claude desktop theme — intent and plan

## Intent

AMIRREZA asked to restyle DeepSeek Harness as a clone of the Anthropic Claude
desktop app in design, tokens and colors, using the `anthropic-design` skill. He
chose:

1. **Scope** — tokens plus core chrome, not a rebuild of every surface.
2. **Palette** — the warm palette measured from the installed Claude desktop
   (`/Applications/Claude.app`, 6.28899.6), not the neutral gray in the skill's
   older measurement.
3. **Fonts** — Anthropic Sans/Serif used locally when installed; no font bytes in
   this public repository.
4. **Sidebar** — the stock DSH sidebar. A custom `amirreza-ui-sidebar-left` was
   built and then removed on 2026-12-09 in favour of the stock one; the theme
   recolors it, tightens its row radius, and makes the flat list read like
   Claude's chat list: titles start at the section label, and a thread's running
   or attention marker sits at the trailing edge in place of its update time.

## What shipped

- `plugins/amirreza-ui-claude-theme` — a client-only plugin that injects one
  stylesheet. It maps the Harness `--dsw-*` alias tokens onto Claude's warm
  palette, type stacks, radii, shadows and focus ring, then restyles the four
  surfaces tokens cannot reach: assistant prose (serif), the empty-state hero
  (serif line + clay mark), the user bubble (ink 5%, 12px radius, 8x12), the
  composer's plus/send controls, the stock sidebar's 6px row radius, and the
  flat session list's leading status cell (moved to the trailing edge so titles
  start under the **Sessions** label and an active thread's marker replaces the
  update time), and hides the sidebar's **Plugins** and **More** panel
  launchers.
- Dialogs and menus follow Claude's control scale: 15/20 weight-520 dialog
  titles, 28px fields with an 8px radius and the accent focus ring, 28px action
  buttons, a 6px menu gutter with 28px items at a 6px radius, and ink active tabs
  instead of the information blue.
- The right-sidebar Monaco editor now takes the same language. The theme defines
  `--claude-editor-*` surface, UI and syntax tokens (measured from the installed
  app's `claude-chat-light`/`claude-chat-dark` code themes) and restyles the
  plugin's file tree, header, status bar, problems panel and Monaco widgets.
  `plugins/amirreza-sidebar-editor` reads those tokens to build its Monaco theme;
  see `docs/sidebar-editor.md`.
- `profiles/web/profile.json` — loads the theme last, and drops the invalid
  `//` comment that made the saved profile unparseable for `preview`/`restore`.
- `README.md` — documents the theme, the local-font rule and removal.

## Design scan (2026-12-09)

A second pass covered the surfaces a token-only theme leaves stock-shaped.

### Fixed in this pass

| Surface                              | Before                                 | Now                                                    |
| ------------------------------------ | -------------------------------------- | ------------------------------------------------------ |
| Rename / archive / workspace dialogs | 44px field, 36px buttons, 10px radii   | 28px field, accent focus ring, 28px buttons, 8px radii |
| Dialog titles                        | 16/24 weight 500                       | 15/20 weight 520                                       |
| Menus                                | 4px gutter, 34–40px items, 10px radius | 6px gutter, 28px items, 6px radius                     |
| Dialog selects                       | 36px, 10px radius                      | 28px, 8px radius                                       |
| Tooltips                             | stock radius/type                      | 6px radius, 12/17                                      |
| Chat / Trajectory tabs               | blue label and underline               | ink label and underline                                |
| Flat Sessions thread rows            | 16px leading cell indents every title  | titles at the label; status at the trailing edge       |
| Right-sidebar Monaco editor          | stock `#171717` surface, stock syntax  | Claude code surface, measured syntax, 6px/26px chrome  |

### Remaining gaps

These keep the DSH layout and only take the palette:

- **Tool cards and the Trajectory view** — the tool rows, work-details tree, turn
  timeline and diff cards use their own shapes; they take the warm palette but not
  Claude's card anatomy.
- **Approval, user-question and plan-review panels** — full-width stock panels.
- **Attachment rail, file cards and drop overlay** — stock tile geometry.
- **Settings rows beyond controls** — section rows, switches and the appearance
  cards are stock-sized (controls inside dialogs now follow Claude).
- **Toasts, notifications, plugin market pages and the document preview**.
- **Right sidebar: terminal** — it keeps its own theme surface; only the
  surrounding chrome is warm. (The Monaco editor is covered; see
  `docs/sidebar-editor.md`.)
- **Wordmark, app icon and product glyphs** — DeepSeek branding, intentionally kept.
- **Pills in chrome** — several stock chips use `border-radius: 999px`
  (context meter, skill rows, question composer); Claude would use 6–8px chips.
- **Hardcoded stock colors** — a few component stylesheets carry literal blues
  (`#6991d6`, `#d1e1ff`) and black overlays that bypass `--dsw-*` tokens; they
  surface only in those components.

## Values

The palette follows the `anthropic-design` skill's **brand register** — warm paper — rather than
the neutral product ground: the conversation column is anthropic.com's ivory page, the sidebar
sits one step deeper like its nav, and cards are white. Ink is `#141413`. The type scale,
radii and message anatomy are Claude desktop's.

| Role                    | Light                             | Dark                              |
| ----------------------- | --------------------------------- | --------------------------------- |
| Page (chat column)      | `#faf9f5`                         | `#262624`                         |
| Ground / sidebar        | `#f5f4ed`                         | `#1f1e1d`                         |
| Raised / cards          | `#ffffff`                         | `#30302e`                         |
| Popover / composer      | `#ffffff`                         | `#30302e`                         |
| Ink / secondary / muted | `#141413` / `#3d3d3a` / `#73726c` | `#faf9f5` / `#c2c0b6` / `#9c9a92` |
| Hairline                | ink 8%/12%                        | ink 6%/10%                        |
| Clay                    | `#d97757`                         | `#d97757`                         |
| Composer radius         | 14px                              | 14px                              |
| Prose                   | Serif 16/22                       | Serif 16/22                       |

![Claude theme, light](claude-theme-preview-light.png)

![Claude theme, dark](claude-theme-preview-dark.png)

## Implementation notes

- The Harness shell repeats its token blocks on `body *` and its elevation
  formulas on every element, and `immediately` client plugins load before
  `ui-theme`'s sheets. The theme therefore writes its palette on `html body` and
  duplicates the elevation tokens on `html body *`; equal-specificity plugin CSS
  would lose to the later stock sheets.
- On macOS the shell puts the sidebar's tint and washes under
  `html[data-platform='darwin'] body`, which outranks a plain `body` token. The theme
  restates the paper tint (opaque `#f5f4ed` / `#1f1e1d`) and clears the washes at that
  scope, so the native vibrancy never shows the stock blue cast over the sidebar.
- Assistant prose is scoped by `[data-chat-flow-kind="assistant-step"]`; the
  markdown body size/leading is scoped by the `_body` class fragment, which CSS
  modules keep from the source class name across builds in both the app's
  `<hash>_body` and the bundled primitives' `_body_<hash>` conventions.
- The composer's send button becomes ink (the product's primary), and the plus
  becomes a ghost control, through the stable `aria-label` hooks inside
  `[data-composer-card]`.

## Verification

- `npm run preview -- web --no-open`, driven over Chrome CDP at 1440x913.
- Computed styles in both modes: `--dsw-alias-bg-base` `#faf9f5`/`#262624`,
  sidebar `#f5f4ed`/`#1f1e1d`, composer radius 14px, assistant probe
  `Anthropic Serif`, user bubble 12px/8x12, send button ink.
- Monaco in the same pass: `#f5f4ed`/`#1f1e1d` editor background, measured
  `claude-chat-light`/`claude-chat-dark` syntax tokens, definition navigation
  across files, and the problems panel.
- Screenshots reviewed in light and dark, with and without a synthetic message
  probe.
- `npx oxfmt --check` and `npx oxlint --deny-warnings tools/*.ts` pass.
- `npm test` still has the pre-existing failures from the profile rename
  (`tools/preview.test.ts`, `tools/restore.test.ts`) and the removed Codex prompt
  plugin (`tools/codex-system-prompt.test.ts`); this change does not touch them.

## Out of scope

- Stock sidebar structure beyond the palette, row radius and the two hidden
  launchers: its section header, search affordances and hover actions keep the
  DSH layout.
- Turn spacing, tool-card anatomy, and a full surface rebuild.
- The DSH wordmark; it stays DeepSeek branding.

## Local fonts

Anthropic Sans and Serif are proprietary and not committed. The stylesheet names
them first, so installing the families from `/Applications/Claude.app/Contents/Resources/fonts`
into the user font library gives exact type; otherwise the stacks fall back to
the system sans and Georgia. The four TTFs installed for this review live in
`~/Library/Fonts` and are not part of the repository.
