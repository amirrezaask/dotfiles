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
   The wordmark row and the full-width New Session bar are removed (the
   rail's whale mark with them), **Automation tasks** is dropped with the
   other global panel launchers, and New Session is a plain (+) button in
   the **Sessions**/**Workspaces** header beside search and view options.

## What shipped

- `plugins/amirreza-ui-claude-theme` — a client-only plugin that injects one
  stylesheet (and registers the Workspace labels below). It maps the Harness
  `--dsw-*` alias tokens onto Claude's warm
  palette, type stacks, radii, shadows and focus ring, then restyles the four
  surfaces tokens cannot reach: assistant prose (serif), the empty-state hero
  (serif line + clay mark), the user bubble (ink 5%, 12px radius, 8x12), the
  composer's plus/send controls, the stock sidebar's 6px row radius, and the
  flat session list's leading status cell (moved to the trailing edge so titles
  start under the **Sessions** label and an active thread's marker replaces the
  update time), removes the sidebar wordmark (and, in the rail, its whale
  mark) and the full-width New Session bar — the stock button stays mounted,
  hidden, and a (+) button in the **Sessions** header proxies it, beside
  search, view options and add-workspace — and hides the sidebar's
  **Automation tasks**, **Plugins** and **More** panel launchers.
- Dialogs and menus follow Claude's control scale: 15/20 weight-520 dialog
  titles, 28px fields with an 8px radius and the accent focus ring, 28px action
  buttons, a 6px menu gutter with 28px items at a 6px radius, and ink active tabs
  instead of the information blue.
- The component pass covers the rest of the chrome: tool-row and question
  chips, trajectory tabs and toolbar, approval/plan/attachment card radii,
  settings navigation, titles, selects and appearance cubes, notification cards,
  plugin-market chips, and a serif document preview. Details and the remaining
  stock-shaped surfaces are in [Design scan](#design-scan-2026-12-09).
- The current Workspace's name (the project title from the Workspace registry,
  falling back to the thread's working-directory segment) is registered into the
  Session header's title-adjacent actions and the composer's left tool row. The
  label is company for the title, not a control: 12/16 tertiary ink, a 12px folder
  mark, and an ellipsis before the title or model control loses room. A blank New
  Session keeps the stock Hero Workspace picker above the input instead, so the
  name is never repeated.
- The flat **Sessions** list carries each thread's Workspace as a second line
  under the title: a 16px tag with a 10px folder mark and 10/16 tertiary text,
  left-aligned with the title, while the update time keeps the top-right. The
  row grows to 44px only when it has a chip; grouped rows keep the Workspace
  header and the stock 32px row, and a blank row keeps the stock height. The
  stock trailing seat hides its occupants with the resting meta on hover and
  focus; the theme keeps it mounted for the chip, drops the time and pin, and
  lets the action strip take the top-right.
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

### Fixed in the component pass

| Surface                                             | Before                             | Now                                           |
| --------------------------------------------------- | ---------------------------------- | --------------------------------------------- |
| Tool rows                                           | 999px inspect pill                 | 18px chip at a 6px radius                     |
| Question tool row                                   | 999px action pill                  | 20px chip at a 6px radius                     |
| Trajectory detail tabs                              | blue underline                     | ink label and underline                       |
| Trajectory toolbar track                            | 5px track                          | 6px track                                     |
| Approval, plan-review, discussion, attachment cards | 16px                               | 12px (the `xl` token)                         |
| Settings navigation                                 | 40px rows, 10px radius             | 32px rows, 6px radius                         |
| Settings titles / selects / appearance cubes        | 24px line, 36px select, 16px cubes | 15/20 weight 520, 28px select, 12px cubes     |
| Notifications and account cards                     | 16px                               | 12px                                          |
| Plugin market metadata chips                        | 999px pill                         | 6px chip                                      |
| Document preview                                    | sans 14/22 body                    | serif 16/26, code 13/19, Claude heading scale |
| Toasts                                              | —                                  | already 12px through `--dsw-radius-lg`        |

### Remaining gaps

These still keep the DSH layout; only their palette, cards, chips and type are
Claude's:

- **Tool cards, work-details tree and the Trajectory timeline** — internal rows,
  tree indentation and timeline spans keep their DSH geometry.
- **Approval, user-question and plan-review panels** — card material is Claude's;
  the internal layout (strips, action rows, discussion boxes) is stock.
- **Attachment rail arrows and remove button** — circular 24px icon buttons; there
  is no stable hook to square them without a structural selector.
- **Question composer icon button** — same limitation.
- **Right sidebar terminal** — xterm reads its background, foreground and cursor
  from the theme's tokens, so the paper palette applies; its ANSI colour defaults
  stay xterm's (wide-gamut terminal colours are deliberate).
- **App icon and product glyphs** — DeepSeek branding kept outside the
  sidebar; the sidebar wordmark itself is removed (above).
- **Literal blues** — after searching the whole bundle, `#6991d6` and `#d1e1ff` occur
  only in the experimental inspector's developer-tools stylesheet, not in product
  chrome; no override is needed.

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
- The Workspace label is the theme plugin's one non-stylesheet contribution
  family. It registers into `conversation.session.header.actions`,
  `conversation.input.left` and, for the flat Sessions row,
  `sidebar.session.row.trailing`. All three read the renderer's standard
  `useWorkspaces` and `useSessions` hooks; the row seat is root-scoped, so it
  has no `useSession` and never binds the thread. The header/composer label
  hides while the Session is blank. Markup carries `data-claude-workspace` and
  `data-claude-workspace="row"`, so the selectors are stable if the component
  moves.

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
- The flat Sessions rows were reviewed at 1440x913 in both modes: 44px with the
  Workspace chip under the title and the update time at the top-right; hover
  keeps the chip and swaps the time for the action strip; grouped rows hide the
  chip and stay 32px.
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
