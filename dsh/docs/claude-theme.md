# Claude desktop theme — intent and plan

## Intent

AMIRREZA asked to restyle DeepSeek Harness as a clone of the Anthropic Claude
desktop app in design, tokens and colors, using the `design` (Anthropic) skill. He
chose:

1. **Scope** — tokens plus core chrome, not a rebuild of every surface.
   AMIRREZA later asked for the full exact pass over every remaining surface
   (2026-12-09); the design scan below records what that took.
2. **Palette** — re-measured 2026-12-10 from the installed Claude desktop
   (`/Applications/Claude.app`, 6.28899.6, shipped `fizzy-lake` stylesheet
   resolved in Chrome): the exact neutral product palette. This supersedes
   the 2026-12-09 warm brand-register palette, which matched anthropic.com
   rather than the current desktop app; AMIRREZA chose exact desktop over
   warm on 2026-12-10.
3. **Fonts** — Anthropic Sans/Serif used locally when installed; no font bytes in
   this public repository.
4. **Sidebar** — the stock DSH sidebar. A custom `amirreza-ui-sidebar-left` was
   built and then removed on 2026-12-09 in favour of the stock one; the theme
   recolors it, tightens its row radius, and makes the flat list read like
   Claude's chat list: titles start at the section label, and a thread's running
   or attention marker sits at the trailing edge in place of its update time.
   The wordmark row and the full-width New Session bar are removed (the
   rail's whale mark with them), **Automation tasks** is dropped with the
   other global panel launchers, and the **Sessions**/**Workspaces** header
   options — search, New Session (+), view options and add workspace — sit in
   the sidebar's top row beside the sidebar toggle. The section label row is
   gone and the session container starts directly under the top row.

## What shipped

- `plugins/amirreza-ui-claude-theme` — a client-only plugin that injects one
  stylesheet (and registers the Workspace labels below). It maps the Harness
  `--dsw-*` alias tokens onto Claude's exact desktop
  palette, type stacks, radii, shadows and focus ring, then restyles the four
  surfaces tokens cannot reach: assistant prose (serif), the empty-state hero
  (serif line + clay mark), the user bubble (ink 5%, 12px radius, 8x12), the
  composer's plus/send controls, the stock sidebar's 6px row radius, and the
  flat session list's leading status cell (moved to the trailing edge so titles
  start under the **Sessions** label and an active thread's marker replaces the
  update time), removes the sidebar wordmark (and, in the rail, its whale
  mark), the full-width New Session bar and the section-label row — the stock
  New Session button stays mounted and hidden, proxied by the (+) button in
  the top-row header cluster with search, view options and add-workspace,
  beside the sidebar toggle — and hides the sidebar's **Automation tasks**,
  **Plugins** and **More** panel launchers. The session container is pulled
  up under that row, so the top of the list loses the old header and grid
  spacing.
- Dialogs and menus follow Claude's control scale: 15/20 weight-520 dialog
  titles, 28px fields with an 8px radius and the accent focus ring, 28px action
  buttons, a 6px menu gutter with 28px items at a 6px radius, and ink active tabs
  instead of the information blue.
- The component pass covers the rest of the chrome: tool-row and question
  chips, trajectory tabs and toolbar, approval/plan/attachment card radii,
  settings navigation, titles, selects and appearance cubes, notification cards,
  plugin-market chips, and a serif document preview. Details and the remaining
  stock-shaped surfaces are in [Design scan](#design-scan-2026-12-09).
- The full pass (2026-12-09) takes the remaining stock-shaped surfaces onto
  the same specs: markdown elements and the code-block banner, turn
  timestamps and hover actions, tool and trajectory internals, approval,
  question and plan panel actions, composer listboxes and selects, the hero
  display step, the sidebar head and account footer row,
  right-sidebar pane titles, diff hunk headers, ink switches, plugin-market
  buttons, attachment rail arrows, thin ink scrollbars, the accent focus
  ring (never on the composer field), opacity-only entrance motion, 1.5px
  icon strokes in dense chrome, and narrow-width steps.
- Terminal font: `profiles/web/cordis.patch.yml` sets ui-theme
  `terminalFontFamily: "SF Mono"` at the stock default `terminalFontSize: 13`
  (18 read large in the sidebar terminal; the family is unchanged), which is
  the list xterm measures its
  cells from; the CSS code stack also puts SF Mono first and `.xterm`
  carries the same stack for DOM surfaces. Verified in Settings → General →
  More font settings, where Terminal font reads `"SF Mono"` while Text and
  Code font stay on their built-in stacks.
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

### Fixed in the full pass

| Surface                            | Before                                     | Now                                                                                                                                                                                                                                                 |
| ---------------------------------- | ------------------------------------------ | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Assistant markdown                 | stock headings, lists, tables, inline code | 28/22/18/16 heading scale at 520, hairline tables at 13/19 Sans, ringed inline-code chip, blockquote rule, muted markers                                                                                                                            |
| Code blocks                        | stock banner and block                     | 36px banner strip at 12px muted with ghost copy, 12px card at 12x16, banner corners joined                                                                                                                                                          |
| Turn timestamps and actions        | 13px times, stock action boxes             | 12/17 tertiary captions, 28px ghost actions at 8px                                                                                                                                                                                                  |
| Tool cards and work-details tree   | 10px radii, 22px tree indent               | 12px io/inspect cards at 12x16 padding, call rows 6px, subcall indent 16px                                                                                                                                                                          |
| Trajectory spans and selection     | information-blue user span and edges       | ink user span, ink selection edges and hover line, 3px span radius                                                                                                                                                                                  |
| Approval, question and plan panels | 36px buttons, pill icon button, blue badge | 28px actions at 8px/435, 14px warning popover, 20px neutral tags and badges, 8px icon buttons                                                                                                                                                       |
| Composer popups                    | stock listbox and select                   | popover listbox material, 28px items at 6px, model select 28px/8px/435, 6px chips, ink attach progress                                                                                                                                              |
| Hero                               | 30px headline, blue preview pill           | 38/44 weight-300 display, neutral 6px preview chip, 28px workspace and creation controls                                                                                                                                                            |
| Sidebar chrome                     | bar and wordmark removed, stock filter     | bar, wordmark and section-label row removed; search, New Session (+), view options and add workspace in the top row beside the toggle at 28px ghost; list directly below; quiet 28px filter field, 12px muted group labels, 32px account footer row |
| Right sidebar and terminal         | stock pane titles, ui-monospace first      | pane titles 12px tertiary; terminal face SF Mono through the ui-theme profile list                                                                                                                                                                  |
| Diffs                              | solid tint blocks                          | 8–12% status tints by token, 12px hunk headers, 13/20 code lines                                                                                                                                                                                    |
| Switches and native controls       | blue/green state colour                    | ink track (20%, 10% on dark), primary fill when on; checkbox/radio/range accent is ink                                                                                                                                                              |
| Plugin market                      | stock buttons                              | 28px market actions at 8px/435                                                                                                                                                                                                                      |
| Attachment rail                    | circular arrows                            | 8px arrows on the soft elevation (the remove badge was already squared)                                                                                                                                                                             |
| Scrollbars, focus, motion, icons   | stock scrollbars, uneven rings             | 8px ink-opacity scrollbars, accent glow ring (composer field exempt), opacity entrances at 120/200ms with reduced-motion stop, 1.5px strokes in sidebar/composer                                                                                    |
| Narrow widths                      | stock breakpoints only                     | headline steps to 32px then 26px, user bubble takes the full measure; stock layout breakpoints kept                                                                                                                                                 |

### Remaining gaps

The full pass took every surface the theme stylesheet can reach. What still
keeps the DSH layout or stock behaviour, and why:

- **Tool-row and trajectory-table text layout** — summary/diffstat alignment,
  table column widths and row text keep their DSH geometry; cards, chips,
  radii and spans now follow Claude.
- **Approval, question and plan discussion interiors** — action rows, tags,
  badges and popovers are Claude's; discussion text areas and option copy
  layout are stock.
- **Sidebar search and view controls** — the filter field, group labels
  and account footer are Claude's, and the header controls (search, New
  Session (+), view options, add workspace) live in the top row beside the
  sidebar toggle (above); search opens its stock palette in that row (its
  listbox material is themed) and hover actions keep stock positions.
- **Hero suggestion chips** — there is no suggestion-chip surface in DSH to
  restyle; the creation-recommendations card controls took the 28px shape.
- **Terminal ANSI palette** — xterm's colours come from foreground/background/
  cursor computed styles plus application OSC overrides (the stock
  TerminalTheme), so there is no CSS hook for the 16 ANSI colours; they stay
  xterm's wide-gamut defaults by design. The face is SF Mono (above).
- **Inspector literal blues** — `#6991d6` and `#d1e1ff` occur only in the
  vendored developer-tools stylesheet inside the bundle, not in product
  chrome sources; no override is needed.
- **App icon and product glyphs** — DeepSeek branding kept outside the
  sidebar; the sidebar wordmark itself is removed (above).

## Values

The palette follows the `design` (Anthropic) skill's **product register** as shipped in Claude
desktop 6.28899.6 (`fizzy-lake`): the conversation column is Surface 1, the window ground
shows behind panels, the sidebar sits on its own step, and cards/composer are Surface 2.
Text is one ink at 90/60/47 percent on light and 93/57/40 on dark. The type scale, radii
and message anatomy are Claude desktop's.

| Role                    | Light                 | Dark                  |
| ----------------------- | --------------------- | --------------------- |
| Page (chat column)      | `#ffffff`             | `#191919`             |
| Ground                  | `#f9f9f9`             | `#0b0b0b`             |
| Sidebar                 | `#fafafa`             | `#1f1f1f`             |
| Raised / cards          | `#ffffff`             | `#1f1f1f`             |
| Popover / composer      | `#ffffff`             | `#303030`             |
| Ink / secondary / muted | ink 90% / 60% / 47%   | ink 93% / 57% / 40%   |
| Hairline                | ink 8%/12%            | ink 4%/12%            |
| Clay mark / brand fill  | `#d97757` / `#ba5b3c` | `#d97757` / `#ba5b3c` |
| Accent fill / text      | `#257de0` / `#1757ac` | `#257de0` / `#6aabf1` |
| Composer radius         | 14px                  | 14px                  |
| Prose                   | Serif 16/22           | Serif 16/22           |

![Claude theme, light](claude-theme-preview-light.png)

![Claude theme, dark](claude-theme-preview-dark.png)

![Claude theme, narrow](claude-theme-preview-narrow.png)

## Implementation notes

- The Harness shell repeats its token blocks on `body *` and its elevation
  formulas on every element, and `immediately` client plugins load before
  `ui-theme`'s sheets. The theme therefore writes its palette on `html body` and
  duplicates the elevation tokens on `html body *`; equal-specificity plugin CSS
  would lose to the later stock sheets.
- On macOS the shell puts the sidebar's tint and washes under
  `html[data-platform='darwin'] body`, which outranks a plain `body` token. The theme
  restates the sidebar tint (opaque `#fafafa` / `#1f1f1f`) and clears the washes at that
  scope, so the native vibrancy never shows the stock blue cast over the sidebar.
- Assistant prose is scoped by `[data-chat-flow-kind="assistant-step"]`; the
  markdown body size/leading is scoped by the `_body` class fragment, which CSS
  modules keep from the source class name across builds in both the app's
  `<hash>_body` and the bundled primitives' `_body_<hash>` conventions.
- The composer's send button becomes ink (the product's primary), and the plus
  becomes a ghost control, through the stable `aria-label` hooks inside
  `[data-composer-card]`.
- The terminal face is not a CSS choice: xterm measures cells from ui-theme's
  `terminalFontFamily` list (the stock terminal client prepends it to its
  built-in stack), so the profile sets `"SF Mono"` there; the CSS variables
  and the `.xterm` rule only cover DOM surfaces. The stock `TerminalTheme`
  likewise takes only foreground, background and cursor from computed styles,
  leaving ANSI colours to xterm and application OSC overrides.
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

- `npm run preview -- web --no-open`, driven over Chrome CDP at 1440x913 and
  390x844.
- Computed styles in both modes: `--dsw-alias-bg-base` `#ffffff`/`#191919`,
  sidebar `#fafafa`/`#1f1f1f`, composer radius 14px, assistant probe
  `Anthropic Serif`, user bubble 12px/8x12, send button ink.
- Monaco in the same pass: `#f9f9f9`/`#0b0b0b` editor background, measured
  `claude-chat-light`/`claude-chat-dark` syntax tokens, definition navigation
  across files, and the problems panel.
- Full-pass probes (light): hero headline 38px/44px at weight 300 (26px at
  390px wide), account trigger 32px/6px/14px, assistant block gap 16px,
  sidebar scrollbar 8px, slash menu
  one listbox with 22 options, checked switch background `rgb(25, 25, 25)`,
  the panel More launcher and the wordmark/New Session bar at
  `display: none` with the header (+) present, while the account trigger
  remains.
- Terminal: Settings → General → More font settings shows Terminal font as
  `"SF Mono"` (Text and Code font empty, i.e. built-in), and the opened
  terminal's `.xterm` computed font-family starts with `"SF Mono"`.
- Screenshots reviewed in light, dark and narrow, plus the slash menu, the
  account menu, Settings and the terminal panel; the light, dark and narrow
  previews above were refreshed in this pass.
- The flat Sessions rows were reviewed at 1440x913 in both modes: 44px with the
  Workspace chip under the title and the update time at the top-right; hover
  keeps the chip and swaps the time for the action strip; grouped rows hide the
  chip and stay 32px.
- `oxfmt --check` and `oxlint --deny-warnings tools/*.ts` pass.
- `npm test` is 8/9: only the pre-existing removed Codex prompt plugin
  failure (`tools/codex-system-prompt.test.ts`) remains; this change does not
  touch it.

## Out of scope

- Stock sidebar structure beyond the themed rows: the search palette, view
  options and hover action positions keep the DSH layout.
- A full surface rebuild: tool-row text layout, trajectory table geometry,
  discussion interiors and the terminal ANSI palette keep stock structure
  (see Remaining gaps).
- The DSH wordmark; it stays DeepSeek branding.

## Local fonts

Anthropic Sans and Serif are proprietary and not committed. The stylesheet names
them first, so installing the families from `/Applications/Claude.app/Contents/Resources/fonts`
into the user font library gives exact type; otherwise the stacks fall back to
the deliberate substitutes (system sans; Source Serif 4, Newsreader, then
Georgia), and the code and terminal stacks lead with SF Mono. The four TTFs installed for this review live in
`~/Library/Fonts` and are not part of the repository.
