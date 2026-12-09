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
   built and then removed on 2026-12-09 in favour of the stock one; the theme only
   recolors it and tightens its row radius.

## What shipped

- `plugins/amirreza-ui-claude-theme` — a client-only plugin that injects one
  stylesheet. It maps the Harness `--dsw-*` alias tokens onto Claude's warm
  palette, type stacks, radii, shadows and focus ring, then restyles the four
  surfaces tokens cannot reach: assistant prose (serif), the empty-state hero
  (serif line + clay mark), the user bubble (ink 5%, 12px radius, 8x12), the
  composer's plus/send controls, the stock sidebar's 6px row radius, and hides
  the sidebar's **Plugins** and **More** panel launchers.
- `profiles/web/profile.json` — loads the theme last, and drops the invalid
  `//` comment that made the saved profile unparseable for `preview`/`restore`.
- `README.md` — documents the theme, the local-font rule and removal.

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
