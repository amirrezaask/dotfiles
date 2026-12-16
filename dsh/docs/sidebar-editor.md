# Sidebar editor — intent and plan

## Intent

AMIRREZA asked (2026-12-09) for the right-sidebar Monaco editor to follow the
same Anthropic/Claude design as the rest of the app, and for LSP and the related
Monaco features to be real rather than a TypeScript-only badge.

The design values live in `amirreza-ui-claude-theme`; the editor plugin reads
them as `--claude-editor-*` tokens and owns only the Monaco theme plumbing. Keep
it that way: removing the theme plugin leaves the editor on a neutral DSH
palette, and changing the editor's look means changing the theme plugin.

## Design

- Surface: light `#f5f4ed` (Claude's code-block paper) and dark `#1f1e1d`
  (Claude's sidebar ground). Monaco's background, gutter, line highlight,
  selection, widgets, find matches and scrollbars all use these tokens.
- The code surface is a 12px rounded card inset 10px from the editor chrome,
  with a hairline ring; the page ground (`#faf9f5`/`#262624`) shows around it,
  the way Claude's code blocks sit on their page. The header and status bar keep
  no extra rule, so the card is the only edge.
- Syntax: measured from the installed Claude app's `claude-chat-light` and
  `claude-chat-dark` themes — purple keywords, green strings, teal numbers,
  red properties and tags, blue functions, orange variables and parameters.
  The exact hex values and their fallbacks are in `monaco.ts`.
- Chrome: 26px rows, 6px radii, hairline separators, 24px icon buttons,
  a 28px filter with an 8px radius and the accent focus ring. Chrome has no
  hue: folder glyphs are ink, not blue; the dirty dot is ink.
- Floating surfaces: 10px radius, hairline ring, Claude's soft shadow. The
  problems panel is anchored to the status bar. LSP state is a 6px dot:
  green ready, amber starting, red error.
- Status bar: `line:column`, language/server, problem count, save state and
  the worktree name.
- Monaco's own floating widgets (suggest, hover, peek, find, context menu) are
  restyled through the same theme tokens; `fixedOverflowWidgets` keeps them
  inside the right sidebar.

## Language servers

`src/host/lsp.ts` owns one stdio server per language family and multiplexes it
to the browser with a queued long-poll on the authenticated plugin route.

| Family     | Bundle                         | Monaco languages       |
| ---------- | ------------------------------ | ---------------------- |
| TypeScript | `typescript-language-server`   | typescript, javascript |
| CSS        | `vscode-langservers-extracted` | css, scss, less        |
| JSON       | `vscode-langservers-extracted` | json                   |
| HTML       | `vscode-langservers-extracted` | html                   |

Monaco's LSP bridge syncs **every** model to **every** client, so the host's
language filter is the real document selector: a server never opens a document
whose language it does not own. Requests for other documents are answered
locally (`null`, or an empty pull-diagnostics report).

`src/client/lsp.ts` wires Monaco's `MonacoLspClient` to that transport. Two
bridge limitations are handled there:

1. **Locations need open models.** Definition and reference results are
   translated through Monaco's model registry. Before forwarding such a
   response, the transport pre-opens the target files as hidden Monaco models
   (capped at 16 per response). Those models are claimed by a tab when it opens
   and disposed otherwise. The same pre-open is done for `workspace/applyEdit`.
2. **Diagnostics for unopened files throw.** A `publishDiagnostics` for a file
   with no managed model is dropped instead of letting the exception poison the
   poll cursor. A bad message is logged and skipped, and the cursor still
   advances.

Status is inferred from the initialize response, server messages and transport
failures; it is tracked per family in `lsp-status.ts`.

## Navigation and problems

- Cross-file navigation uses `monaco.editor.registerEditorOpener` and
  `src/client/navigation.ts`. Editors are keyed by session + path, not by the
  tab address, because the sidebar can re-encode the same file. The target tab
  is opened through the sidebar's `openResource`; the position is revealed
  immediately when the tab is already live, or when a new tab mounts.
- The problems view reads `monaco.editor.getModelMarkers` for the current
  model, refreshes on `onDidChangeMarkers`, and jumps to a marker on click.
  Escape closes it.

## Shortcuts

| Action           | macOS |
| ---------------- | ----- |
| Save             | ⌘S    |
| Format document  | ⇧⌥F   |
| Go to definition | F12   |
| Find references  | ⇧F12  |
| Rename symbol    | F2    |
| Find / replace   | ⌘F    |
| Go to line       | ⌘G    |

Monaco supplies the Windows/Linux equivalents.

## Rebuilding

```sh
npm ci --prefix plugins/amirreza-sidebar-editor
npm run build --prefix plugins/amirreza-sidebar-editor
npm run build --prefix plugins/amirreza-ui-claude-theme
```

The theme plugin needs only a rebuild; the editor plugin owns Monaco, its
workers and the language-server clients, so a **full reload** is required after
rebuilding it. A palette-only theme change can hot-reload.

## Verification

`npm test --prefix plugins/amirreza-sidebar-editor` starts the real TypeScript
and CSS servers in temporary directories. The preview was exercised at 756×469
in light and dark: Monaco background `#f5f4ed`/`#1f1e1d`, measured syntax
tokens, definition navigation from `index.ts` to `math.ts` at line 6 column 17,
references peek, one TypeScript diagnostic in the problems panel, CSS hover
from the CSS server, and JSON server status. No browser exceptions.
