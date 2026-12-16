# Amirreza’s DeepSeek Harness setup

This repo is a collection of DeepSeek Harness profiles and reusable plugins. The `agent-board` profile replaces the entire DSH window with a full-window Kanban board for agents. The `web` profile keeps the normal conversation UI with Core UI, Core Animations, Codex Usage, Session Spotlight, the Claude desktop theme, a Monaco sidebar editor with TypeScript, CSS, JSON and HTML language servers, and whole-interface desktop zoom. Both use the Web template, which shares its UI bundle with Desktop. The repo does not sync changes made in the running app back to Git.

## Install into Desktop (optional)

Requires Node.js 24+, npm, and DeepSeek Harness. Tested with DSH Desktop `0.2.2-rc.5` on macOS. The installer uses the CLI bundled in the standard macOS install (`/Applications`), or `dsh` on `PATH` if it is not there.

```sh
npm ci
npm run restore:desktop
```

The shortcut restores the saved `web` profile to the built-in `desktop` target; it is equivalent to `npm run restore -- web --target desktop --override`. `npm run restore:web` restores the same profile to the built-in `web` target. To install the full-window agent board instead, quit DeepSeek Harness and run `npm run restore:agent-board` (or `npm run restore -- agent-board --target desktop --override`).

Fully quit DeepSeek Harness Desktop before restoring `desktop`, and run the command in an external terminal. No Plugins UI or first launch is needed. Start Desktop again after the command succeeds. The plugin bundles are linked to this checkout; keep it in place, or rerun the restore from its new location.

The restore replaces the selected profile under `${DSH_HOME:-$HOME/.dsh}/profiles`. It does not touch other profiles or home-level data. `--override` is required for any built-in target (`desktop`, `web`, `headless`, `acp`, `sdk`, `sdk-minimal`) or existing custom target. Stop the target runtime first. The old profile is saved as `previous` in the printed `.restore-<target>-*` directory. If a restore step fails, the installer attempts to put it back. To roll back a successful restore, stop the runtime, move the restored profile aside, and move `previous` back to its original path. When the target profile already declares `llm-pi-ai` providers the saved profile does not, the restore keeps them, and models added in the running app under declared providers are appended, so routes added in the running app — such as `openrouter` and `openrouter-muse` — survive a restore. A differing live default model is reported but the saved route wins.

The personal profile intentionally preserves the current **full-access, no-approval** default. Sign into DSH and the Codex CLI separately on a new machine; supply `HORMOZ_API_KEY` and `OPENROUTER_API_KEY` outside Git if using those providers. Tokens, `.env` files, logs, and session data do not belong in this repo. Home-level DSH overrides, if present, still take precedence.

## Preview without touching Desktop

```sh
npm run preview -- web
npm run preview -- agent-board
```

This restores a Web-based profile in a fresh temporary DSH home, starts it on a free local port, and opens the default browser. Press Ctrl+C in the terminal to stop DSH and remove its temporary profile, sessions, and settings. Closing the browser tab alone does not stop the server. Add `--no-open` to skip opening the browser and use the URL printed by DSH instead.

The preview doesn’t read the live profile or copy its credentials. It is not a filesystem sandbox: plugins still run as your user and can access files outside the temporary home.

## Keep a separate profile

```sh
npm run restore -- web --target try-ui
dsh --profile try-ui
```

Omit `--target` to install using the saved name (`web`). A custom target uses the Web template as its base and does not replace the macOS app’s profile.

To save a new profile in Git, copy `profiles/web` to a new lowercase name under `profiles/`. Its `profile.json` specifies a DSH template and the plugin directory names from `plugins/` in load order. Keep only that profile’s settings in `cordis.patch.yml` (use `[]` for no overrides). A built-in target must match the saved template; `desktop` accepts Web-based setups.

The Session Spotlight snapshot is based on commit `75eb9d0bafd61808667d7cd017860990c6b27c41` and uses Core UI locally. Restoring links the ready-to-use bundles; it does not build them or run their tests.

## Terminal UI

`profiles/tui` is a native terminal client: no browser, no server, one `dsh-base` Agent process. It uses Ink, renders finished messages through `<Static>` so they are written once, and coalesces streaming deltas to keep typing snappy.

```sh
npm run restore:tui
dsh --profile tui
```

`restore:tui` installs the `tui` profile with the `amirreza-dsh-tui` plugin linked from this checkout. Keep the checkout in place, as with the other local plugins. Run the real Ink tree with synthetic history and no model calls:

```sh
npm run demo:setup        # once
npm run demo -- history   # or stream, tools, input
```

The TUI supports prompt history, tool cards, permission prompts, user questions, a searchable `/model` picker with reasoning effort, `/new` and `/clear`, `/resume`, `/permissions`, `/compact`, `/export`, `/status`, `/cost`, `/context`, and `--model` / `--permission-mode`. `profiles/tui` carries the same provider table as the personal web profile and defaults to Hormoz/DeepSeek Flash, so it works from the shared credential store without extra setup.

## Core UI and animations

Session Spotlight and Codex Usage require `amirreza-ui-core` in their profiles. Core UI adapts [shadcn/ui Button and Input](https://ui.shadcn.com/docs/components) to DSH theme tokens with scoped CSS. Its Dialog and Popover wrap native elements to keep keyboard handling, focus, dismissal, and top-layer positioning native.

Core UI's overlays opt into [Motion](https://motion.dev/) automatically: Session Spotlight fades and scales in and the Codex Usage reset popover slides and fades in. Remove `amirreza-ui-animations` from the profile to turn off those effects without removing Core UI. Motion also honors the system's Reduce Motion setting.

To use Core UI in another plugin, add `@local/amirreza-ui-core` to the client manifest’s `inject` list and add `coreUi` to the client factory’s `inject` list. The components are available at `ctx.coreUi`. Plugins with their own native dialogs or popovers can still use `data-dsh-animate-in="dialog"`, `data-dsh-animate-in="drawer"` or `data-dsh-animate-in="popover"` directly; other surfaces call the optional `ctx.uiAnimations.play(preset, element)` service with `ctx.inject(['uiAnimations'], …)`.

Both clients are bundled for offline use. After editing one, run `npm ci --prefix plugins/<plugin>` and `npm run build --prefix plugins/<plugin>`, then commit the rebuilt bundle. The agent board’s client is bundled the same way.

## Claude desktop theme

`amirreza-ui-claude-theme` maps the Harness `--dsw-*` tokens onto the Anthropic design language: a warm paper conversation column (`#faf9f5` page, `#f5f4ed` sidebar), white cards and composer, `#141413` ink, clay marks, 16/22 serif assistant prose, and the 14px composer. It is one browser stylesheet plus a few small registered labels; no stock component is forked, and removing `amirreza-ui-claude-theme` from the saved profile restores the stock look. The plugin also restyles the assistant prose, the empty-state hero, the user bubble, dialogs and menus (28px fields and actions, 15/20 titles, 6px menu items), tooltips and the active tab, and the stock sidebar's row radius; it removes the sidebar wordmark, the full-width **New Session** bar and the separate Sessions header row — the header's options (search, New Session (+), view options and add workspace) move into the sidebar's top row beside the sidebar toggle and the session list starts directly below them — and hides the sidebar's **Automation tasks**, **Plugins** and **More** launchers. It also owns the right-sidebar editor's design: Monaco's code surface, measured Claude syntax palette, file tree, status bar and problems panel. The current Workspace's name sits beside the thread title and in the composer tool row, read from the Workspace registry (falling back to the thread's working-directory name); a blank New Session keeps the stock Hero Workspace picker instead. Each flat **Sessions** row also carries its thread's Workspace as a small second-line chip, so a mixed list names its projects without stealing the title's width; grouped rows keep the Workspace header and the stock 32px row. `docs/claude-theme.md` lists what the theme covers and which stock surfaces still keep their DSH shape.

Anthropic Sans and Anthropic Serif are proprietary and no font bytes live in this repository. The stylesheet names them first, so they render when the families are installed locally; otherwise it falls back to the system sans and Georgia. To preview the theme without touching Desktop:

```sh
npm run preview -- web
```

After editing the stylesheet, rebuild the bundle before previewing or restoring: `npm run build --prefix plugins/amirreza-ui-claude-theme`.

## Desktop zoom

`amirreza-ui-zoom` makes ⌘/Ctrl + `+` and `−` zoom the whole interface — layout, text and controls — instead of only the font. ⌘/Ctrl + `0` returns to 100%. The plugin scales the document root, which Chromium treats like page zoom: viewport units, fixed overlays and hit targets scale with the layout, and the page keeps fitting the window (50% to 300% in browser-style steps).

It replaces Desktop's built-in shortcut behavior, where those keys only stepped the text, code and terminal font sizes by 1 px; the Electron shell itself has no page-zoom support. Those steps remain available as the font-size steppers in Settings. DSH's shortcut reference still lists the bundled font-size actions, so those two rows keep their old labels even though the keys now zoom. Web profiles keep the browser's own zoom.

The level persists through the profile's settings document (`amirreza-ui-zoom.zoom` in the installed profile's `cordis.patch.yml`), so it survives restarts until the next restore replaces that file.

## Sidebar editor

`amirreza-sidebar-editor` replaces the right sidebar's **Files** page with a workspace tree and a Monaco editor. It registers an `extension` tab type for the builtin `files` kind, so the stock files plugin stays loaded for non-code previews while its page is shadowed. Code files open in `editor` tabs that claim the same `dsh-resource://file/` addresses the preview would otherwise show.

The tree roots itself at the **current thread's** `cwd`, not at the globally selected thread. That `cwd` is the worktree when the thread entered one, so switching worktrees, or opening a tab from another thread, moves the tree and any newly opened file to the right checkout. The header reads the checkout's branch and whether it is a linked worktree through a small `git rev-parse` call in the Host plugin.

The editor bundles Monaco and its editor worker into the existing client bundle; no extra route serves fonts or workers. TypeScript/JavaScript, CSS/SCSS/LESS, JSON/JSONC and HTML get real LSP features — completion, hover, definition and references across files, rename, formatting, folding, diagnostics, document symbols, and a problems view — from bundled `typescript-language-server` and `vscode-langservers-extracted` processes. The browser talks to them through the authenticated `/api/amirreza-sidebar-editor` route; the Host owns one stdio subprocess per language family and streams messages through long polls. A definition or reference that points at another file opens it in a new editor tab and reveals the range. Every language the editor claims still gets Monaco syntax highlighting. Saving is guarded: a file that changed on disk after it was read is refused instead of overwritten, and closing a dirty tab asks before discarding it.

The editor's design is part of `amirreza-ui-claude-theme`: the theme owns the `--claude-editor-*` surface and syntax tokens, the file-tree and status-bar chrome, the problems panel, and Monaco's floating widgets. Removing the theme plugin leaves the editor on a neutral DSH palette. `docs/sidebar-editor.md` records the design and LSP architecture, and the measured Claude code-theme palette.

After editing the plugin, install its dependencies and rebuild before restoring:

```sh
npm ci --prefix plugins/amirreza-sidebar-editor
npm run build --prefix plugins/amirreza-sidebar-editor
```

The plugin's own tests run with `npm test --prefix plugins/amirreza-sidebar-editor`. They start the real TypeScript and CSS language servers in temporary directories and cover the JSON-RPC framing, language ownership, file containment, address grammar, and worktree branch detection.

The theme plugin needs a rebuild after a palette change. The editor plugin owns Monaco, its workers and the language-server clients, so rebuild it and then fully reload the app; unlike a palette-only change it does not settle on hot reload.

## Verify

```sh
npm test
npm run lint
```

Tests use the installed DSH CLI and temporary DSH homes, not the live profile.
