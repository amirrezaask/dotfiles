# Amirreza’s DeepSeek Harness setup

This repo is a collection of DeepSeek Harness profiles and reusable plugins. The `agent-board` profile replaces the entire DSH window with a full-window Kanban board for agents. The `web` profile keeps the normal conversation UI with Core UI, Core Animations, Codex Usage, Session Spotlight, the Claude desktop theme, the custom left sidebar, a Monaco sidebar editor, and whole-interface desktop zoom. Both use the Web template, which shares its UI bundle with Desktop. The repo does not sync changes made in the running app back to Git.

## Install into Desktop (optional)

Requires Node.js 24+, npm, and DeepSeek Harness. Tested with DSH Desktop `0.2.2-rc.5` on macOS. The installer uses the CLI bundled in the standard macOS install (`/Applications`), or `dsh` on `PATH` if it is not there.

```sh
npm ci
npm run restore:desktop
```

The shortcut restores the saved `amirreza-web` profile to the built-in `desktop` target; it is equivalent to `npm run restore -- amirreza-web --target desktop --override`. `npm run restore:web` restores the same profile to the built-in `web` target. To install the full-window agent board instead, quit DeepSeek Harness and run `npm run restore:agent-board` (or `npm run restore -- agent-board --target desktop --override`).

Fully quit DeepSeek Harness Desktop before restoring `desktop`, and run the command in an external terminal. No Plugins UI or first launch is needed. Start Desktop again after the command succeeds. The plugin bundles are linked to this checkout; keep it in place, or rerun the restore from its new location.

The restore replaces the selected profile under `${DSH_HOME:-$HOME/.dsh}/profiles`. It does not touch other profiles or home-level data. `--override` is required for any built-in target (`desktop`, `web`, `headless`, `acp`, `sdk`, `sdk-minimal`) or existing custom target. Stop the target runtime first. The old profile is saved as `previous` in the printed `.restore-<target>-*` directory. If a restore step fails, the installer attempts to put it back. To roll back a successful restore, stop the runtime, move the restored profile aside, and move `previous` back to its original path.

The personal profile intentionally preserves the current **full-access, no-approval** default. Sign into DSH and the Codex CLI separately on a new machine; supply `HORMOZ_API_KEY` outside Git if using that provider. Tokens, `.env` files, logs, and session data do not belong in this repo. Home-level DSH overrides, if present, still take precedence.

## Preview without touching Desktop

```sh
npm run preview -- amirreza-web
npm run preview -- agent-board
```

This restores a Web-based profile in a fresh temporary DSH home, starts it on a free local port, and opens the default browser. Press Ctrl+C in the terminal to stop DSH and remove its temporary profile, sessions, and settings. Closing the browser tab alone does not stop the server. Add `--no-open` to skip opening the browser and use the URL printed by DSH instead.

The preview doesn’t read the live profile or copy its credentials. It is not a filesystem sandbox: plugins still run as your user and can access files outside the temporary home.

## Keep a separate profile

```sh
npm run restore -- amirreza-web --target try-ui
dsh --profile try-ui
```

Omit `--target` to install using the saved name (`amirreza-web`). A custom target uses the Web template as its base and does not replace the macOS app’s profile.

To save a new profile in Git, copy `profiles/amirreza-web` to a new lowercase name under `profiles/`. Its `profile.json` specifies a DSH template and the plugin directory names from `plugins/` in load order. Keep only that profile’s settings in `cordis.patch.yml` (use `[]` for no overrides). A built-in target must match the saved template; `desktop` accepts Web-based setups.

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

`amirreza-ui-claude-theme` maps the Harness `--dsw-*` tokens onto the Claude desktop design language, measured from Claude 6.28899.6: a warm ivory ground (`#fcfcfb` page, `#faf9f5` sidebar), `#141413` ink, clay marks, 16/22 serif assistant prose, and the 14px composer. It is one browser stylesheet; no stock component is forked, and removing `amirreza-ui-claude-theme` from the saved profile restores the stock look. The plugin also restyles the assistant prose, the empty-state hero, the user bubble, and menu/dialog radii.

Anthropic Sans and Anthropic Serif are proprietary and no font bytes live in this repository. The stylesheet names them first, so they render when the families are installed locally; otherwise it falls back to the system sans and Georgia. To preview the theme without touching Desktop:

```sh
npm run preview -- web
```

After editing the stylesheet, rebuild the bundle before previewing or restoring: `npm run build --prefix plugins/amirreza-ui-claude-theme`.

## Desktop zoom

`amirreza-ui-zoom` makes ⌘/Ctrl + `+` and `−` zoom the whole interface — layout, text and controls — instead of only the font. ⌘/Ctrl + `0` returns to 100%. The plugin scales the document root, which Chromium treats like page zoom: viewport units, fixed overlays and hit targets scale with the layout, and the page keeps fitting the window (50% to 300% in browser-style steps).

It replaces Desktop's built-in shortcut behavior, where those keys only stepped the text, code and terminal font sizes by 1 px; the Electron shell itself has no page-zoom support. Those steps remain available as the font-size steppers in Settings. DSH's shortcut reference still lists the bundled font-size actions, so those two rows keep their old labels even though the keys now zoom. Web profiles keep the browser's own zoom.

The level persists through the profile's settings document (`amirreza-ui-zoom.zoom` in the installed profile's `cordis.patch.yml`), so it survives restarts until the next restore replaces that file.

## Threads sidebar

The profile’s Threads sidebar is inspired by [T3 Code](https://t3.codes/). It groups threads by workspace or folder, with inline search, an active thread marker, and expandable groups. It uses Core UI’s shadcn sidebar controls and Core Animations’ disclosure preset, which honors Reduce Motion. The plugin replaces the visible stock navigation and workspace controls. DSH still handles resizing, the narrow-screen drawer, and the Settings dialog opened next to the thread count. Remove `amirreza-ui-sidebar-left` from the saved profile to restore the stock sidebar.

The sidebar uses Core UI’s reusable `SearchInput` and `SidebarThreadCard`. Cards show the workspace, last update or live activity, and a recorded worktree branch when available.

Right-click the Threads sidebar background (or press Shift+F10 when it is focused) to switch between **Group by workspace** and **Recently updated**, a single newest-first list. The selected view is saved in the profile's settings document and restored on restart. Search works in both views. Hover or focus a workspace header to reveal its **+** and start a thread there. The **+** in the **Recently updated** header uses DSH’s default workspace selection. Right-click a thread for DSH’s built-in actions such as Archive, Rename, Pin, Fork, and Copy Session ID; available actions depend on access and thread state.

After editing the plugin, install its dependencies and rebuild before restoring:

```sh
npm ci --prefix plugins/amirreza-ui-agent-kanban
npm run build --prefix plugins/amirreza-ui-agent-kanban
```

The plugin's tests run with `npm test --prefix plugins/amirreza-ui-agent-kanban`.

## Sidebar editor

`amirreza-sidebar-editor` replaces the right sidebar's **Files** page with a workspace tree and a Monaco editor. It registers an `extension` tab type for the builtin `files` kind, so the stock files plugin stays loaded for non-code previews while its page is shadowed. Code files open in `editor` tabs that claim the same `dsh-resource://file/` addresses the preview would otherwise show.

The tree roots itself at the **current thread's** `cwd`, not at the globally selected thread. That `cwd` is the worktree when the thread entered one, so switching worktrees, or opening a tab from another thread, moves the tree and any newly opened file to the right checkout. The header reads the checkout's branch and whether it is a linked worktree through a small `git rev-parse` call in the Host plugin.

The editor bundles Monaco and its editor worker into the existing client bundle; no extra route serves fonts or workers. TypeScript and JavaScript get real LSP features — completion, hover, definition, references, rename, formatting, folding, diagnostics, and document symbols — from a bundled `typescript-language-server` process per open worktree. The browser talks to that process through the authenticated `/api/amirreza-sidebar-editor` route; the Host owns the subprocess and streams messages to the browser through long polls. Other languages get Monaco syntax highlighting (and no language server yet). Saving is guarded: a file that changed on disk after it was read is refused instead of overwritten, and closing a dirty tab asks before discarding it.

After editing the plugin, install its dependencies and rebuild before restoring:

```sh
npm ci --prefix plugins/amirreza-sidebar-editor
npm run build --prefix plugins/amirreza-sidebar-editor
```

The plugin's own tests run with `npm test --prefix plugins/amirreza-sidebar-editor`. They start the real language server in a temporary directory and cover the JSON-RPC framing, file containment, address grammar, and worktree branch detection.

## Verify

```sh
npm test
npm run lint
```

Tests use the installed DSH CLI and temporary DSH homes, not the live profile.
