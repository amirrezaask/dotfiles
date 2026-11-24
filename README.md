# Amirreza’s DeepSeek Harness setup

This repo is a collection of DeepSeek Harness profiles and reusable plugins. The current `amirreza-desktop` profile preserves the Desktop setup, including Core Animations, Codex Usage, and Session Spotlight. The repo does not sync changes made in the running app back to Git.

## Install and restore

Requires Node.js 24+, npm, and DeepSeek Harness. Tested with DSH Desktop `0.2.2-rc.5` on macOS. The installer uses the CLI bundled in the standard macOS install (`/Applications`), or `dsh` on `PATH` if it is not there.

```sh
npm ci
npm run restore -- amirreza-desktop --target desktop --override
```

Fully quit DeepSeek Harness Desktop before restoring `desktop`, and run the command in an external terminal. No Plugins UI or first launch is needed. Start Desktop again after the command succeeds. The plugin bundles are linked to this checkout; keep it in place, or rerun the restore from its new location.

The restore replaces the selected profile under `${DSH_HOME:-$HOME/.dsh}/profiles`. It does not touch other profiles or home-level data. `--override` is required for any built-in target (`desktop`, `web`, `headless`, `acp`, `sdk`, `sdk-minimal`) or existing custom target. Stop the target runtime first. The old profile is saved as `previous` in the printed `.restore-<target>-*` directory. If a restore step fails, the installer attempts to put it back. To roll back a successful restore, stop the runtime, move the restored profile aside, and move `previous` back to its original path.

The personal profile intentionally preserves the current **full-access, no-approval** default. Sign into DSH and the Codex CLI separately on a new machine; supply `HORMOZ_API_KEY` outside Git if using that provider. Tokens, `.env` files, logs, and session data do not belong in this repo. Home-level DSH overrides, if present, still take precedence.

## Preview without touching Desktop

```sh
npm run preview -- amirreza-desktop
```

This restores a Web-based profile in a fresh temporary DSH home, starts it on a free local port, and opens the default browser. Press Ctrl+C in the terminal to stop DSH and remove its temporary profile, sessions, and settings. Closing the browser tab alone does not stop the server. Add `--no-open` to skip opening the browser and use the URL printed by DSH instead.

The preview doesn’t read the live profile or copy its credentials. It is not a filesystem sandbox: plugins still run as your user and can access files outside the temporary home.

## Keep a separate profile

```sh
npm run restore -- amirreza-desktop --target try-ui
dsh --profile try-ui
```

Omit `--target` to install using the saved name (`amirreza-desktop`). A custom target uses the Web template as its base and does not replace the macOS app’s profile.

To save a new profile in Git, copy `profiles/amirreza-desktop` to a new lowercase name under `profiles/`. Its `profile.json` specifies a DSH template and the plugin directory names from `plugins/` in load order. Keep only that profile’s settings in `cordis.patch.yml` (use `[]` for no overrides). A built-in target must match the saved template; `desktop` accepts Web-based setups.

The Session Spotlight snapshot is based on commit `75eb9d0bafd61808667d7cd017860990c6b27c41` and includes the local animation opt-in in its source and tracked runtime build. Restoring links the ready-to-use bundle; it does not build it or run its tests.

## Plugin animations

Core Animations uses [Motion](https://motion.dev/) to fade and scale in the Session Spotlight dialog and slide and fade in the Codex Usage reset popover. To turn off both effects in a saved profile, remove `dsh-core-animations` from its plugin list. Both plugins still work, and Core Animations also honors the system's Reduce Motion setting.

Other plugins can opt in by adding `data-dsh-animate-in="dialog"` to a native dialog opened with `showModal()`, or `data-dsh-animate-in="popover"` to a native popover. Only entrances animate; closing and focus behavior stay native.

The animation client is bundled for offline use. After editing it, run `npm ci --prefix plugins/dsh-core-animations` and `npm run build --prefix plugins/dsh-core-animations`, then commit the rebuilt bundle.

## Verify

```sh
npm test
npm run lint
```

Tests use the installed DSH CLI and temporary DSH homes, not the live profile.
