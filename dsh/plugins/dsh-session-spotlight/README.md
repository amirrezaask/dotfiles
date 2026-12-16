# Session Spotlight

A centered session switcher for DeepSeek Harness Desktop. Search by session or workspace name, use ↑/↓ to select, Enter to open, and Escape to dismiss. The switcher does not search message contents or include archived sessions.

## Install and assign ⌘K

1. In Harness, open **Plugins → Add plugin** and choose this local directory. The built bundle is included.
2. Open **Keyboard shortcuts** with ⌘/ or **Settings → General → Edit shortcuts**. Clear ⌘K from the built-in **Search sessions** command, then record ⌘K for **Switch session**. Harness rejects duplicate defaults, so the plugin does not edit your keyboard settings when it loads.

Standalone browsers cannot assign plain ⌘K through Harness; use the Desktop app for this shortcut.

## Development

Run `npm ci`, `npm test`, `npm run typecheck`, `npm run lint`, and `npm run build`. The built JavaScript in `dist` is checked in so a local install does not run a build script.
