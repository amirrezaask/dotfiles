# @local/amirreza-ui-agent-kanban

A full-window Kanban board for DeepSeek Harness agents. The board is a global
main panel and the plugin replaces the left navigation and the right rail with
empty surfaces, so enabling it turns the whole DSH window into the board. The
board is the startup view, even when DSH restores a session.

The stock Conversation stays intact behind the board. Opening a card selects
that panel with the active session, so the stock header, transcript, composer,
model controls, and subagent navigation are the real ones.

## Use

- Every top-level thread is an agent card. Cards reuse Core UI's
  `SidebarThreadCard`, the same component as the Threads sidebar, and show the
  workspace mark, title, live activity, and checkout branch or folder.
- Columns come from live state: **Needs input** (approval, plan review, or
  question), **Running**, **Idle**, and **Archived**. Drag a column header to
  reorder; Left/Right on a focused header moves it. The order is stored in
  `localStorage`.
- Clicking a card opens the stock Conversation full-screen: the header,
  transcript, composer, model controls, and subagent navigation are the stock
  components. The **Board** button in the Conversation header returns to the
  board. Both directions crossfade with a small lift through the browser's View
  Transition API; Reduce Motion skips the transition.
- Surfaces, borders, labels, radii, and state colors come from the active DSH
  theme tokens (`--dsw-alias-*`, `--dsw-radius-*`), so the board follows light,
  dark, and custom themes instead of shipping its own palette.
- **New agent** starts a conversation in the current workspace, or opens the
  stock empty conversation when no workspace exists. **Chat** reopens the
  currently selected conversation.
- Right-click a card (or press Shift+F10 on it) for the same thread menu the
  sidebar offers, including Archive, Rename, Pin, Fork, and Copy Session ID.
  Archived cards are shown greyed and do not open.
- The plugin registers an empty occupant for `sidebar`, `shell.leading`, and
  `rightbar` and pins the frame's outer grid columns to zero. Sidebar and right
  rail plugins in the loaded profile therefore cannot render, even when they
  remain installed. Its own CSS clears the collapsed navigation rail as well,
  so no 56px strip survives.

The board only lists top-level threads; subagent conversations stay in the
Conversation's Subagent catalog.

## Build and test

```sh
npm ci
npm run build
npm run typecheck
npm test
```

The bundled client is committed in `dist/`. Rebuild it after changing
`src/`.

## Limits

- Columns are automatic; there is no manual drag-and-drop of cards between
  columns or a stored per-agent stage.
- Archived cards cannot be opened from the board.
- If the workspace list fails to load, the board still shows agents and uses
  their folder names.
- The whole-window mode disables the right rail and the sidebar-hosted
  Settings entry with the sidebar. Chat keeps the Conversation header's model,
  approval, permission, and subagent controls, but file previews, the editor,
  the terminal, the browser, and general Settings are not reachable while this
  profile is active.
