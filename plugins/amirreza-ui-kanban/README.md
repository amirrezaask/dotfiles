# @local/amirreza-ui-kanban

A Kanban board for DeepSeek Harness. The board takes over the central `main` panel on startup and collapses the left sidebar, so a project board fills the view. The standard Conversation stays loaded and is one click away.

## Use

- The board shows every thread from every workspace at once; a thread with no workspace is labelled by its folder. The top row searches all threads and returns to the standard chat with **Chat view**.
- Columns are derived from live thread state: **Needs input** (approval, plan review, or question), **Running**, **Idle**, and **Archived**. Drag a column header to reorder; Left/Right on a focused header moves it. The order is saved in `localStorage`.
- Cards reuse Core UI's `SidebarThreadCard` with a taller board measure. They show the workspace mark, title, activity or age, and the checkout branch or folder. Right-click a card or press Shift+F10 for the same thread menu as the sidebar. Archived cards are greyed and do not open; their context menu can restore them.
- Clicking a card opens it from the right in a drawer without leaving the board. The drawer renders the stock `conversation.content` factory bound with `SessionProvider`, so the transcript and composer are the built-in components. Drag its left edge or use Left/Right on the focused handle to resize; the width is saved. The close control or the backdrop closes it; **Open in full chat** switches to the standard Conversation with that thread selected, including its header, actions, and view tabs.
- The **Board** button in the conversation header and the **Board** icon in the sidebar's panel list return to the board. DSH resets layout state on reload, so the sidebar is collapsed again on each start.
- The drawer uses the optional `uiAnimations` service from `@local/amirreza-ui-animations`; without that plugin the board still works, without the slide.

## Build and test

```sh
npm ci
npm run build
npm run typecheck
npm test
```

The client bundle is committed in `dist/`. Rebuild it after changing `src/`.

## Limits

- Columns are automatic; there is no manual drag-and-drop of cards between columns or stored per-thread stage.
- Archived cards cannot be opened from the board.
- If the workspace list fails to load, the board still shows threads and uses folder names.
- On ordinary Web (not Desktop), a collapsed sidebar keeps its 56px rail; Desktop hides the column entirely.
