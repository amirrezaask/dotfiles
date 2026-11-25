# @local/amirreza-ui-kanban

A Kanban board for DeepSeek Harness. The board takes over the central `main` panel on startup and collapses the left sidebar, so a project board fills the view. The standard Conversation stays loaded and is one click away.

## Use

- The plugin replaces the main Conversation panel with the board and opens in board mode by default, even with no threads. The sidebar is collapsed on startup.
- The board shows every thread from every workspace at once; a thread with no workspace is labelled by its folder.
- **Chat view** in the board toolbar switches to a chat layout using the stock `conversation.content` factory, transcript, and composer, with a small header for **Board** and **Right rail**.
- Columns are derived from live thread state: **Needs input** (approval, plan review, or question), **Running**, **Idle**, and **Archived**. Drag a column header to reorder; Left/Right on a focused header moves it. The order is saved in `localStorage`.
- Cards reuse Core UI's `SidebarThreadCard` with a taller board measure. They show the workspace mark, title, activity or age, and the checkout branch or folder. Right-click a card or press Shift+F10 for the same thread menu as the sidebar. Archived cards are greyed and do not open; their context menu can restore them.
- Clicking a card selects the thread and opens it from the left in a drawer over the board. The drawer renders the stock `conversation.content` factory bound with `SessionProvider`. Drag its right edge or use Left/Right on the focused handle to resize; the width is saved. The close control or the backdrop closes it.
- The main panel keeps the reserved Conversation key, so the stock right rail keeps working on the right: files, the editor, terminal, and browser open in the app's right column. The **Right rail** button shows or hides it, and the left drawer leaves that column free.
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
- A blank New Session shows the standard conversation hero; the Board view appears after its first turn or when an existing thread is selected.
