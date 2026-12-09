# Sidebar v2 — intent and plan

## Intent

AMIRREZA asked to "vastly improve" the custom left sidebar's design and capabilities, and chose
**path A**: keep the DeepSeek Harness engine, rebuild the presentation layer on top of it.

The first version of `amirreza-ui-sidebar-left` replaced the `sidebar.workspaces` section with a
reskin that reimplemented a fraction of the stock Workspace browser and hid the rest of the stock
sidebar with a nested `:has()` selector chain. It lost pinning, manual order, workspace management,
content search and keyboard navigation, and the styling hack would break on any DSH layout change.

## Decisions

1. **One occupant, no DOM trickery.** `sidebar.workspaces` is a `kind: 'single'` slot; the engine
   renders `entriesOfSlot(slot)[0]`, so a single registration replaces the stock browser outright.
   The v2 client registers once at `priority: -1` and deletes the `:has()` chrome-hiding CSS.
   The stock shell supplies the brand row, scroll region and Settings footer. Its New Session
   row and global panel launcher (Plugins, Automation tasks, More) are hidden: a workspace's
   `+`, `n` and the logo already start threads, so those rows were only noise. Removing the
   plugin restores them.
2. **Keep the engine.** Session actions go through the `uiWorkspace` client service
   (`pinSession`, `unpinSession`, `archiveSession`, `unarchiveSession`, `forkSession`,
   `openSession`, `startSession`, `connectWorkspace`, `pickDirectory`, `whenAccess`) and the
   `workspaces` service. Nothing about host state, order or permissions is reimplemented.
3. **Reuse the stock context menu.** Session right-click still targets the stock menu
   (`contextMenus`), so rename, fork, copy-id and pin/archive stay one keystroke away without
   duplicating their dialogs.
4. **Attention leads.** Rows sort pinned → awaiting the user (approval / question / plan review) →
   running → unread completion → recency. A 2px state rail carries the state; colour is semantic
   only. The hash-coloured initials badges are removed (identity is the title + project meta line).
5. **Keyboard first.** Roving Arrow/Home/End navigation with Enter to open, `⌘K` quick switcher,
   `/` to filter, `n` for a new thread in the current workspace.
6. **Persist what the user changes** — view mode, collapsed workspaces and archived visibility —
   through the existing `configForms` settings namespace.

![Threads sidebar v2 before the minimal-shell trim](sidebar-v2-preview.png)

## Scope

In: grouped/flat views, pin, archive/unarchive, new thread per workspace, metadata search
(title, project, path, branch), attention ordering and aggregate group status, keyboard
navigation, quick switcher, collapse persistence, empty/loading states, density and token-based
styling.

Out for now (documented, not silently lost): manual drag reordering (needs the package-local
order store), workspace tree nesting, workspace add/rename/delete UI (still reachable through the
stock surfaces), scheduled-task and subagent badges.
