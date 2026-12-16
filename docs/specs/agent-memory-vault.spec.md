---
title: "Agent memory vault"
---

## Area

`skills/hafez/` owns the conventions of `~/.agents` as the agent memory
vault: memories, `hafez recall` and how to write to the vault.

## Requirements

- **R1:** Given any agent with file access, when it uses the vault, then `~/.agents` is plain Markdown in one Git repository that is also an Obsidian vault; no server, plugin or MCP is required.
- **R2:** Hafez keeps one current decision per Markdown file in `memory/`. The slug matches the filename, the description summarizes current guidance, and `metadata.type` is user, feedback, project or reference. Use `metadata.project` for the home-relative checkout, required for project decisions. Exclude secrets, private third-party data and temporary task details.
- **R2a:** `hafez context` selects global and current-project index entries. `hafez recall` ranks distinct term coverage, exact phrase, project relevance and body matches, returning one excerpt per file with a line number. Skip the generated index. Rank up to five distinct files with Unicode word matching and BM25. For one or two tokens keep maximal term coverage, then prefer exact, project and title matches. Longer queries allow partial evidence from multiple files. Default to the current task index. `--all` removes the limit and includes every task index. Linked worktrees resolve to the main checkout.
- **R2b:** Given `hafez tasks-index [project]`, when it runs, then it rewrites `projects/<project>/TASKS.md` with one line per task and indented subtask lines: name linked to the task directory, the stage read from its documents (`new`, `intent`, `design`, `plan`, `build`, or `done` when `REVIEW.md` records `**Review verdict:** PASS` or a subtask's `PLAN.md` records `**Merged:**`), the title from the first heading of `INTENT.md` (the directory name without one), and links to its Markdown documents. `TASK.md` is not read. Agents never edit `TASKS.md` by hand.
- **R3:** A standalone copy of `skills/hafez/` includes the CLI, dependencies and lockfile, tests, benchmark suite and vault assets. After `npm ci`, `node scripts/hafez.ts init` initializes a vault without the parent checkout. CLI commands are init, context, recall, save, check, index and tasks-index.
- **R5:** Given concurrent agents, when committing to the vault, then each commits only the paths it changed. Hafez serializes saves and index rebuilds. Updates require a matching original Git blob ID. Reject malformed notes, duplicate bodies, and missing sibling links before writing. Generate MEMORY.md deterministically. Check detects drift without writing. Installation initializes or verifies local Git without staging existing notes.
- **R6:** Given installation, when the vault seed in `skills/hafez/assets/vault/` is copied into `~/.agents`, then existing files are never replaced. The vault's `.gitignore` tracks only `memory/`, `projects/` and `.obsidian/app.json`, so installed skills, tools and links stay out of the vault's history. Installation sets Claude Code's `autoMemoryDirectory` to `~/.agents/memory` when unset and replaces each empty `~/.claude/projects/*/memory` folder with a link to it; a folder that still holds memories is kept and reported.
