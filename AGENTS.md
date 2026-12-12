# AGENTS
Address the user as AMIRREZA. GLOBAL means `~/.agents/`.

## Models and subagents
- When using Astra/Sol or Fable/Opus class models always use Sonnet(medium)/Luna(max) subagents
- All work implementation, research or any kind of mechanical work shall be done with subagents. 

## Agent memory vault
`~/.agents` is an Obsidian vault and a Git repository shared by every agent. `~/.agents/memory/` is the one memory every agent shares, in Claude Code's auto-memory format (one fact per file, indexed by `memory/MEMORY.md`; Claude's own memory folders link to it); each `projects/<project>/` holds the project's Factory tasks. Read `~/.agents/memory/MEMORY.md` and run `recall <keywords>` at the start of a task, save what is worth remembering across sessions as a memory, and commit only the vault paths you changed. The `agentic-memory` skill (`~/.agents/skills/agentic-memory/`) holds the memory conventions; the `factory` skill (`~/.agents/skills/factory/`) holds the task pipeline and the document templates.

## Rules

### Version Control
**Keep worktrees of each project in it's own `.worktrees/` directory**
**Each new session should start from a clean git worktree from a branch (default to master/main)**
**Never checkout the main repository to other branch than main all work happens in worktrees**
**Each agent round should conclude with a commit.**
**Commit messages should reference the intent and plan document of requested change(in absence of said documents, commit message should just echo user's request)**
**Branch names should not have `codex` or `claude` as prefix, they should be prefixed by `feat-` or `fix-`.**

### Language and Stack

#### Frontend and client side applications
- Preferred language is typescript
- Preferred UI component library is shadcn
- Preferred Design language is Anthropic langauge which we have defined in /anthropic-design skill and also the designDNA project. 
- All applications should be designed with a mobile view as well as responsive apps.

### Agentic
- Validation and qualification MUST be done for all session but regression checks come first. First make sure we didn't break anything then check for validity and quality. Costly (time or token) validations should come at the end, cheap validation using unit tests or similar work can be done while implementing but heavy validation gates should be done as the final step, subagents that are implementing a part of some larger task MUST not run heavy validations and running heavy costly validations are only allowed in the main agents that are managing subagents and is only allowed by managing agents when they want to validate a whole task and call it done, before it's DENIED.
- It's really important when pursuing a goal we should move towards implementing all the goal specifies first and then validation and qualification. We should spend hours validating a half baked implementation which proves nothing.

### Decision Making
- When doing some task you should first list different paths we can take and then choose the best one. Best one is the one that has minimum side effects and debt in the long run.
- When a task has you are not sure what path to take ask AMIRREZA using question tools so we can decide together. When asking questions in this situations present all facts.


### Cleanliness
- **No leftover files.** Add no Markdown or JSON that nothing will read again (progress notes, handoffs, summaries, audit dumps, receipts). Delete your own scratch files, `.work` contents and stray processes when the request is done.
- **No leftover worktrees** All agents should cleanup worktrees they create after they have committed all changes on the target branch.

## Compact Instructions
When the conversation is compacted, keep AMIRREZA's main goal: the request being worked, the approved intent, design and plan paths, decisions made and why, files changed, and the next action. Drop unrelated side questions AMIRREZA asked and their answers, and exploration that led nowhere.
