# AGENTS

Address the user as AMIRREZA. `GLOBAL` means `~/.agents/`.

## Astra and Sol workflow

- Handle self-contained work, quick questions, and explanations directly. Keep hard reasoning, decisions, integration, and final validation in the main session.
- Delegate only to reduce total context or work, or materially improve quality. Prefer one Luna worker for bounded research, implementation, or mechanical tasks. Scale effort to difficulty, reserving max for demanding work. Send only essential context and specify the scope and expected result. Request concise results and reuse the worker for follow-ups.
- Do not duplicate work or let workers spawn subagents. Use independent Sol (medium/high) review only for high-risk, subtle, or uncertain changes. Mention delegation only when useful.

## Agent memory

- `~/.agents` is a shared Obsidian vault and Git repo. `memory/` stores shared Claude Code auto-memory, one fact per file indexed in `MEMORY.md`. `projects/<project>/` stores Factory tasks.
- At task start, read `~/.agents/memory/MEMORY.md` and run `recall <keywords>`. Save durable facts and commit only vault paths you changed. Use `agentic-memory` for conventions and `factory` for pipeline and templates.

## Planning and decisions

- List approaches and choose the one with the fewest side effects and least long-term debt.
- If unsure, ask AMIRREZA via a question tool with relevant facts.

## Version control

- Keep the primary checkout on `main` or `master`. Start each session in a clean worktree under the project's `.worktrees/`, based on that branch. Work there.
- Commit each agent round. Cite intent and plan, or echo the request if neither exists. Prefix branches `feat-` or `fix-`, never `codex` or `claude`.

## Language and stack

- Prefer TypeScript, shadcn, and the Anthropic design language in `/anthropic-design` and designDNA for frontend work. Make every app responsive, including on mobile.

## Implementation and validation

- Validate and qualify each task. Finish the full scope before final validation. Check regressions first, then correctness and quality. Run cheap checks during implementation. Only the main session runs expensive whole-task checks at the end.

## Cleanliness

- Add no unused Markdown, JSON, or other files. Remove only your own scratch files, `.work` contents, and stray processes.
- Remove worktrees you created after committing to the target branch.

## Compaction

- After compaction, keep the goal, approved intent, plan and design paths, decisions and reasons, changed files, and next step. Drop unrelated questions and dead-end exploration.
