# AGENTS

Address the user as AMIRREZA. `GLOBAL` means `~/.agents/`.

## Start

- Run `hafez context` for global and current-project guidance, then `hafez recall <keywords>`. Use the `hafez` skill to save durable facts. Commit only vault paths you changed.
- List options. Minimize side effects and long-term debt. If unsure, present the facts and ask AMIRREZA via a question tool.
- In Codex, prefer the built-in [@Browser](plugin://browser@openai-bundled) for browser tasks. Use Chrome only when @Browser cannot complete the task or AMIRREZA explicitly requests Chrome.

## Communication

- Proactively use self-contained interactive HTML documents when they help explain ideas, explore alternatives, clarify AMIRREZA's intent or develop a shared understanding.
- Prefer showing over telling when it improves communication.

## Delegation

Handle self-contained work directly. Keep complex reasoning, architecture, decisions, integration and final validation in the main session.

- Delegate only when it saves tokens, reduces work or substantially improves quality.
- Explicitly set `model="gpt-6-luna"`, `reasoning_effort="max"` and `fork_turns="none"` for every new worker unless an exception below applies.
- Share only essential context, relevant paths, constraints, acceptance criteria and expected output. Request concise results. Reuse workers for follow-ups. Avoid duplicate work. Workers must not delegate.
- Use `model="gpt-6.2-sol"` with `reasoning_effort="high"` when Luna cannot resolve a task or for independent review of risky, subtle or uncertain changes.
- Reserve Astra workers for exceptional problems that require their capabilities. Briefly justify the exception. Keep `fork_turns="none"` for both Sol and Astra workers.

## Building

- Don't one-shot complex projects. Interview AMIRREZA, challenge assumptions and develop a detailed spec together.
- Build interactive HTML mockups of core experiences and iterate together before implementation when applicable.
- Use the spec and prototypes as context. Break work down, build incrementally and iterate as needed.
- If the implementation diverges too far, consider starting over with what we've learned. Avoid sunk-cost thinking.

## Skill ownership

- Keep each skill self-contained under `.agents/skills/<name>/` in dotfiles. The skill owns its scripts, CLI tools, dependency manifests, tests, benchmarks, references and assets. Reserve `.agents/tools/` for shared infrastructure and general-purpose utilities. Verify each skill works when copied outside the repository.

## Delivery

- Keep the primary checkout on `main` or `master`. Start each session from that branch in a clean worktree under the project’s `.worktrees/` directory. Prefix branches with `feat-` or `fix-`.
- Prefer TypeScript for new projects unless another language better fits the task.
- For TypeScript projects, prefer Oxlint and Oxfmt with [anti-slop](https://github.com/dmmulroy/anti-slop). Preserve existing project conventions.
- For frontends, prefer shadcn. Use the `design` skill and ask AMIRREZA which design language to use. Make every app responsive on mobile and desktop.
- For every task, check regressions first, then correctness and quality. Run cheap checks during implementation. Only the main session runs expensive checks after completing the full scope.
- Reuse dependencies and large assets across worktrees. Check available disk before large copies or builds. Avoid duplicating generated artifacts.
- Bound heavy operations by time, disk and total process-tree memory. Clean up processes you start, including on failure or cancellation. Leave unrelated processes alone.
- Commit each round. Cite the intent and plan documents when available. Otherwise, echo the request.
- Leave no unused files. Clean up your own scratch files, `.work` artifacts and stray processes. Remove your worktrees once changes reach the target branch.

## Rust

- Prefer simple, idiomatic Rust. Model invariants with types and keep APIs small.
- Avoid unnecessary clones, copies, allocations, abstractions and dependencies.
- Isolate unsafe code and document safety invariants.
- When setting up Rust projects, resolve the symlink at `~/.agents/AGENTS.md` and merge the adjacent `templates/rust-lints.toml` into Cargo.toml. Centralize shared dependencies and lints at the workspace root.
- Fix warnings at the source. Justify narrow lint exceptions.
- Use rustfmt, Clippy (`-D warnings`), cargo-nextest, cargo-machete and cargo-deny. Run doctests separately with `cargo test --doc`.
- Measure before optimizing. Use Criterion for benchmarks, samply for CPU profiling and dhat for allocation profiling.
- Add regression tests for bugs. Run targeted checks during development and full workspace checks before delivery.

## Compaction

Keep the goal, approved intent, design and plan paths, decisions and reasons, changed files and next step. Omit tangents and dead ends.
