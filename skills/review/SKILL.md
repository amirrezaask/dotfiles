---
name: review
description: Review a diff, PR, module or codebase for verified issues. Use for explicit code reviews, review-and-fix requests, maintenance passes and pre-launch hardening. Ordinary implementation and casual feedback do not trigger this skill.
---

# Review and maintenance

## Set the scope

- **Review or audit** means report findings only. Leave files unchanged,
  including when running checks that support automatic fixes.
- **Review and fix, maintenance or hardening** includes targeted repairs
  within the requested scope. Explicit limits such as “report only” take priority.
- **Simplification** preserves behavior, public APIs, storage formats and keys.
  Add characterization tests where needed before changing under-tested code.

For a change, use the requested base or the merge base with the target branch.
For local work, include staged, unstaged and relevant untracked files. Check
the actual diff against the request, specs and callers. Separate pre-existing
issues from regressions the change introduces or worsens.

For a broader pass, cover the named areas. When prioritizing, start with paths
where users could lose data, incur a charge or get stuck. Make partial coverage
explicit. Use [past failure patterns](references/failure-patterns.md) when
reviewing web delivery, payments, authentication or content handling.

## Verify findings

- **Correctness** — Trace a concrete input through the affected callers.
  Check failure paths, concurrency, compatibility and weakened tests.
- **Security** — Check authorization at trust boundaries, handling of
  untrusted data and exposure of sensitive information in logs or responses.
- **UI** — For visual changes, inspect the running interface on mobile and
  desktop against the design. Check focus, keyboard access and contrast.
- **UX** — Walk the affected journey through failure, recovery and completion.
  Check what happens to user input and pending actions.

Use independent review when it materially improves confidence in a risky
change. Give reviewers the scope and evidence without suggesting conclusions.
Verify their findings against the code, merge duplicates and discard unsupported
claims. Distinguish observed failures from risks that still need confirmation.

## When fixing

Reproduce the problem where feasible, check the baseline and make a focused
repair. Run the relevant regression checks and repeat the original flow.
If working concurrently, keep file ownership clear and review the combined
diff for interactions. Follow the project's rules for commits and heavy checks.

For an iterative pass, revisit affected paths until the requested stopping
condition is met or no actionable issues remain in scope. Report concrete
blockers when further progress depends on missing evidence or a decision.

## Report

Lead with the highest-impact findings. Give the file and line, triggering
condition, user impact, evidence and recommended or applied fix. State what
was checked, what remains open and what could not be verified. If nothing
actionable surfaced, say so and identify any meaningful gaps.
