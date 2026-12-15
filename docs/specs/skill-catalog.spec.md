---
title: "Skill catalog"
---

## Area

Task-specific instructions under `skills/`, discovered through each directory's
`SKILL.md`. Agent hosts decide which descriptions match a request.

## Requirements

- **R1:** Given a skill, when its metadata is read, then its kebab-case name matches its directory and a short description identifies a task trigger.
- **R2:** Given an unrelated task, when an agent considers these skills, then no entrypoint instructs it to load all personal notes or treats the skills as always-on memory. `agentic-memory` reads only the vault's memory index and the notes it points to.
- **R3:** Given performance work, when selecting guidance, then one `performance` entrypoint covers systems, browser, and GPU performance and routes to the references needed by the symptom. The former performance entrypoints are absent.
- **R4:** The global catalog contains `agentic-memory`, `performance` and `review`. Resource limits and process cleanup apply globally through `AGENTS.md`.
- **R5:** Given conditional reference material, when loading an entrypoint, then it links the relevant local references rather than requiring every reference to load.
- **R6:** Given `npm run check:skills`, when the catalog is valid, then name, description, entrypoint size, unscoped-loading wording, and local link checks in Markdown skill files pass. This structural check does not establish the host model's routing behavior.
- **R7:** Given AGENTS.md, when reading its documentation workflow, then `~/.agents` is the agent memory vault and `agentic-memory` owns memories. The retired communication, specification, atlas, hbs and stage entrypoints remain absent.
- **R8:** TypeScript and lint preferences live in `AGENTS.md`, which links directly to upstream anti-slop. The catalog excludes `configure-oxlint`.
- **R9:** The installer requires `review` and `agentic-memory`. Reviews report verified findings by default. Maintenance and explicit review-and-fix requests include scoped repairs and regression checks. Independent review depends on risk.
- **R10:** Given a skill in this catalog, when judging whether it belongs, then it is a procedure for one kind of task. Rules for every task live in AGENTS.md, project-specific procedures in that project's own skill folder, and library or framework knowledge is installed from its upstream rather than copied here.
- **R11:** The catalog excludes `debugging`, `factory` and `anthropic-design`. Full and selected installs remove their old managed links and preserve independent installations such as the designDNA skill.
