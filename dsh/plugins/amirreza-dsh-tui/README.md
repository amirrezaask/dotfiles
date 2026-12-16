---
description: "A fast native terminal UI for DeepSeek Harness, built on Ink and the dsh-base profile."
kind: "package-bundle"
---

# @local/amirreza-dsh-tui

English

## Summary

A terminal client for DeepSeek Harness. It boots `dsh-base` in one process — no HTTP host, no browser, no Electron window — and renders the Agent's durable session stream with [Ink](https://github.com/vadimdemedes/ink). It is the native `tui` profile: the same Agent, tools, approvals, and persistence as the other surfaces.

The hot path is built for a terminal: finished conversation blocks go through Ink's `<Static>` and are written once, while only the streaming text, running tools, status line, and composer re-render. Text deltas are coalesced to roughly 35 fps. A searchable command menu completes slash names as you type.

## Install

From this repository, with DeepSeek Harness closed for that profile:

```sh
npm run restore:tui
dsh --profile tui
```

`restore:tui` installs `profiles/tui` as `~/.dsh/profiles/tui`. To keep a separate copy:

```sh
npm run restore -- tui --target tui-dev
dsh --profile tui-dev
```

## Use

```sh
dsh --profile tui
dsh --profile tui --resume session-…
dsh --profile tui --model deepseek-v4 --permission-mode read-only
```

### Commands

Type `/` for the command menu. Local commands:

| Command | Action |
|---|---|
| `/model [query]` | Searchable model picker, then reasoning effort when the model advertises it |
| `/new` / `/clear` | Start a fresh session and clear the transcript |
| `/resume [query]` | Pick a persisted session and replay it |
| `/permissions` | Pick a permission preset |
| `/status` | Session, model, working directory, permission, tokens |
| `/cost` | Token usage for this session |
| `/context` | Token usage against the model's context window |
| `/export` | Write `dsh-session-<id>.md` into the working directory |
| `/init` | Ask the agent to write a repository `AGENTS.md` |
| `/help`, `/quit`, `/exit` | Help and exit |

The DSH command registry is delegated to: `/compact`, `/plan`, `/goal`, `/permission <preset>`, and `/feedback`. Their handlers run against the live Agent; results appear in the transcript.

### Keys

| Key | Action |
|---|---|
| `enter` | Send; queues a follow-up while the agent runs |
| `ctrl+j` (or `shift/alt+enter`) | Insert a newline |
| `esc` | Interrupt the turn, or clear the composer |
| `ctrl+c` twice | Quit |
| `ctrl+d` | Quit when idle |
| `↑` / `↓` | Prompt history |
| `←` / `→`, `ctrl+a/e/u/k/w` | Edit the composer |
| `y` / `n` / `esc` | Answer a permission prompt |

Slash commands: `/help`, `/model`, `/session`, `/quit`.

## How it works

`cordis.patch.yml` inserts one row over `@deepseek-ai/dsh-base`:

- `src/runtime.ts` owns the Agent: create, resume, switch sessions, model selection, permission presets, transcript export, and the `commands` registry; it attaches to `session/event`, `agent/assistant-stream`, `agent/status`, and answers `approval/request` / `user-questions/request` on the Agent scope.
- `src/models.ts` reads `ctx.llm` into the searchable provider catalog with reasoning metadata and context windows.
- `src/commands.ts` parses slash syntax and merges the TUI commands with the DSH registry.
- `src/store.ts` projects durable events into immutable history blocks and bounded live state.
- `src/app.tsx` is the Ink tree: `<Static>` transcript, live stream, tool cards, command menu, pickers, permission and question dialogs, composer, status line.
- `src/markdown.tsx` renders fenced code, headings, lists, and inline code once per committed message.

The bundled `lib/index.js` includes Ink and React; the profile only links this package. Build with `npm run build` after editing `src`.

## Providers and credentials

`profiles/tui/cordis.patch.yml` carries the same `llm-pi-ai` provider table as the personal web profile and defaults the TUI to `hormoz/~deepseek/deepseek-flash-latest`, which resolves from the shared DSH credential store. `/model` lists every configured provider; OpenAI Codex, for example, uses the Codex OAuth store and needs its own successful sign-in. A route without a credential reports the provider's error in the transcript and leaves other routes selectable.

## Long sessions

The live assistant tail is capped to the terminal height and clipped to its width, so a long reply cannot force Ink to clear and rewrite the full screen on every frame; the complete message is still committed to `<Static>` at the end. A pasted or very long prompt collapses to one caret-centered line. Resume replays the newest 160 blocks.

After `npm ci` in this package, `npm run demo` renders the real Ink tree with synthetic history and no model calls. Scenarios are `history` (default), `stream`, `tools`, `input`, and `short`; `MOCK_HISTORY`, `MOCK_LINES`, and `MOCK_HOLD` scale the fixture.

## Known limitations

- No image rendering; image tool results show as text.
- Completed tool output is previewed (six lines); full output stays in the session log and the `/export` transcript.
- Session resume replays the most recent 160 blocks, not the whole history.
- `/init` is model-driven and writes the file through the Agent; it does not analyze the repository locally.
- The TUI does not implement the browser-only Claude Code commands (`/login`, `/config`, `/mcp`, `/doctor`, `/vim`).