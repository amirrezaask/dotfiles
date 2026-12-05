---
description: "A fast native terminal UI for DeepSeek Harness, built on Ink and the dsh-base profile."
kind: "package-bundle"
---

# @local/amirreza-dsh-tui

English

## Summary

A terminal client for DeepSeek Harness. It boots `dsh-base` in one process — no HTTP host, no browser, no Electron window — and renders the Agent's durable session stream with [Ink](https://github.com/vadimdemedes/ink). It is the native `tui` profile: the same Agent, tools, approvals, and persistence as the other surfaces.

The hot path is built for a terminal: finished conversation blocks go through Ink's `<Static>` and are written once, while only the streaming text, running tools, status line, and composer re-render. Text deltas are coalesced to roughly 35 fps.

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

- `src/runtime.ts` owns the Agent: create or resume, attach to `session/event`, `agent/assistant-stream`, `agent/status`, and answer `approval/request` / `user-questions/request` on the Agent scope.
- `src/store.ts` projects durable events into immutable history blocks and bounded live state.
- `src/app.tsx` is the Ink tree: `<Static>` transcript, live stream, tool cards, permission and question dialogs, composer, status line.
- `src/markdown.tsx` renders fenced code, headings, lists, and inline code once per committed message.

The bundled `lib/index.js` includes Ink and React; the profile only links this package. Build with `npm run build` after editing `src`.

## Known limitations

- No image rendering; image tool results show as text.
- Completed tool output is previewed (six lines); full output stays in the session log.
- Session resume replays the most recent 160 blocks, not the whole history.
- `/new` and an in-app model picker are not implemented yet; start a new process or pass `--model`.
- The profile uses `dsh-base` credentials; a model route without a key reports the provider's missing-credential error in the transcript.
