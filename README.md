# Dotfiles

My shell, terminal, editor and agent configuration lives in this checkout. Keep it in a stable location because installed symlinks point back here.

## Repository map

The histories of `AGENTS.md`, `amirreza-dsh` and `designDNA` are part of this repository. Make changes here, including changes to the projects below.

| Project | Where to start | What it contains |
| --- | --- | --- |
| Agent instructions | [Global rules](.agents/AGENTS.md) · [Installation](.agents/README.md) | Shared instructions, skill installation, Markdown previews and Obsidian tools |
| Hafez | [Memory CLI](.agents/skills/hafez/SKILL.md) | Project context, search, task indexes and versioned notes in a separate local vault |
| Review and performance | [Review](.agents/skills/review/SKILL.md) · [Performance](.agents/skills/performance/SKILL.md) | Code review, maintenance and performance investigations |
| designDNA | [Design skill](.agents/skills/design/SKILL.md) · [shadcn registry](.agents/skills/design/README.md) | Anthropic, OpenAI and Vice Mobile guides, tokens, components and [preview source](.agents/skills/design/examples/vice) |
| DeepSeek Harness | [DSH setup](dsh/README.md) · [Plugins](dsh/plugins) | Web and terminal profiles, desktop restore tools, sidebar editor, themes and usage display |
| Application themes | [Chrome and Rex](themes/README.md) · [Vercel](themes/vercel/README.md) | Installable themes for desktop applications |
| Shell and terminals | [Fish](fish) · [Starship](starship) · [tmux](tmux) | Rex, Ghostty, Kitty, Alacritty, fonts and shell utilities |
| Editors and tools | [Neovim](nvim) · [VS Code and Cursor](code) · [Pi](pi/README.md) | Sublime Text, IdeaVim, Git, Herdr and Pi extensions |

## Install

```sh
./sync
```

`sync` links the configuration into standard locations, including `${XDG_CONFIG_HOME:-$HOME/.config}/fish`. It is idempotent and reports conflicting files or directories. Use `./sync --force` when you intend to replace those conflicts. Existing shell symlinks installed by this checkout for Zsh and Nushell are removed during migration. Local configuration files and shell history stay in place.

Use Fish 3.6 or newer. `./sync --with-platform` installs Fish and Rust if missing, using Homebrew on macOS and the available system package manager on Linux. For a terminal that uses your login shell, set it with `chsh -s "$(command -v fish)"` from a POSIX shell once Fish is listed in `/etc/shells`.

## Optional installs

Use Node.js 24+ and npm for these optional groups. Run from the permanent checkout, since installed links point here.

| Command | Scope |
| --- | --- |
| `./sync --agents` | Install [instructions and tools](.agents/README.md) and individual skills, including [design](.agents/skills/design/SKILL.md). |
| `./sync --dsh` | Install DSH tooling and relocate existing plugin links from `~/dev/amirreza-dsh`. |
| `./sync --all` | Apply both groups and standard configuration. |
| `./sync --check` | Inspect all groups without writing. Returns nonzero on drift. Combine with `--agents` or `--dsh` to narrow the check. |

### Agents and Hafez

The root `AGENTS.md` points to `.agents/AGENTS.md`. Keep `~/.agents/` as its own Git repository. The installer links individual files and skills into it and preserves the Hafez memory vault and third-party skills. Never link the whole directory.

Run `hafez context` to see global and project guidance, then `hafez check` to validate the vault. Keep private notes and project data in `~/.agents/`. Only the CLI, tests and starter files live here.

### Design

The `design` skill replaces the standalone `anthropic-design` skill. Agent installation makes the guides available. To build the optional shadcn registry, run these commands from the repository root.

```sh
cd .agents/skills/design
npm ci
npm run build
```

The generated items land in `dist/registry/` inside the skill. The [Vice preview](.agents/skills/design/languages/vice/README.md) has its own dependencies.

### DeepSeek Harness

For a new DSH profile or a full restore, follow the [DSH instructions](dsh/README.md) from `dsh/`. Sync leaves profile selection and provider settings alone. Review the saved full-access defaults before restoring a profile. Keep API keys, login state and session data outside Git. See [application themes](themes/README.md) for Chrome and Rex.

## Rex

`./sync` links the entire `rex/` directory, so edits to `~/.config/rex/init.lua` are already in this checkout. Rex stores its macOS settings separately. Use Python 3 and the following commands from the repository root.

- After changing settings in Rex, run `./rex/preferences save` and review `git diff -- rex/preferences.json` before committing.
- On a new Mac, quit Rex and run `./rex/preferences restore` after `./sync`. Install SF Mono separately if needed. Add `--network` only if you also want the saved tailnet and web origin settings.
- Run `./rex/preferences check` to compare all saved settings, including network settings, with this Mac.

The snapshot includes terminal, sidebar, tab, server and update preferences, all four custom themes, and the light and dark selections. Rex follows the system appearance. Restore updates themes by ID and keeps other local themes. It leaves credentials, remote connections, session data, activity history and window placement alone. New Rex preference keys require an explicit entry in `rex/preferences`.

## Fish

All Fish sessions load tool paths, including shells started by editors and scripts. The configuration honors existing editor settings, XDG data and cache directories, and explicit tool locations such as `HOMEBREW_PREFIX`, `CARGO_HOME`, `GOBIN`, `GOPATH`, `PNPM_HOME`, `BUN_INSTALL`, and `VP_HOME`. Kiri and Vite+ compatibility shims are fallbacks. Vite+ loads its Fish integration on the first `vp` invocation or completion.

Fish supplies autosuggestions, syntax highlighting, Tab completion, and abbreviations. The prompt uses Starship when installed and includes Git branch and tracked status. Run `gs` for full Git status. With fzf installed, Ctrl-R searches history, Ctrl-T inserts paths, and Alt-C changes directories. Ctrl-Alt-R opens Fish's own history pager. Fish loads its helpers on demand and caches the generated Starship and fzf scripts in `${XDG_CACHE_HOME:-$HOME/.cache}/dotfiles/fish`.

Run `reload` to restart Fish with the current configuration or `profile` to time interactive startup. `gpsup` sets the current Git branch's upstream. `wip` stages changes, commits with the message `wip`, and pushes the current branch, stopping at the first failure.

## Checks

```sh
bash -n sync ghostty/scripts/session-picker.sh kitty/scripts/session-picker.sh \
  tmux/session-picker.sh tmux/copy-to-clipboard.sh
find fish -name '*.fish' -exec fish -n {} \;
ghostty +validate-config
nvim --headless -u nvim/init.lua '+qa'
```

With Vite+ and Go's `gopls` installed, check their lookup from a minimal inherited PATH:

```sh
env PATH=/usr/bin:/bin:/usr/sbin:/sbin XDG_CONFIG_HOME="$PWD" "$(command -v fish)" -lc '
  for name in vp node npm npx pnpm bun yarn gopls
    command -s "$name"; or exit 1
  end
'
```

The Pi extension under `pi/` has its own usage notes in [pi/README.md](pi/README.md). See the [Vercel palette reference](themes/vercel/README.md) for the corresponding themes.
