# Dotfiles

Personal configuration for Neovim, Rex, Ghostty, Kitty, Alacritty, tmux, Fish, Nushell, Zsh, VS Code/Cursor, Sublime Text, Git, Herdr, and Pi.

## Install

```sh
./sync
```

`sync` creates absolute symlinks into the standard config locations. It is idempotent and refuses to replace an existing file or directory unless explicitly requested:

```sh
./sync --force
```

Use `./sync --with-platform` to install Rust and the configured Zsh plugins. Other optional tools used by these configs include `fzf`, `fd`, `rg`, `jq`, `starship`, `nvim`, and `hunk`.

## Nushell

`nushell/config.nu` sources one file per concern from `nushell/modules/` (prompt, title, completion, history, keys, git, aliases, ai), with matching tests in `nushell/tests/`. `sync` links `modules/` next to each `config.nu` link, so add new files there.

The two-line prompt shows the directory, Git branch and tracked change counts, the last exit code, slow command durations and the time; it needs a Nerd Font. Run `gs` for full Git status, including untracked files and edits within submodules. The tab title is the folder name, plus the running program. Use Tab for fuzzy path completion; install `carapace` (`brew install carapace` on macOS) for command flags and arguments, including Git aliases.

Press Ctrl-R to search history from the current directory, or Ctrl-Alt-R to search all directories. Both menus show unique commands in order of their most recent use. Ctrl-T inserts files picked with fzf, Alt-C changes into a picked folder, and Space after an alias name expands it in place, like fish abbreviations. Run `reload` after changing the configuration.

`sai`, `hr` and `codex-raskarpour`/`codex-amirov` are ported from fish; keep their model ids in sync with `fish/functions/`.

`wip` stages changes, commits with the message `wip`, and pushes the current branch. It stops and reports an error if any step fails.

## Checks

```sh
bash -n sync ghostty/scripts/session-picker.sh kitty/scripts/session-picker.sh \
  tmux/session-picker.sh tmux/copy-to-clipboard.sh
fish -n fish/config.fish fish/conf.d/vite-plus.fish
nu --env-config nushell/env.nu --config nushell/config.nu --commands 'exit'
nu --env-config nushell/env.nu --config nushell/config.nu --commands 'source nushell/tests.nu'
zsh -n zsh/.zshrc
ghostty +validate-config
nvim --headless -u nvim/init.lua '+qa'
```

On macOS with Vite+ and `gopls` installed, check that Fish finds them from the system PATH:

```sh
env PATH=/usr/bin:/bin:/usr/sbin:/sbin XDG_CONFIG_HOME="$PWD" "$(command -v fish)" -lc '
  for name in vp node npm npx pnpm bun yarn gopls
    command -s "$name"; or exit 1
  end
'
```

The Pi extension under `pi/` has its own usage notes in [`pi/README.md`](pi/README.md). The Vercel palette reference lives in [`themes/vercel/README.md`](themes/vercel/README.md).
