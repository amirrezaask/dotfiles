# Export the environment for interactive, login, and scripted Fish sessions.
set -qx EDITOR; or set -gx EDITOR nvim
set -qx GIT_EDITOR; or set -gx GIT_EDITOR "$EDITOR"
set -qx VISUAL; or set -gx VISUAL "$EDITOR"

set -l platform (command uname -sm | string split ' ')
set -l os $platform[1]
set -l data_home "$HOME/.local/share"
if test -n "$XDG_DATA_HOME"
    set data_home "$XDG_DATA_HOME"
end

if test -z "$PNPM_HOME"
    if test "$os" = Darwin; and test -z "$XDG_DATA_HOME"
        set -gx PNPM_HOME "$HOME/Library/pnpm"
    else
        set -gx PNPM_HOME "$data_home/pnpm"
    end
end
if test -z "$BUN_INSTALL"
    set -gx BUN_INSTALL "$HOME/.bun"
end

set -l cargo_bin "$HOME/.cargo/bin"
if test -n "$CARGO_HOME"
    set cargo_bin "$CARGO_HOME/bin"
end
set -l go_bin "$HOME/go/bin"
if test -n "$GOBIN"
    set go_bin "$GOBIN"
else if test -n "$GOPATH[1]"
    set go_bin "$GOPATH[1]/bin"
end

set -l brew_prefix "$HOMEBREW_PREFIX"
if test -z "$brew_prefix"
    set -l brew_candidates
    switch "$os"
        case Darwin
            if test "$platform[2]" = arm64
                set brew_candidates /opt/homebrew /usr/local
            else
                set brew_candidates /usr/local /opt/homebrew
            end
        case Linux
            set brew_candidates /home/linuxbrew/.linuxbrew "$HOME/.linuxbrew"
    end
    for prefix in $brew_candidates
        if test -x "$prefix/bin/brew"
            set brew_prefix "$prefix"
            break
        end
    end
end

# Vite+ installs the current and legacy layouts in these locations. Load its
# shell integration on demand via functions/vp.fish and completions/vp.fish.
if test -z "$VP_HOME"
    for vp_home in "$data_home/vp-run" "$HOME/.local/share/vp-run" "$HOME/.vite-plus"
        if test -x "$vp_home/bin/vp"
            set -gx VP_HOME "$vp_home"
            break
        end
    end
end
set -l vp_bin
if test -n "$VP_HOME"
    set vp_bin "$VP_HOME/bin"
end
set -l brew_bins
if test -n "$brew_prefix"
    set brew_bins "$brew_prefix/opt/zig@0.15/bin" "$brew_prefix/bin" "$brew_prefix/sbin"
end

# Preserve the inherited order, with compatibility shims kept behind it.
set -l fallback_bins "$HOME/.kiri/bin"
if test -n "$VP_HOME"
    set -a fallback_bins "$VP_HOME/fallback-bin"
end
set -l inherited
for entry in $PATH
    if not contains -- "$entry" $inherited $fallback_bins
        set -a inherited "$entry"
    end
end
set -gx PATH $inherited

fish_add_path --path --prepend /usr/local/bin /usr/local/sbin
fish_add_path --path --prepend --move $vp_bin "$cargo_bin" "$BUN_INSTALL/bin" \
    "$data_home/nvim/mason/bin" "$HOME/.gapcode/bin" "$HOME/.opencode/bin" \
    "$HOME/.local/bin" "$PNPM_HOME/bin" "$PNPM_HOME" "$HOME/.unity/bin" $brew_bins
fish_add_path --path --append "$go_bin"

fish_add_path --path --append $fallback_bins
