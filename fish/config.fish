if not status is-interactive
    return
end

set -g fish_greeting

# ---- Editor ----
abbr vim nvim
abbr vi nvim
abbr v nvim
abbr opencode opencode2
abbr o opencode2
abbr c claude
abbr gap gapcode

# ---- Git ------------------------------------------------------
abbr g git
abbr gcm 'git commit -m'
abbr gcam 'git commit -am'
abbr gca 'git commit -a'
abbr gc 'git commit'
abbr gco 'git checkout'
abbr gcb 'git checkout -b'
abbr gcd 'git clone'
abbr gd 'git diff'
abbr gdc 'git diff --cached'
abbr gds 'git diff --staged'
abbr gdt 'git difftool'
abbr gl 'git pull --tags --prune --ff-only'
abbr glg 'git log'
abbr ga 'git add'
abbr gp 'git push'
abbr gs 'git status'
abbr gf 'git fetch --all --prune -f'
abbr nah 'git restore --staged .; and git restore .; and git clean -fd'

# ---- Files ----
abbr l 'ls -lah'
abbr la 'ls -lAh'
abbr ll 'ls -lh'
abbr lsa 'ls -lah'

# ---- Go / Sublime ------------------------------------------------
abbr gg 'go build -v ./...'
abbr ss 'subl .'

# ---- Directory shortcuts ----------------------------------------
abbr -- - 'cd -'
abbr ... 'cd ../..'
abbr .... 'cd ../../..'
abbr ..... 'cd ../../../..'

# Keep the existing Starship prompt when available. Fish autoloads the
# native fallback from functions/fish_prompt.fish.
if __dotfiles_source_init starship init fish --print-full-init
    functions -q enable_transience; and enable_transience
else
    set -g fish_transient_prompt 1
end
