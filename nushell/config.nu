# Nushell config mirroring fish/config.fish.

$env.config.show_banner = false

# ---- Prompt ----------------------------------------------------------
# p10k "lean" style: two lines, Nerd Font glyphs, status at the end of line one.
#   ~/dev/dotfiles  master ⇣1 ⇡2 +1 !3 ?2  ✘ 1  4.2s  14:02:11
#   ❯
# One `git status` call per prompt supplies branch, ahead/behind and counts.
def nu-git-status [] {
    let result = (try {
        do { ^git --no-optional-locks status --porcelain=v2 --branch } | complete
    } catch { {exit_code: 1} })
    if $result.exit_code != 0 { return null }
    let lines = ($result.stdout | lines)
    let header = {|key|
        let prefix = $"# branch.($key) "
        $lines | where {|line| $line starts-with $prefix } | get 0? | default "" | str replace $prefix ""
    }
    let head = (do $header head)
    let oid = (do $header oid)
    let ab = (do $header ab | split row " " | where {|part| not ($part | is-empty) })
    let changes = ($lines | where {|line| $line =~ '^[12] ' } | each {|line| $line | str substring 2..3 })
    {
        branch: (if $head == "(detached)" { null } else { $head })
        commit: (if $oid == "(initial)" { "" } else { $oid | str substring 0..6 })
        ahead: ($ab | get 0? | default "+0" | str substring 1.. | into int)
        behind: ($ab | get 1? | default "-0" | str substring 1.. | into int)
        staged: ($changes | where {|xy| ($xy | str substring 0..0) != "." } | length)
        modified: ($changes | where {|xy| ($xy | str substring 1..1) != "." } | length)
        conflicted: ($lines | where {|line| $line starts-with "u " } | length)
        untracked: ($lines | where {|line| $line starts-with "? " } | length)
    }
}

def nu-git-branch [] {
    nu-git-status | get branch? | default ""
}

def nu-prompt-git [] {
    let status = (nu-git-status)
    if $status == null { return "" }
    let name = if $status.branch == null { $"@($status.commit)" } else { $status.branch }
    let counts = (
        [[$status.behind "⇣" cyan] [$status.ahead "⇡" cyan] [$status.conflicted "~" red]
         [$status.staged "+" yellow] [$status.modified "!" yellow] [$status.untracked "?" blue]]
        | where {|count| $count.0 > 0 }
        | each {|count| $"(ansi $count.2)($count.1)($count.0)" }
    )
    let color = if ($counts | is-empty) { "green" } else { "yellow" }
    [$"  (ansi $color)\u{f126} ($name)"] | append $counts | str join " "
}

def nu-prompt-directory [] {
    let relative = (try { $env.PWD | path relative-to $nu.home-dir } catch { null })
    let directory = match $relative {
        null => $env.PWD
        "" => "~"
        _ => ([~ $relative] | path join)
    }
    let leaf = ($directory | path basename)
    let prefix = ($directory | str substring 0..<(($directory | str length) - ($leaf | str length)))
    $"(ansi blue)\u{f07c} ($prefix)(ansi blue_bold)($leaf)(ansi reset)"
}

def nu-prompt-duration [milliseconds: int] {
    if $milliseconds < 2000 { return "" }
    let seconds = ($milliseconds / 1000)
    let text = if $seconds < 60 { $"($seconds | math round --precision 1)s" } else {
        let whole = ($seconds | math floor)
        $"($whole // 60)m($whole mod 60)s"
    }
    $"(ansi yellow)\u{f252} ($text)(ansi reset)"
}

def nu-prompt-status [] {
    let exit = if $env.LAST_EXIT_CODE == 0 { "" } else { $"(ansi red)✘ ($env.LAST_EXIT_CODE)(ansi reset)" }
    let duration = (nu-prompt-duration ($env.CMD_DURATION_MS? | default "0" | into int))
    let time = $"(ansi dark_gray)\u{f017} (date now | format date '%H:%M:%S')(ansi reset)"
    [$exit $duration $time] | where {|part| not ($part | is-empty) } | str join "  "
}

# No right prompt: its padding fills the line to the terminal width, so any
# shrink (zoom, split) reflows it into stray copies of the prompt.
$env.PROMPT_COMMAND = {|| $"(nu-prompt-directory)(nu-prompt-git)(ansi reset)  (nu-prompt-status)\n" }
$env.PROMPT_COMMAND_RIGHT = ""
$env.PROMPT_INDICATOR = {||
    let color = if $env.LAST_EXIT_CODE == 0 { "green_bold" } else { "red_bold" }
    $"(ansi $color)❯ (ansi reset)"
}
$env.PROMPT_INDICATOR_VI_INSERT = $env.PROMPT_INDICATOR
$env.PROMPT_INDICATOR_VI_NORMAL = {|| $"(ansi green_bold)❮ (ansi reset)" }
$env.PROMPT_MULTILINE_INDICATOR = {|| $"(ansi dark_gray)· (ansi reset)" }

# Collapse past prompts to a single `❯` like p10k's transient prompt.
$env.TRANSIENT_PROMPT_COMMAND = ""
$env.TRANSIENT_PROMPT_COMMAND_RIGHT = ""
$env.TRANSIENT_PROMPT_INDICATOR = {|| $"(ansi dark_gray)❯ (ansi reset)" }

# ---- Completion ------------------------------------------------------
$env.config.completions.algorithm = "fuzzy"
$env.config.completions.sort = "smart"

# Return null on missing/unsupported commands so Nu can complete file paths.
def nu-external-completions [spans: list<string>] {
    if ($spans | length) < 2 { return null }
    try {
        let tokens = ($spans | update 0 {|command| $command | str replace --regex '^\^' '' })
        let expansion = (scope aliases | where name == $tokens.0 | get 0?.expansion?)
        let tokens = if $expansion == null { $tokens } else {
            ($expansion | split row " " | where {|word| not ($word | is-empty) })
            | append ($tokens | skip 1)
        }
        let result = (do { ^carapace $tokens.0 nushell ...$tokens } | complete)
        if $result.exit_code != 0 { return null }
        let candidates = ($result.stdout | from json)
        if ($candidates | is-empty) { null } else { $candidates }
    } catch { null }
}

if not (which carapace | is-empty) {
    $env.config.completions.external.completer = {|spans| nu-external-completions $spans }
}

# ---- History ---------------------------------------------------------
# SQLite records the directory where each command was run. Run `history import`
# once after switching to preserve old plaintext commands; those older entries
# have no directory metadata, so only new commands appear in the directory menu.
$env.config.history.file_format = "sqlite"

# Match before limiting, and keep only the most recent occurrence of a command.
# `history --long` returns a SQLiteQueryBuilder on Nu 0.113, not a list.
def nu-history-suggestions [entries: any, query: string, --cwd: string] {
    $entries
    | reverse
    | where {|entry|
        ($cwd == null or $entry.cwd? == $cwd) and ($entry.command | str contains --ignore-case $query)
    }
    | get command
    | uniq
    | take 1000
    | each {|command| {value: $command}}
}

# Ctrl-R stays directory-local; Ctrl-Alt-R searches all directories.
$env.config.menus ++= [{
    name: history_menu
    only_buffer_difference: false
    marker: "? "
    type: {
        layout: list
        page_size: 10
    }
    style: {
        text: green
        selected_text: green_reverse
        description_text: yellow
    }
    source: {|buffer, position|
        nu-history-suggestions (history --long) $buffer --cwd $env.PWD
    }
} {
    name: global_history_menu
    only_buffer_difference: false
    marker: "all? "
    type: {
        layout: list
        page_size: 10
    }
    style: {
        text: green
        selected_text: green_reverse
        description_text: yellow
    }
    source: {|buffer, position|
        nu-history-suggestions (history --long) $buffer
    }
}]
$env.config.keybindings ++= [{
    name: directory_history
    modifier: control
    keycode: char_r
    mode: [emacs vi_normal vi_insert]
    event: {until: [{send: menu name: history_menu} {send: menunext}]}
} {
    name: global_history
    modifier: control_alt
    keycode: char_r
    mode: [emacs vi_normal vi_insert]
    event: {until: [{send: menu name: global_history_menu} {send: menunext}]}
}]

# ---- Editor -----------------------------------------------------------
alias vim = nvim
alias vi = nvim
alias v = nvim

# ---- Git --------------------------------------------------------------
alias g = git
alias gcm = git commit -m
alias gcam = git commit -am
alias gca = git commit -a
alias gc = git commit
alias gco = git checkout
alias gcb = git checkout -b
alias gcd = git clone
alias gd = git diff
alias gdc = git diff --cached
alias gds = git diff --staged
alias gdt = git difftool
alias gl = git pull --tags --prune --ff-only
alias glg = git log
alias ga = git add
alias gp = git push
alias gs = git status
alias gf = git fetch --all --prune -f

def gpsup [] {
    let branch = (git symbolic-ref --short HEAD)
    git push --set-upstream origin $branch
}

def nah [] {
    git restore --staged .
    if $env.LAST_EXIT_CODE != 0 { return }
    git restore .
    if $env.LAST_EXIT_CODE != 0 { return }
    git clean -fd
}

# ---- Files ------------------------------------------------------------
alias l = ls
alias la = ls -la
alias ll = ls -la
alias lsa = ls -la

# ---- Go / Sublime -----------------------------------------------------
alias gg = go build -v ./...
alias ss = subl .

# ---- Directory shortcuts ---------------------------------------------
alias - = cd -
alias ... = cd ../..
alias .... = cd ../../..
alias ..... = cd ../../../..

# ---- Functions --------------------------------------------------------
def reload [] {
    exec nu
}

def wip [] {
    let result = (do { git symbolic-ref --short HEAD } | complete)
    let branch = ($result.stdout | str trim)
    if $result.exit_code != 0 or ($branch | is-empty) {
        error make {msg: "Not on a git branch."}
    }

    for args in [[add .] [commit -m wip] [push origin $branch]] {
        let step = (do { ^git ...$args } | complete)
        if not ($step.stdout | is-empty) { print --no-newline $step.stdout }
        if not ($step.stderr | is-empty) { print --stderr --no-newline $step.stderr }
        if $step.exit_code != 0 {
            error make {msg: $"git ($args.0) failed with exit code ($step.exit_code)."}
        }
    }
}

def profile [] {
    let startup = (timeit { nu --commands 'exit' })
    print $"Nushell startup: ($startup)"
}
