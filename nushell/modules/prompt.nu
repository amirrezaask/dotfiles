# ---- Prompt ----------------------------------------------------------
# p10k "lean" style: two lines, Nerd Font glyphs, status at the end of line one.
#   ~/dev/dotfiles  master ⇣1 ⇡2 +1 !3 ?2  ✘ 1  4.2s  14:02:11
#   ❯
# Walk up for `.git` (a directory, or a file in worktrees) so prompts outside
# repositories never start git.
def nu-in-git-repo [] {
    mut directory = $env.PWD
    loop {
        if ($directory | path join .git | path exists) { return true }
        let parent = ($directory | path dirname)
        if $parent == $directory { return false }
        $directory = $parent
    }
}

# One `git status` call per prompt supplies branch, ahead/behind and counts.
def nu-git-status [] {
    if not (nu-in-git-repo) { return null }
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
$env.PROMPT_MULTILINE_INDICATOR = {|| $"(ansi dark_gray)· (ansi reset)" }

# Collapse past prompts to a single `❯` like p10k's transient prompt.
$env.TRANSIENT_PROMPT_COMMAND = ""
$env.TRANSIENT_PROMPT_COMMAND_RIGHT = ""
$env.TRANSIENT_PROMPT_INDICATOR = {|| $"(ansi dark_gray)❯ (ansi reset)" }

