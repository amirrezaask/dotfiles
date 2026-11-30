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
    $env.config.completions.external.completer = {|place| nu-external-completions $place.command }
}

