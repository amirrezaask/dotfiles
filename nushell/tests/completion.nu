use std/assert

assert equal $env.config.completions.algorithm fuzzy
assert equal (nu-external-completions []) null
assert equal (nu-external-completions [git]) null
assert equal (nu-external-completions [nu_missing_command_7b3e ""]) null
if not (which carapace | is-empty) {
    assert ("--help " in (nu-external-completions [git --he] | get value))
    assert ("--help " in (nu-external-completions [^git --he] | get value))
    assert ("--help " in (nu-external-completions [g --he] | get value))
    assert ("--track " in (nu-external-completions [gco --tr] | get value))
    assert equal ($env.config.completions.external.completer | describe) closure
    print "PASS: Carapace command flags, forced externals, Git aliases"
} else {
    print "SKIP: Carapace integration (optional executable is absent)"
}
do {
    $env.PATH = []
    assert equal (nu-external-completions [git --he]) null
    assert equal (nu-git-branch) ""
}
print "PASS: graceful fallback when Git or Carapace is unavailable"
