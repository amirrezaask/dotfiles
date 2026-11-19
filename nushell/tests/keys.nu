use std/assert

assert equal (nu-abbr-expansion gcm) "git commit -m"
assert equal (nu-abbr-expansion v) nvim
assert equal (nu-abbr-expansion "gcm x") null
assert equal (nu-abbr-expansion nu_missing_alias_7b3e) null
assert equal ($env.config.keybindings | where name == abbreviation_space | length) 1
print "PASS: abbreviations expand alias names only"

assert equal (nu-fzf-quote src/main.ts) src/main.ts
assert equal (nu-fzf-quote "my file.txt") '"my file.txt"'
assert equal (nu-fzf-quote "a(b).txt") '"a(b).txt"'
if not (which fzf | is-empty) and not (which fd | is-empty) {
    assert equal ($env.config.keybindings | where name in [fzf_file fzf_cd] | get keycode) [char_t char_c]
    print "PASS: fzf path quoting and Ctrl-T/Alt-C bindings"
} else {
    print "SKIP: fzf bindings (fzf or fd is absent)"
}
