# ---- Abbreviations ----------------------------------------------------
# Space after a lone alias name replaces it with its expansion, like fish
# abbreviations, so `gcm ` becomes `git commit -m ` before you run it.
def nu-abbr-expansion [buffer: string] {
    scope aliases | where name == $buffer | get 0?.expansion?
}

# A menu, not a host command: it edits the buffer in place, so typing a space
# never runs anything or resets $env.LAST_EXIT_CODE. A single suggestion is
# applied immediately, so no match returns an empty insert at the cursor.
$env.config.menus ++= [{
    name: abbreviation_menu
    only_buffer_difference: false
    marker: ""
    type: {layout: columnar columns: 1 col_width: 20 col_padding: 2}
    style: {text: green selected_text: green_reverse description_text: yellow}
    source: {|buffer, place|
        let position = $place.cursor
        let expansion = if $position == ($buffer | str length) { nu-abbr-expansion $buffer } else { null }
        if $expansion == null {
            [{value: "" span: {start: $position end: $position}}]
        } else {
            [{value: $expansion span: {start: 0 end: $position}}]
        }
    }
}]

$env.config.keybindings ++= [{
    name: abbreviation_space
    modifier: none
    keycode: space
    mode: [emacs]
    event: [{send: menu name: abbreviation_menu} {edit: insertchar value: " "}]
}]

# ---- fzf --------------------------------------------------------------
# Ctrl-T inserts picked paths at the cursor; Alt-C changes into a picked folder.
def nu-fzf-quote [path: string] {
    if ($path =~ `[\s'"$;|(){}\[\]#]`) { $path | to nuon } else { $path }
}

def nu-fzf-pick [fd_args: list<string>, fzf_args: list<string>] {
    # fzf draws on stderr, so only stdout is captured; Esc exits non-zero.
    try {
        ^fd --hidden --exclude .git ...$fd_args | ^fzf --height 40% --reverse ...$fzf_args | lines
    } catch { [] }
}

def nu-fzf-file [] {
    let picked = (nu-fzf-pick [] [--multi --preview "bat --color=always --style=numbers --line-range=:200 {}"])
    if ($picked | is-not-empty) {
        commandline edit --insert ($picked | each {|path| nu-fzf-quote $path } | str join " ")
    }
}

def --env nu-fzf-cd [] {
    let picked = (nu-fzf-pick [--type directory] [--preview "ls {}"])
    if ($picked | is-not-empty) { cd ($picked | first) }
}

if not (which fzf | is-empty) and not (which fd | is-empty) {
    $env.config.keybindings ++= [{
        name: fzf_file
        modifier: control
        keycode: char_t
        mode: [emacs]
        event: {send: executehostcommand cmd: "nu-fzf-file"}
    } {
        name: fzf_cd
        modifier: alt
        keycode: char_c
        mode: [emacs]
        event: {send: executehostcommand cmd: "nu-fzf-cd"}
    }]
}
