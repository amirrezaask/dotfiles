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

