function fish_prompt
    set -l last_status $status
    if contains -- --final-rendering $argv
        printf '❯ '
        return
    end

    set_color green
    printf '%s' (prompt_pwd)
    set_color yellow
    fish_git_prompt ' (%s)'
    set_color normal
    if test "$last_status" -ne 0
        set_color red
        printf ' [%d]' "$last_status"
        set_color normal
    end
    printf '\n❯ '
end
