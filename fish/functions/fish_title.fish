function fish_title
    set -l directory '~'
    if not test "$PWD" -ef "$HOME"
        set directory (path basename -- "$PWD")
    end

    set -l title "$directory"
    set -l program (status current-command)
    if set -q argv[1]
        set program (string match --regex -- '^\S+' "$argv[1]")
    end
    if test -n "$program"; and test "$program" != fish
        set title "$title: $program"
    end
    string replace --all --regex '[[:cntrl:]]' '' -- "$title"
    return 0
end
