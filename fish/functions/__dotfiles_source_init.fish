function __dotfiles_source_init --description 'Load generated Fish integration for an installed tool'
    set -l tool $argv[1]
    set -e argv[1]
    set -l executable (command -s -- "$tool"); or return 1
    set -l target (path resolve -- "$executable"); or return 1
    set -l cache_dir "$HOME/.cache/dotfiles/fish"
    if test -n "$XDG_CACHE_HOME"
        set cache_dir "$XDG_CACHE_HOME/dotfiles/fish"
    end
    set -l script "$cache_dir/$tool.fish"
    set -l stamp "# "(string escape -- "$executable" "$target" $argv | string join ' ')
    set -l cached_stamp

    if test -r "$script"; and not test "$target" -nt "$script"
        read cached_stamp < "$script"
        if test "$cached_stamp" = "$stamp"
            source "$script"
            return
        end
    end

    # Generate atomically so concurrent shells never load a partial script.
    if command mkdir -p -- "$cache_dir" 2>/dev/null
        set -l temp (command mktemp "$script.XXXXXXXX" 2>/dev/null)
        if set -q temp[1]
            printf '%s\n' "$stamp" > "$temp"
            if command "$executable" $argv >> "$temp" 2>/dev/null
                if command mv -f -- "$temp" "$script" 2>/dev/null
                    source "$script"
                    return
                end
                source "$temp"
                set -l result $status
                command rm -f -- "$temp"
                return $result
            end
            command rm -f -- "$temp"
            return 1
        end
    end

    set -l init (command "$executable" $argv 2>/dev/null | string collect)
    test "$pipestatus[1]" -eq 0; or return 1
    printf '%s\n' "$init" | source
end
