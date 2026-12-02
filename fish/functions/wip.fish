function wip --description 'Commit and push work in progress on the current branch'
    set -l branch (command git symbolic-ref --short HEAD 2>/dev/null)
    or begin
        printf 'Not on a Git branch.\n' >&2
        return 1
    end
    command git add .
    and command git commit -m wip
    and command git push origin "$branch"
end
