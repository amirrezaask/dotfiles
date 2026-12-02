function gpsup --description 'Push the current Git branch and set its upstream'
    set -l branch (command git symbolic-ref --short HEAD 2>/dev/null)
    or begin
        printf 'Not on a Git branch.\n' >&2
        return 1
    end
    command git push --set-upstream origin "$branch"
end
