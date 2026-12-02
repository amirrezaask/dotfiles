function reload --description 'Restart Fish with the current configuration'
    set -l fish_path (status fish-path)
    if status is-login
        exec "$fish_path" --login
    end
    exec "$fish_path"
end
