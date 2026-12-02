function profile --description 'Measure interactive Fish startup'
    set -l fish_path (status fish-path)
    time "$fish_path" --interactive --command exit
end
