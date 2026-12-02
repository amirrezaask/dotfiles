function fish_user_key_bindings
    if command -q fzf
        if functions -q fzf_key_bindings
            # Distributions can ship the integration as a Fish vendor function.
            fzf_key_bindings
        else
            __dotfiles_source_init fzf --fish
        end
    end

    # Keep Fish's history pager within reach when fzf takes over Ctrl-R.
    bind \e\cr history-pager
    bind -M insert \e\cr history-pager
end
